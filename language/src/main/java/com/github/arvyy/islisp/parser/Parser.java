package com.github.arvyy.islisp.parser;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.ISLISPTruffleLanguage;
import com.github.arvyy.islisp.Utils;
import com.github.arvyy.islisp.functions.ISLISPBuiltinFunctionRootNode;
import com.github.arvyy.islisp.functions.ISLISPDefaultHandler;
import com.github.arvyy.islisp.nodes.*;
import com.github.arvyy.islisp.runtime.*;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleFile;
import com.oracle.truffle.api.frame.FrameDescriptor;
import com.oracle.truffle.api.frame.FrameSlotKind;
import com.oracle.truffle.api.source.Source;
import com.oracle.truffle.api.source.SourceSection;

import java.io.IOException;
import java.math.BigInteger;
import java.util.*;
import java.util.stream.Collectors;

/**
 * Parser builds the nodes for the program's AST.
 */
public class Parser {

    private final Set<Symbol> moduleLoadInProgress;

    /**
     * Create parser.
     */
    public Parser() {
        moduleLoadInProgress = new HashSet<>();
    }

    /**
     * Returns root node for given main module represented by given source.
     * Actual code content isn't parsed, but deferred by wrapping into
     * ISLISPModuleNode node since parsing requires executing macros,
     * which potentially require executing user code,
     * which is not supposed to be executed in parse.
     * Handles installing base condition handler.
     *
     * @param language language reference
     * @param source source for the module. If source is marked as interactive,
     *               in case of unexpected error do not exit with status code
     * @return root node
     */
    //TODO rename
    public ISLISPRootNode createMainModuleNode(ISLISPTruffleLanguage language, Source source) {
        var moduleSource = parseModuleSource(source);
        var topLevelConditionHandler = new ISLISPWithHandlerNode(
            new ISLISPLiteralNode(ISLISPDefaultHandler.makeLispFunction(language, source.isInteractive()), null),
            new ISLISPExpressionNode[]{new ISLISPModuleNode(this, moduleSource)},
            null
        );
        var root = new ISLISPRootNode(
                language,
                new ISLISPExpressionNode[]{topLevelConditionHandler},
                null
        );
        root.setName(moduleSource.name().name());
        return root;
    }

    /**
     * Returns root node for evaluating inline
     * during paused execution in debugger.
     *
     * @param language language reference
     * @param debuggerNode debugger node at which the execution is being paused
     * @param source custom source to eval at the context of the paused debugger node
     * @return executable node wrapping evaluation of local parse.
     */
    public ISLISPRootNode createInlineDebuggerEvalNode(
        ISLISPTruffleLanguage language,
        ISLISPExpressionNode debuggerNode,
        Source source
    ) {
        var reader = new Reader(source);
        var sexprs = reader.readAll();
        var exprs = new ArrayList<ISLISPExpressionNode>();
        for (var sexpr: sexprs) {
            var expression = parseExpressionNode(debuggerNode.getParserContext(), sexpr, false);
            exprs.add(expression);
        }
        return new ISLISPRootNode(language, exprs.toArray(ISLISPExpressionNode[]::new), null);
    }

    @CompilerDirectives.TruffleBoundary
    ModuleSource parseModuleSource(Source source) {
        Symbol moduleName = null;
        var reader = new Reader(source);
        var content = reader.readAll();
        var rest = new ArrayList<SyntaxObject>(content.size());
        var requires = new ArrayList<Symbol>();
        var provides = new ArrayList<Symbol>();
        var moduleDeclSeen = false;
        for (var obj: content) {
            if (obj.value() instanceof Pair p && p.car() instanceof SyntaxObject so && so.value() instanceof Symbol s) {
                /*
                 * (module <symbol>
                 *      (requires <symbol> ...)
                 *      (provides <symbol> ...))
                 */
                if ("module".equals(s.name())) {
                    if (moduleDeclSeen) {
                        throw new ParsingException(obj.source(), "Duplicate module declaration");
                    }
                    moduleDeclSeen = true;
                    var moduleList = requireList(obj, 2, 4);
                    moduleName =  downcast(moduleList.get(1), Symbol.class);
                    for (var i = 2; i < moduleList.size(); i++) {
                        var reqOrProvideLst = requireList(moduleList.get(i), 1, -1);
                        var head = downcast(reqOrProvideLst.get(0), Symbol.class);
                        List<Symbol> l = switch (head.name()) {
                            case "requires" -> requires;
                            case "provides" -> provides;
                            default -> throw new ParsingException(
                                    obj.source(),
                                    "Unrecognized `module` form part: " + head.name());
                        };
                        for (var e: reqOrProvideLst.subList(1, reqOrProvideLst.size())) {
                            l.add(downcast(e, Symbol.class));
                        }
                    }
                    continue;
                }
                if ("requires".equals(s.name())) {
                    var reqList = requireList(obj, 1, -1);
                    for (var e: reqList.subList(1, reqList.size())) {
                        requires.add(downcast(e, Symbol.class));
                    }
                    continue;
                }
            }
            rest.add(obj);
        }
        if (moduleName == null) {
            moduleName = ISLISPContext.get(null).namedSymbol(source.getPath());
        }
        return new ModuleSource(moduleName, source.createSection(0, source.getLength()), requires, provides, rest);
    }

    SourceSection span(SourceSection a, SourceSection b) {
        if (a == null || b == null) {
            return null;
        }
        return a.getSource().createSection(
                a.getStartLine(), a.getStartColumn(),
                b.getEndLine(), b.getEndColumn()
        );
    }

    /**
     * Expand, parse, and execute definitions.
     * Non-definition top-level expressions are collected and returned wrapped in a root node.
     *
     * This is deferredly called from ISLISPModuleNode, because macro expansion
     * might require execution of user code.
     * The expanded result must be spliced into node tree using exprCallback
     * to enable instrumentation.
     *
     * @param module module to which given sexprs belong
     * @param sexprs source code as a list of sexprs
     * @return root node containing parsed expressions which weren't definitions
     */
    public ISLISPRootNode expandAndExecuteDefinitions(Symbol module, List<SyntaxObject> sexprs) {
        var parserContext = ParserContext.create(module);
        var nonDefinitionExprs = new ArrayList<ISLISPExpressionNode>();
        for (var v: sexprs) {
            var expression = parseExpressionNode(parserContext, v, true);
            expression.setParserContext(parserContext);
            if (expression.isDefinitionNode()) {
                executeExpression(expression, parserContext.frameBuilder.build());
            } else {
                nonDefinitionExprs.add(expression);
            }
        }
        var root = new ISLISPRootNode(
            null,
            nonDefinitionExprs.toArray(ISLISPExpressionNode[]::new),
            parserContext.frameBuilder.build()
        );
        return root;
    }

    void executeExpression(ISLISPExpressionNode expression, FrameDescriptor fd) {
        var root = new ISLISPRootNode(
            null,
            new ISLISPExpressionNode[]{expression},
            fd);
        root.getCallTarget().call();
    }

    ISLISPExpressionNode parseExpressionNode(ParserContext parserContext, SyntaxObject sexpr) {
        return parseExpressionNode(parserContext, sexpr, false);
    }

    ISLISPExpressionNode parseExpressionNode(ParserContext parserContext, SyntaxObject sexpr, boolean topLevel) {
        var carSymbol = carSymbol(sexpr);
        var sexprValue = sexpr.value();
        if (carSymbol.isPresent()) {
            var carName = carSymbol.get().name();
            if (!topLevel) {
                switch (carName) {
                    case "defclass":
                    case "defconstant":
                    case "defdynamic":
                    case "defgeneric":
                    case "defglobal":
                    case "defmacro":
                    case "defun":
                    case "defmethod":
                        throw new ParsingException(
                            sexpr.source(),
                            String.format("%s required to be at top level.", carName));
                    default:
                }
            }
            // builtins
            switch (carName) {
                // standard
                case "assure":
                case "the":
                    return parseAssureNode(parserContext, sexpr);
                case "defclass":
                    return parseDefClass(parserContext, sexpr);
                case "defconstant":
                    return parseDefConstant(parserContext, sexpr);
                case "defdynamic":
                    return parseDefDynamic(parserContext, sexpr);
                case "defgeneric":
                    return parseDefGeneric(parserContext, sexpr);
                case "defglobal":
                    return parseDefGlobal(parserContext, sexpr);
                case "defmacro":
                    return parseDefMacro(parserContext, sexpr);
                case "defun":
                    return parseDefun(parserContext, sexpr);
                case "defmethod":
                    return parseDefMethod(parserContext, sexpr);
                case "catch":
                    return parseCatchNode(parserContext, sexpr);
                case "throw":
                    return parseThrowNode(parserContext, sexpr);
                case "convert":
                    return parseConvert(parserContext, sexpr);
                case "progn":
                    return parseProgn(parserContext, sexpr, topLevel);
                case "funcall":
                    return parseIndirectFunCall(parserContext, sexpr, false);
                case "apply":
                    return parseIndirectFunCall(parserContext, sexpr, true);
                case "function":
                    return parseFunctionRef(parserContext, sexpr);
                case "lambda":
                    return parseLambda(parserContext, sexpr);
                case "if":
                    return parseIfNode(parserContext, sexpr);
                case "debugger":
                    return parseDebuggerNode(parserContext, sexpr);
                case "quote":
                    return parseQuote(parserContext, sexpr);
                case "quasiquote":
                    return parseQuasiquote(parserContext, sexpr);
                case "class":
                    return parseClassRef(parserContext, sexpr);
                case "cond":
                    return parseCond(parserContext, sexpr);
                case "case":
                    return parseCase(parserContext, sexpr);
                case "case-using":
                    return parseCaseUsing(parserContext, sexpr);
                case "flet":
                    return parseFletNode(parserContext, sexpr);
                case "for":
                    return parseFor(parserContext, sexpr);
                case "block":
                    return parseBlock(parserContext, sexpr);
                case "return-from":
                    return parseReturnFrom(parserContext, sexpr);
                case "labels":
                    return parseLabelsNode(parserContext, sexpr);
                case "let":
                    return parseLetNode(parserContext, sexpr);
                case "let*":
                    return parseLetStarNode(parserContext, sexpr);
                case "dynamic":
                    return parseDynamic(parserContext, sexpr);
                case "dynamic-let":
                    return parseDynamicLet(parserContext, sexpr);
                case "set-dynamic":
                    return parseSetDynamic(parserContext, sexpr);
                case "setq":
                    return parseSetq(parserContext, sexpr);
                case "tagbody":
                    return parseTagBody(parserContext, sexpr);
                case "go":
                    return parseTagBodyGo(parserContext, sexpr);
                case "unwind-protect":
                    return parseUnwindProtectNode(parserContext, sexpr);
                case "while":
                    return parseWhile(parserContext, sexpr);
                case "with-error-output":
                    return parseWithErrorOutput(parserContext, sexpr);
                case "with-handler":
                    return parseWithHandler(parserContext, sexpr);
                case "with-standard-input":
                    return parseWithStandardInput(parserContext, sexpr);
                case "with-standard-output":
                    return parseWithStandardOutput(parserContext, sexpr);

                // custom
                case "declaim":
                    return parseDeclaim(parserContext, sexpr);

                default:
            }
            // macros
            if ("setf".equals(carName)) {
                var args = requireList(sexpr, 3, 3);
                var place = macroExpand(parserContext.module, args.get(1), false);
                var value = args.get(2);
                var placeMaybeSymbol = tryDowncast(place, Symbol.class);
                if (placeMaybeSymbol.isPresent()) {
                    var setq = Utils.listToValue(List.of(
                        new SyntaxObject(ISLISPContext.get(null).namedSymbol("setq"), null),
                        place,
                        value
                    ));
                    var setqSyntaxObject = new SyntaxObject(setq, sexpr.source());
                    return parseExpressionNode(parserContext, setqSyntaxObject);
                }
                var placeList = requireList(place, 1, -1);
                var setfDispatchSymbol = downcast(placeList.get(0), Symbol.class);
                var setfDispatch = ISLISPContext.get(null).getModule(parserContext.module)
                        .lookupSetfTransformer(setfDispatchSymbol);
                if (setfDispatch == null) {
                    return parseDirectSetfFunctionCall(parserContext, sexpr, placeList, value);
                }
                var transformed = setfDispatch.transform(placeList, value);
                return parseExpressionNode(
                        parserContext,
                        transformed);
            }
            var expanded = macroExpand(parserContext.module, sexpr, true);
            if (sexpr == expanded) {
                return parseDirectFunctionCall(parserContext, sexpr);
            } else {
                return parseExpressionNode(parserContext, expanded, topLevel);
            }
        }
        //a list pattern, but car isn't a symbol: it might be immediate lambda call
        if (sexprValue instanceof Pair) {
            var car = (SyntaxObject) ((Pair) sexprValue).car();
            var carMaybePair = tryDowncast(car, Pair.class);
            if (carMaybePair.isPresent()) {
                var firstPos = carMaybePair.get();
                var caarMaybeSymbol = tryDowncast((SyntaxObject) firstPos.car(), Symbol.class);
                if (caarMaybeSymbol.isPresent()) {
                    var maybeLambda = caarMaybeSymbol.get();
                    if (maybeLambda.name().equals("lambda")) {
                        var lambda = parseLambda(parserContext, car);
                        return parseDirectLambdaCall(
                                parserContext,
                                lambda,
                                sexpr);
                    }
                }
            }
        }
        if (sexprValue instanceof Integer
            || sexprValue instanceof Double
            || sexprValue instanceof LispChar
            || sexprValue instanceof String
            || sexprValue instanceof LispVector
            || sexprValue instanceof LispArray
        ) {
            return new ISLISPLiteralNode(sexpr.syntaxToDatum(), sexpr.source());
        }
        if (sexprValue instanceof BigInteger b) {
            return new ISLISPLiteralNode(new LispBigInteger(b), sexpr.source());
        }
        if (sexprValue instanceof Symbol symbol) {
            var maybeLexicalSlot = parserContext.variables.get(symbol.identityReference());
            if (maybeLexicalSlot.isPresent()) {
                var variableContext = maybeLexicalSlot.get();
                var index = parserContext.currentFrameDepth() - variableContext.frameDepth;
                var slot = variableContext.slot;
                parserContext.markCapturingUntil(variableContext.frameDepth);
                return new ISLISPLexicalIdentifierNode(index, slot, sexpr.source());
            } else {
                return new ISLISPGlobalIdentifierNode(parserContext.module, symbol, sexpr.source());
            }
        }
        throw new ParsingException(sexpr.source(), "Unrecognized form.");
    }

    private ISLISPConvertNode parseConvert(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, 3);
        var valueExpr = parseExpressionNode(parserContext, args.get(1));
        var className = downcast(args.get(2), Symbol.class);
        return new ISLISPConvertNode(
            parserContext.module,
            valueExpr,
            className,
            sexpr.source()
        );
    }

    private ISLISPCaseNode parseCaseUsing(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, -1);
        return parseCaseHelper(
            parserContext,
            parseExpressionNode(parserContext, args.get(1)),
            parseExpressionNode(parserContext, args.get(2)),
            args.subList(3, args.size()),
            sexpr.source()
        );
    }

    private ISLISPCaseNode parseCase(ParserContext parserContext, SyntaxObject sexpr) {
        var ctx = ISLISPContext.get(null);
        var args = requireList(sexpr, 2, -1);
        return parseCaseHelper(
            parserContext,
            new ISLISPFunctionRefNode(ctx.namedSymbol("ROOT"), ctx.namedSymbol("eql"), null),
            parseExpressionNode(parserContext, args.get(1)),
            args.subList(2, args.size()),
            sexpr.source()
        );
    }

    private ISLISPCaseNode parseCaseHelper(
        ParserContext parserContext,
        ISLISPExpressionNode comparatorFn,
        ISLISPExpressionNode keyForm,
        List<SyntaxObject> cases,
        SourceSection sourceSection
    ) {
        var ctx = ISLISPContext.get(null);
        ISLISPExpressionNode[] elseExprs = null;
        var keys = new ArrayList<Object[]>();
        var exprs = new ArrayList<ISLISPExpressionNode[]>();
        for (var c: cases) {
            var caseList = requireList(c, 1, -1);
            var maybeSymbolCar = tryDowncast(caseList.get(0), Symbol.class);
            if (maybeSymbolCar.isPresent()
                && maybeSymbolCar.get().identityReference() == ctx.getT().identityReference()
            ) {
                elseExprs = caseList.stream()
                    .skip(1)
                    .map(sexpr -> parseExpressionNode(parserContext, sexpr))
                    .toArray(ISLISPExpressionNode[]::new);
            } else {
                if (elseExprs != null) {
                    throw new ParsingException(sourceSection, "Trailing cases after 'else' case");
                }
                var caseKeysList = requireList(caseList.get(0), -1, -1);
                keys.add(caseKeysList.stream().map(so -> so.syntaxToDatum()).toArray());
                var caseExprs = caseList.stream()
                    .skip(1)
                    .map(sexpr -> parseExpressionNode(parserContext, sexpr))
                    .toArray(ISLISPExpressionNode[]::new);
                exprs.add(caseExprs);
            }
        }
        return new ISLISPCaseNode(
            keyForm,
            comparatorFn,
            exprs.toArray(ISLISPExpressionNode[][]::new),
            keys.toArray(Object[][]::new),
            elseExprs == null ? new ISLISPExpressionNode[0] : elseExprs,
            sourceSection
        );
    }

    private ISLISPCondNode parseCond(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, -1, -1);
        var content = args.stream()
            .skip(1)
            .map(clause -> {
                return requireList(clause, 1, -1)
                    .stream()
                    .map(e -> parseExpressionNode(parserContext, e))
                    .toArray(ISLISPExpressionNode[]::new);
            })
            .toArray(ISLISPExpressionNode[][]::new);
        return new ISLISPCondNode(content, sexpr.source());
    }

    private ISLISPAssureNode parseAssureNode(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, 3);
        var className = downcast(args.get(1), Symbol.class);
        var expression = parseExpressionNode(parserContext, args.get(2));
        return new ISLISPAssureNode(className, expression, sexpr.source());
    }

    private ISLISPExpressionNode parseWithStandardOutput(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, -1);
        var outputstreamExpr = parseExpressionNode(parserContext, args.get(1));
        var bodyExprs = args.stream()
            .skip(2)
            .map(s -> parseExpressionNode(parserContext, s))
            .toArray(ISLISPExpressionNode[]::new);
        return new ISLISPWithStandardOutputNode(outputstreamExpr, bodyExprs, sexpr.source());
    }

    private ISLISPExpressionNode parseWithStandardInput(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, -1);
        var inputstreamExpr = parseExpressionNode(parserContext, args.get(1));
        var bodyExprs = args.stream()
            .skip(2)
            .map(s -> parseExpressionNode(parserContext, s))
            .toArray(ISLISPExpressionNode[]::new);
        return new ISLISPWithStandardInputNode(inputstreamExpr, bodyExprs, sexpr.source());
    }

    private ISLISPExpressionNode parseWithErrorOutput(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, -1);
        var outputstreamExpr = parseExpressionNode(parserContext, args.get(1));
        var bodyExprs = args.stream()
            .skip(2)
            .map(s -> parseExpressionNode(parserContext, s))
            .toArray(ISLISPExpressionNode[]::new);
        return new ISLISPWithErrorOutputNode(outputstreamExpr, bodyExprs, sexpr.source());
    }

    private ISLISPForNode parseFor(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, -1);
        var slots = new ArrayList<Integer>();
        var inits = new ArrayList<ISLISPExpressionNode>();
        var steps = new ArrayList<ISLISPExpressionNode>();
        var iterationSpecList = requireList(args.get(1), -1, -1);
        var newLexicalScope = new HashMap<SymbolReference, ParserContext.VariableContext>();
        for (var variableSpec: iterationSpecList) {
            var varSpecList = requireList(variableSpec, 2, 3);
            var varName = downcast(varSpecList.get(0), Symbol.class);
            inits.add(parseExpressionNode(parserContext, varSpecList.get(1)));
            var slot = parserContext.frameBuilder.addSlot(FrameSlotKind.Object, null, null);
            slots.add(slot);
            var variableContext = new ParserContext.VariableContext();
            variableContext.slot = slot;
            variableContext.frameDepth = parserContext.currentFrameDepth();
            variableContext.name = varName.name();
            variableContext.declarationLocation = varSpecList.get(0).source();
            newLexicalScope.put(varName.identityReference(), variableContext);
        }
        var internalParserContext = parserContext.pushLexicalScope(newLexicalScope);
        for (var variableSpec : iterationSpecList) {
            var varSpecList = requireList(variableSpec, 2, 3);
            var varName = downcast(varSpecList.get(0), Symbol.class);
            var step = varSpecList.size() == 2 ? varSpecList.get(0) : varSpecList.get(2);
            var stepExpression = parseExpressionNode(internalParserContext, step);
            stepExpression.setParserContext(internalParserContext);
            steps.add(stepExpression);
        }
        var endTestGroup = requireList(args.get(2), 1, -1);
        var testExpr = parseExpressionNode(internalParserContext, endTestGroup.get(0));
        testExpr.setParserContext(internalParserContext);
        var resultBody = endTestGroup.stream()
            .skip(1)
            .map(resultExpr -> parseExpressionNode(internalParserContext, resultExpr))
            .peek(e -> e.setParserContext(internalParserContext));
        var iterationBody = args.stream()
            .skip(3)
            .map(e -> parseExpressionNode(internalParserContext, e))
            .peek(e -> e.setParserContext(internalParserContext));
        return new ISLISPForNode(
            slots.stream().mapToInt(i -> i).toArray(),
            inits.toArray(ISLISPExpressionNode[]::new),
            steps.toArray(ISLISPExpressionNode[]::new),
            iterationBody.toArray(ISLISPExpressionNode[]::new),
            testExpr,
            resultBody.toArray(ISLISPExpressionNode[]::new),
            sexpr.source()
        );
    }

    private ISLISPWhileNode parseWhile(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, -1);
        var testExpression = parseExpressionNode(parserContext, args.get(1));
        var body = args.stream()
            .skip(2)
            .map(e -> parseExpressionNode(parserContext, e))
            .toArray(ISLISPExpressionNode[]::new);
        return new ISLISPWhileNode(testExpression, body, sexpr.source());
    }

    private ISLISPWithHandlerNode parseWithHandler(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, -1);
        var handlerExpression = parseExpressionNode(parserContext, args.get(1));
        var body = args.stream()
            .skip(2)
            .map(e -> parseExpressionNode(parserContext, e))
            .toArray(ISLISPExpressionNode[]::new);
        return new ISLISPWithHandlerNode(handlerExpression, body, sexpr.source());
    }

    private ISLISPThrowNode parseThrowNode(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, 3);
        var tagForm = parseExpressionNode(parserContext, args.get(1));
        var resultForm = parseExpressionNode(parserContext, args.get(2));
        return new ISLISPThrowNode(tagForm, resultForm, sexpr.source());
    }

    ISLISPCatchNode parseCatchNode(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, -1);
        var tagForm = parseExpressionNode(parserContext, args.get(1));
        var forms = args.stream()
                .skip(2)
                .map(v -> parseExpressionNode(parserContext, v))
                .toArray(ISLISPExpressionNode[]::new);
        return new ISLISPCatchNode(tagForm, forms, sexpr.source());
    }

    ISLISPDefGlobalNode parseDefGlobal(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, 3);
        var name = downcast(args.get(1), Symbol.class);
        var init = parseExpressionNode(parserContext, args.get(2));
        return new ISLISPDefGlobalNode(parserContext.module, name, init, sexpr.source());
    }

    ISLISPDefConstantNode parseDefConstant(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, 3);
        var name = downcast(args.get(1), Symbol.class);
        var init = parseExpressionNode(parserContext, args.get(2));
        return new ISLISPDefConstantNode(parserContext.module, name, init, sexpr.source());
    }

    ISLISPTagBodyGoNode parseTagBodyGo(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, 2);
        var tagSymbol = downcast(args.get(1), Symbol.class);
        var maybeTagId = parserContext.tagbodyTags.get(tagSymbol.identityReference());
        if (maybeTagId.isPresent()) {
            return new ISLISPTagBodyGoNode(maybeTagId.get(), sexpr.source());
        }
        throw new ParsingException(sexpr.source(), "Not found tag " + tagSymbol);
    }

    ISLISPTagBodyNode parseTagBody(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 1, -1);
        var expressions = new ArrayList<SyntaxObject>();
        var tags = new HashMap<SymbolReference, Integer>();
        var tagSymbols = new ArrayList<SymbolReference>();
        for (var arg: args.subList(1, args.size())) {
            var maybeTag = tryDowncast(arg, Symbol.class);
            var maybePair = tryDowncast(arg, Pair.class);
            if (maybeTag.isPresent()) {
                var tag = maybeTag.get();
                tags.put(tag.identityReference(), expressions.size());
                tagSymbols.add(tag.identityReference());
            } else if (maybePair.isPresent()) {
                expressions.add(arg);
            } else {
                throw new ParsingException(arg.source(), "Tagbody part neither a symbol nor a complex expression.");
            }
        }
        var newContext = parserContext.pushTagbodyScope(tagSymbols);
        var tagIds = new int[tagSymbols.size()];
        var tagPosition = new int[tagSymbols.size()];
        for (int i = 0; i < tagSymbols.size(); i++) {
            var tagSymbol = tagSymbols.get(i);
            tagIds[i] = newContext.tagbodyTags.get(tagSymbol).get();
            tagPosition[i] = tags.get(tagSymbol);
        }
        var parsedExpressions = new ISLISPExpressionNode[expressions.size()];
        for (int i = 0; i < expressions.size(); i++) {
            parsedExpressions[i] = parseExpressionNode(newContext, expressions.get(i));
        }
        return new ISLISPTagBodyNode(tagIds, tagPosition, parsedExpressions, sexpr.source());
    }

    ISLISPSetqNode parseSetq(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, 3);
        var name = downcast(args.get(1), Symbol.class);
        var expr = parseExpressionNode(parserContext, args.get(2));
        var maybeVar = parserContext.variables.get(name.identityReference());
        if (maybeVar.isPresent()) {
            var variableContext = maybeVar.get();
            var index = parserContext.currentFrameDepth() - variableContext.frameDepth;
            parserContext.markCapturingUntil(variableContext.frameDepth);
            return new ISLISPSetqNode(parserContext.module, index, variableContext.slot, expr, sexpr.source());
        } else {
            return new ISLISPSetqNode(parserContext.module, name, expr, sexpr.source());
        }
    }

    SyntaxObject macroExpand(Symbol module, SyntaxObject form, boolean single) {
        var maybePair = tryDowncast(form, Pair.class);
        macro:
        if (maybePair.isPresent()) {
            List<SyntaxObject> lst = Utils.readList(maybePair.get());
            var maybeSymbol = tryDowncast(lst.get(0), Symbol.class);
            if (maybeSymbol.isEmpty()) {
                break macro;
            }
            var symbol = maybeSymbol.get();
            var maybeMacro = ISLISPContext.get(null).getModule(module).lookupMacro(symbol);
            if (maybeMacro != null) {
                var args = new ArrayList<Object>();
                args.add(null); // closure param
                for (var e: lst.subList(1, lst.size())) {
                    args.add(e.syntaxToDatum());
                }
                Object transformedSexpr;
                try {
                    transformedSexpr = maybeMacro.callTarget().call(args.toArray());
                } catch (Exception e) {
                    throw new ParsingException(
                        form.source(),
                        "Unexpected error during macro expansion; " + e.getMessage());
                }
                if (transformedSexpr instanceof Pair tp && !single) {
                    List<Object> parts;
                    try {
                        parts = Utils.readList(tp);
                    } catch (Utils.NotAList e) {
                        throw new ParsingException(form.source(), "Macro transformer returned not a list");
                    }
                    var newParts = parts.stream()
                            .map(part -> macroExpand(module, SyntaxObject.fromDatum(part, null), false))
                            .collect(Collectors.toList());
                    var transformedValue = Utils.listToValue(newParts);
                    return new SyntaxObject(transformedValue, form.source());
                } else {
                    return SyntaxObject.fromDatum(transformedSexpr, form.source());
                }
            }
        }
        return form;
    }

    ISLISPSetDynamicNode parseSetDynamic(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, 3);
        var initalizer = parseExpressionNode(parserContext, args.get(1));
        var symbol = downcast(args.get(2), Symbol.class);
        return new ISLISPSetDynamicNode(parserContext.module, symbol, initalizer, sexpr.source());
    }

    ISLISPDynamicLetNode parseDynamicLet(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, -1);
        var bindingList = requireList(args.get(1), -1, -1);
        var symbols = new Symbol[bindingList.size()];
        var initializers = new ISLISPExpressionNode[bindingList.size()];
        for (int i = 0; i < symbols.length; i++) {
            var bindingEntry = requireList(bindingList.get(i), 2, 2);
            symbols[i] = downcast(bindingEntry.get(0), Symbol.class);
            initializers[i] = parseExpressionNode(parserContext, bindingEntry.get(1));
        }
        var body = new ISLISPExpressionNode[args.size() - 2];
        for (int i = 0; i < body.length; i++) {
            body[i] = parseExpressionNode(parserContext, args.get(i + 2));
        }
        return new ISLISPDynamicLetNode(parserContext.module, symbols, initializers, body, sexpr.source());
    }

    ISLISPDynamicLookupNode parseDynamic(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, 2);
        var name = downcast(args.get(1), Symbol.class);
        return new ISLISPDynamicLookupNode(parserContext.module, name, sexpr.source());
    }

    ISLISPDefDynamicNode parseDefDynamic(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, 3);
        return new ISLISPDefDynamicNode(
                parserContext.module,
                downcast(args.get(1), Symbol.class),
                parseExpressionNode(parserContext, args.get(2)), sexpr.source());
    }

    ISLISPDefMethodNode parseDefMethod(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, -1);
        Symbol name;
        boolean setf;
        var targetMaybeSymbol = tryDowncast(args.get(1), Symbol.class);
        if (targetMaybeSymbol.isPresent()) {
            name = targetMaybeSymbol.get();
            setf = false;
        } else {
            var setfForm = requireList(args.get(1), 2, 2);
            var setfTargetCarMaybeSymbol = tryDowncast(setfForm.get(0), Symbol.class);
            if (!(setfTargetCarMaybeSymbol.isPresent()
                && setfTargetCarMaybeSymbol.get().name().equalsIgnoreCase("setf"))
            ) {
                throw new ParsingException(sexpr.source(), "Bad defmethod function spec");
            }
            name = downcast(setfForm.get(1), Symbol.class);
            setf = true;
        }
        var methodQualifiers = new ArrayList<String>();
        for (int i = 2; i < args.size(); i++) {
            var maybeSymbol = tryDowncast(args.get(i), Symbol.class);
            if (maybeSymbol.isPresent()) {
                var s = maybeSymbol.get();
                if (!s.identityReference().equals(ISLISPContext.get(null).getNil().identityReference())) {
                    methodQualifiers.add(s.name());
                }
            } else {
                break;
            }
        }
        var paramListIndex = 2 + methodQualifiers.size();
        var parameterList = requireList(args.get(paramListIndex), -1, -1);
        var plainParamList = new ArrayList<SyntaxObject>();
        // collect defmethod argument list into normal lambda list to resolve slots
        for (var el: parameterList) {
            var maybeSymbol = tryDowncast(el, Symbol.class);
            var maybePair = tryDowncast(el, Pair.class);
            if (maybeSymbol.isPresent()) {
                plainParamList.add(el);
            } else if (maybePair.isPresent()) {
                var paramWithType = requireList(el, 2, 2);
                plainParamList.add(paramWithType.get(0));
            }
        }
        parserContext = parserContext.pushFrameDescriptor();
        var slotsAndNewContext = processFrameDescriptorsForFunctionArguments(parserContext, plainParamList);
        // we know named slot count; collect their types to use for dispatch
        List<Symbol> paramTypes = new ArrayList<>();
        for (int i = 0; i < slotsAndNewContext.namedArgsSlots.length; i++) {
            var el = parameterList.get(i);
            var elMaybeSymbol = tryDowncast(el, Symbol.class);
            var elMaybePair = tryDowncast(el, Pair.class);
            if (elMaybeSymbol.isPresent()) {
                paramTypes.add(ISLISPContext.get(null).namedSymbol("<object>"));
            } else if (elMaybePair.isPresent()) {
                var paramWithType = requireList(el, 2, 2);
                paramTypes.add(downcast(paramWithType.get(1), Symbol.class));
            }
        }
        ParserContext bodyParserContext;
        ParserContext.VariableContext callNextMethodVar;
        ParserContext.VariableContext nextMethodPVar;
        ISLISPDefMethodNode.MethodQualifier methodQualifier = ISLISPDefMethodNode.MethodQualifier.none;
        if (methodQualifiers.contains(":before")) {
            if (methodQualifier != ISLISPDefMethodNode.MethodQualifier.none) {
                throw new ParsingException(sexpr.source(), "Incompatible method qualifiers");
            }
            methodQualifier = ISLISPDefMethodNode.MethodQualifier.before;
        }
        if (methodQualifiers.contains(":after")) {
            if (methodQualifier != ISLISPDefMethodNode.MethodQualifier.none) {
                throw new ParsingException(sexpr.source(), "Incompatible method qualifiers");
            }
            methodQualifier = ISLISPDefMethodNode.MethodQualifier.after;
        }
        if (methodQualifiers.contains(":around")) {
            if (methodQualifier != ISLISPDefMethodNode.MethodQualifier.none) {
                throw new ParsingException(sexpr.source(), "Incompatible method qualifiers");
            }
            methodQualifier = ISLISPDefMethodNode.MethodQualifier.around;
        }
        if (methodQualifier == ISLISPDefMethodNode.MethodQualifier.before
                || methodQualifier == ISLISPDefMethodNode.MethodQualifier.after
        ) {
            callNextMethodVar = null;
            nextMethodPVar = null;
            bodyParserContext = parserContext;
        } else {
            callNextMethodVar = new ParserContext.VariableContext();
            callNextMethodVar.slot = parserContext.frameBuilder.addSlot(FrameSlotKind.Object, null, null);
            callNextMethodVar.frameDepth = 0;
            callNextMethodVar.name = "call-next-method";
            nextMethodPVar = new ParserContext.VariableContext();
            nextMethodPVar.slot = parserContext.frameBuilder.addSlot(FrameSlotKind.Object, null, null);
            nextMethodPVar.frameDepth = 0;
            nextMethodPVar.name = "next-method-p";
            bodyParserContext = slotsAndNewContext.context.pushLexicalFunctionScope(Map.of(
                    ISLISPContext.get(null).namedSymbol("next-method-p").identityReference(), nextMethodPVar,
                    ISLISPContext.get(null).namedSymbol("call-next-method").identityReference(), callNextMethodVar
            ));
        }
        var bodyStatements = args.stream()
                .skip(paramListIndex + 1)
                .map(v -> parseExpressionNode(bodyParserContext, v))
                .toArray(ISLISPExpressionNode[]::new);
        var body = new ISLISPPrognNode(
                bodyStatements,
                span(
                        bodyStatements[0].getSourceSection(),
                        bodyStatements[bodyStatements.length - 1].getSourceSection()));
        body.setParserContext(bodyParserContext);
        var ctx = ISLISPContext.get(null);
        var callNextMethodSlot = (callNextMethodVar == null
                || !callNextMethodVar.isReferenced()) ? -1 : callNextMethodVar.slot;
        var nextMethodPSlot = (nextMethodPVar == null || !nextMethodPVar.isReferenced()) ? -1 : nextMethodPVar.slot;
        var usesNextMethod = callNextMethodSlot != -1 || nextMethodPSlot != -1;
        var userDefinedFunctionNode = new ISLISPUserDefinedFunctionNode(
                ctx.getLanguage(),
                body,
                slotsAndNewContext.namedArgsSlots,
                slotsAndNewContext.restArgsSlot,
                callNextMethodSlot,
                nextMethodPSlot,
                sexpr.source());
        var rootNode = new ISLISPRootNode(
                ctx.getLanguage(),
                new ISLISPExpressionNode[]{userDefinedFunctionNode},
                parserContext.frameBuilder.build());
        rootNode.setName(name.toString());
        return new ISLISPDefMethodNode(
                parserContext.module,
                methodQualifier,
                name,
                setf,
                paramTypes.toArray(Symbol[]::new),
                slotsAndNewContext.restArgsSlot != -1,
                usesNextMethod,
                rootNode,
                sexpr.source());
    }

    ISLISPDefClassNode parseDefClass(ParserContext parserContext, SyntaxObject sexpr) {
        var ctx = ISLISPContext.get(null);
        var args = requireList(sexpr, 4, -1);
        var className = downcast(args.get(1), Symbol.class);
        var parentClasses = new ArrayList<Symbol>();
        for (var e: requireList(args.get(2), -1, -1)) {
            parentClasses.add(downcast(e, Symbol.class));
        }
        var slots = new ArrayList<ISLISPDefClassNode.SlotDefinition>();
        for (var slot: requireList(args.get(3), -1, -1)) {
            var slotDef = new ISLISPDefClassNode.SlotDefinition();
            var slotMaybeSymbol = tryDowncast(slot, Symbol.class);
            if (slotMaybeSymbol.isPresent()) {
                slotDef.setName(slotMaybeSymbol.get());
            } else {
                var slotDefLst = requireList(slot, 1, -1);
                slotDef.setName(downcast(slotDefLst.get(0), Symbol.class));
                var readers = new ArrayList<Symbol>();
                var writters = new ArrayList<Symbol>();
                var accessors = new ArrayList<Symbol>();
                var boundp = new ArrayList<Symbol>();
                Symbol initArg = null;
                ISLISPRootNode initForm = null;

                for (int i = 1; i < slotDefLst.size(); i += 2) {
                    var key = downcast(slotDefLst.get(i), Symbol.class);
                    var value = slotDefLst.get(i + 1);
                    switch (key.name()) {
                        case ":reader" -> readers.add(downcast(value, Symbol.class));
                        case ":writer" -> writters.add(downcast(value, Symbol.class));
                        case ":accessor" -> accessors.add(downcast(value, Symbol.class));
                        case ":boundp" -> boundp.add(downcast(value, Symbol.class));
                        case ":initform" -> {
                            if (initForm != null) {
                                throw new ParsingException(slotDefLst.get(i).source(), "Duplicate init form");
                            }
                            var newParserContext = parserContext.pushFrameDescriptor();
                            var formExpression = parseExpressionNode(newParserContext, value);
                            initForm = new ISLISPRootNode(
                                    ctx.getLanguage(),
                                    new ISLISPExpressionNode[]{formExpression},
                                    newParserContext.frameBuilder.build());
                        }
                        case ":initarg" -> {
                            if (initArg != null) {
                                throw new ParsingException(slotDefLst.get(i).source(), "Duplicate init arg");
                            }
                            initArg = downcast(value, Symbol.class);
                        }
                        default -> throw new ParsingException(slotDefLst.get(i).source(), "Unknown defclass option");
                    }
                }
                slotDef.setInitArg(initArg);
                slotDef.setInitializer(initForm);
                slotDef.setAccessorName(accessors.toArray(Symbol[]::new));
                slotDef.setReaderName(readers.toArray(Symbol[]::new));
                slotDef.setWriterName(writters.toArray(Symbol[]::new));
                slotDef.setBoundpName(boundp.toArray(Symbol[]::new));
            }
            slots.add(slotDef);
        }
        var isAbstract = false;
        for (var e: args.subList(4, args.size())) {
            var opt = requireList(e, 2, 2);
            var key = downcast(opt.get(0), Symbol.class);
            if (key.name().equals(":abstractp")) {
                var value = downcast(opt.get(1), Symbol.class);
                isAbstract = !(value.identityReference().getId() == ctx.getNil().identityReference().getId());
            }
        }
        return new ISLISPDefClassNode(
            ctx.getLanguage(),
            parserContext.module,
            className,
            parentClasses,
            slots,
            isAbstract,
            sexpr.source());
    }

    ISLISPDefGenericNode parseDefGeneric(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, 3);
        Symbol name;
        boolean setf;
        var targetMaybeSymbol = tryDowncast(args.get(1), Symbol.class);
        if (targetMaybeSymbol.isPresent()) {
            name = targetMaybeSymbol.get();
            setf = false;
        } else {
            var setfForm = requireList(args.get(1), 2, 2);
            var setfCarMaybeSymbol = tryDowncast(setfForm.get(0), Symbol.class);
            if (setfCarMaybeSymbol.isEmpty() || !setfCarMaybeSymbol.get().name().equalsIgnoreCase("setf")) {
                throw new ParsingException(sexpr.source(), "Bad defgeneric function spec");
            }
            name = downcast(setfForm.get(1), Symbol.class);
            setf = true;
        }
        //TODO :rest
        var lambdaList = requireList(args.get(2), -1, -1);
        return new ISLISPDefGenericNode(parserContext.module, name, setf, lambdaList.size(), false, sexpr.source());
    }

    ISLISPReturnFromNode parseReturnFrom(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, 3);
        var name = downcast(args.get(1), Symbol.class);
        var blockId = parserContext.blocks.get(name.identityReference())
                .orElseThrow(() -> new ParsingException(sexpr.source(), "Bogus return-from"));
        var expression = parseExpressionNode(parserContext, args.get(2));
        return new ISLISPReturnFromNode(blockId, expression, sexpr.source());
    }

    ISLISPBlockNode parseBlock(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, -1);
        var name = downcast(args.get(1), Symbol.class);
        var newContext = parserContext.pushBlockScope(name.identityReference());
        var blockId = newContext.blocks.get(name.identityReference())
                .orElseThrow(() -> new ParsingException(sexpr.source(), "Should never happen"));
        ISLISPExpressionNode[] expressions = new ISLISPExpressionNode[args.size() - 2];
        for (int i = 2; i < args.size(); i++) {
            expressions[i - 2] = parseExpressionNode(newContext, args.get(i));
        }
        return new ISLISPBlockNode(blockId, expressions, sexpr.source());
    }

    ISLISPLiteralNode parseQuote(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, 2);
        return new ISLISPLiteralNode(args.get(1).syntaxToDatum(), sexpr.source());
    }

    ISLISPExpressionNode parseDebuggerNode(ParserContext parserContext, SyntaxObject sexpr) {
        return new ISLISPDebuggerNode(sexpr.source());
    }

    ISLISPExpressionNode parseIndirectFunCall(ParserContext parserContext, SyntaxObject sexpr, boolean lastArgRest) {
        var args = requireList(sexpr, 2, -1);
        var argNodes = new ArrayList<ISLISPExpressionNode>();
        for (var arg : args.subList(1, args.size())) {
            argNodes.add(parseExpressionNode(parserContext, arg));
        }
        return new ISLISPIndirectFunctionCallNode(
                argNodes.get(0),
                argNodes.subList(1, argNodes.size()).toArray(ISLISPExpressionNode[]::new),
                lastArgRest,
                sexpr.source());
    }

    ISLISPExpressionNode parseDirectSetfFunctionCall(
        ParserContext parserContext,
        SyntaxObject sexpr,
        List<SyntaxObject> placeList,
        SyntaxObject value
    ) {
        var name = downcast(placeList.get(0), Symbol.class);
        var args = new ArrayList<ISLISPExpressionNode>();
        args.add(parseExpressionNode(parserContext, value));
        for (int i = 1; i < placeList.size(); i++) {
            args.add(parseExpressionNode(parserContext, placeList.get(i)));
        }
        return new ISLISPGlobalFunctionCallNode(
            parserContext.module,
            name,
            true,
            args.toArray(ISLISPExpressionNode[]::new),
            sexpr.source());
    }

    ISLISPExpressionNode parseDirectFunctionCall(
            ParserContext parserContext,
            SyntaxObject sexpr
    ) {
        var args = requireList(sexpr, 1, -1);
        var argNodes = new ArrayList<ISLISPExpressionNode>();
        var name = downcast(args.get(0), Symbol.class);
        for (var arg : args.subList(1, args.size())) {
            argNodes.add(parseExpressionNode(parserContext, arg));
        }
        var maybeVar = parserContext.localFunctions.get(name.identityReference());
        if (maybeVar.isPresent()) {
            var variableContext = maybeVar.get();
            variableContext.markReferenced();
            var index = parserContext.currentFrameDepth() - variableContext.frameDepth;
            parserContext.markCapturingUntil(variableContext.frameDepth);
            var functionLookup = new ISLISPLexicalIdentifierNode(index, variableContext.slot, args.get(0).source());
            return new ISLISPIndirectFunctionCallNode(
                    functionLookup,
                    argNodes.toArray(ISLISPExpressionNode[]::new),
                    false,
                    sexpr.source());
        } else {
            return new ISLISPGlobalFunctionCallNode(
                parserContext.module,
                name,
                false,
                argNodes.toArray(ISLISPExpressionNode[]::new),
                sexpr.source());
        }
    }

    ISLISPDirectLambdaCallNode parseDirectLambdaCall(
            ParserContext parserContext,
            ISLISPLambdaNode lambdaNode,
            SyntaxObject sexpr
    ) {
        var args = requireList(sexpr, 1, -1);
        var argNodes = new ArrayList<ISLISPExpressionNode>();
        for (var arg : args.subList(1, args.size())) {
            argNodes.add(parseExpressionNode(parserContext, arg));
        }
        return new ISLISPDirectLambdaCallNode(
            lambdaNode,
            argNodes.toArray(ISLISPExpressionNode[]::new),
            sexpr.source());
    }

    ISLISPLambdaNode makeLambdaNode(
        ParserContext parserContext,
        SyntaxObject argList,
        List<SyntaxObject> bodyExprs,
        SourceSection source
    ) {
        parserContext = parserContext.pushFrameDescriptor();
        var slotsAndNewContext =
            processFrameDescriptorsForFunctionArguments(parserContext.pushClosureScope(), argList);
        var bodyStatements = bodyExprs.stream()
            .map(v -> parseExpressionNode(slotsAndNewContext.context, v))
            .toArray(ISLISPExpressionNode[]::new);
        var body = new ISLISPPrognNode(
            bodyStatements,
            span(
                bodyStatements[0].getSourceSection(),
                bodyStatements[bodyStatements.length - 1].getSourceSection()));
        body.setParserContext(slotsAndNewContext.context);
        var ctx = ISLISPContext.get(null);
        var userDefinedFunctionNode = new ISLISPUserDefinedFunctionNode(
            ctx.getLanguage(),
            body,
            slotsAndNewContext.namedArgsSlots,
            slotsAndNewContext.restArgsSlot,
            -1,
            -1,
            source);
        var rootNode = new ISLISPRootNode(
            ctx.getLanguage(),
            new ISLISPExpressionNode[]{userDefinedFunctionNode},
            slotsAndNewContext.context.frameBuilder.build());
        rootNode.setName("(anonymous)");
        return new ISLISPLambdaNode(slotsAndNewContext.context.currentClosureIsCapturing(), rootNode);
    }

    ISLISPLambdaNode parseLambda(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, -1);
        return makeLambdaNode(parserContext, args.get(1), args.subList(2, args.size()), sexpr.source());
    }

    ISLISPDefunNode parseDefun(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, -1);
        var restList = args.subList(1, args.size());
        var name = downcast(restList.get(0), Symbol.class);
        parserContext = parserContext.pushFrameDescriptor();
        var slotsAndNewContext = processFrameDescriptorsForFunctionArguments(parserContext, restList.get(1));
        var bodyStatements = restList.stream()
                .skip(2)
                .map(v -> parseExpressionNode(slotsAndNewContext.context, v))
                .toList();
        // if body has multiple expressions, and first one is string literal,
        // treat it as a documentation string
        String documentation = null;
        if (bodyStatements.size() > 1
            && bodyStatements.get(0) instanceof ISLISPLiteralNode literalNode
            && literalNode.getValue() instanceof String s
        ) {
            documentation = s;
            bodyStatements = bodyStatements.subList(1, bodyStatements.size());
        }
        // TODO use these fields to generate set-documentation expression
        String descriptionDocumentation = null;
        String returnTypeDocumentation = null;
        if (documentation != null) {
            var r = DocstringParser.parseDocstring(documentation);
            descriptionDocumentation = r.description();
            returnTypeDocumentation = r.returnType();
        }
        var body = new ISLISPPrognNode(
                bodyStatements.toArray(ISLISPExpressionNode[]::new),
                sexpr.source());
        body.setParserContext(slotsAndNewContext.context);
        var ctx = ISLISPContext.get(null);
        var userDefinedFunctionNode = new ISLISPUserDefinedFunctionNode(
                ctx.getLanguage(),
                body,
                slotsAndNewContext.namedArgsSlots,
                slotsAndNewContext.restArgsSlot,
                -1,
                -1,
                sexpr.source());
        var rootNode = new ISLISPRootNode(
                ctx.getLanguage(),
                new ISLISPExpressionNode[]{userDefinedFunctionNode},
                parserContext.frameBuilder.build());
        rootNode.setName(name.name());
        rootNode.setSourceSection(sexpr.source());
        int argcMask;
        if (slotsAndNewContext.restArgsSlot == -1) {
            argcMask = ISLISPBuiltinFunctionRootNode.arg(slotsAndNewContext.namedArgsSlots.length);
        } else {
            argcMask = ISLISPBuiltinFunctionRootNode.vararg(slotsAndNewContext.namedArgsSlots.length);
        }
        var functionDocumentation = new LispFunction.Meta(
            name.name(),
            argcMask
        );
        return new ISLISPDefunNode(parserContext.module, name, rootNode, functionDocumentation);
    }

    SlotsAndNewContext processFrameDescriptorsForFunctionArguments(
            ParserContext parserContext,
            SyntaxObject parameterList
    ) {
        var args = requireList(parameterList, -1, -1)
                .stream()
                .peek(v -> {
                    downcast(v, Symbol.class);
                })
                .collect(Collectors.toList());
        return processFrameDescriptorsForFunctionArguments(parserContext, args);
    }

    SlotsAndNewContext processFrameDescriptorsForFunctionArguments(
            ParserContext parserContext,
            List<SyntaxObject> parameterList
    ) {
        var restSlot = -1;
        var positionalArgumentSlots = new ArrayList<Integer>();
        var variables = new HashMap<SymbolReference, ParserContext.VariableContext>();
        int stateNamedArgs = 0;
        int stateAfterRestKw = 1;
        int stateAfterRestArg = 2;
        int state = stateNamedArgs;
        for (var argStx: parameterList) {
            var arg = downcast(argStx, Symbol.class);
            var isRestKw = "&rest".equals(arg.name()) || ":rest".equals(arg.name());
            if (state == stateNamedArgs && !isRestKw) {
                var slot = parserContext.frameBuilder.addSlot(FrameSlotKind.Object, null, null);
                positionalArgumentSlots.add(slot);
                var variableContext = new ParserContext.VariableContext();
                variableContext.frameDepth = parserContext.currentFrameDepth();
                variableContext.slot = slot;
                variableContext.name = arg.name();
                variableContext.declarationLocation = argStx.source();
                variables.put(arg.identityReference(), variableContext);
            } else if (state == stateNamedArgs && isRestKw) {
                state = stateAfterRestKw;
            } else if (state == stateAfterRestKw && !isRestKw) {
                state = stateAfterRestArg;
                restSlot = parserContext.frameBuilder.addSlot(FrameSlotKind.Object, null, null);
                var variableContext = new ParserContext.VariableContext();
                variableContext.frameDepth = parserContext.currentFrameDepth();
                variableContext.slot = restSlot;
                variableContext.name = arg.name();
                variableContext.declarationLocation = argStx.source();
                variables.put(arg.identityReference(), variableContext);
            } else if (state == stateAfterRestArg) {
                throw new ParsingException(argStx.source(), "Multiple symbols after :rest");
            } else {
                throw new ParsingException(argStx.source(), "Bad parameter list form");
            }
        }
        var argSlots = new int[positionalArgumentSlots.size()];
        for (var i = 0; i < positionalArgumentSlots.size(); i++) {
            argSlots[i] = positionalArgumentSlots.get(i);
        }
        var newContext = parserContext.pushLexicalScope(variables);
        var result = new SlotsAndNewContext();
        result.namedArgsSlots = argSlots;
        result.context = newContext;
        result.restArgsSlot = restSlot;
        return result;
    }

    ISLISPPrognNode parseProgn(ParserContext parserContext, SyntaxObject sexpr, boolean isTopLevel)  {
        var args = requireList(sexpr, 1, -1);
        var bodyStatements = new ArrayList<ISLISPExpressionNode>();
        for (var e: args.subList(1, args.size())) {
            bodyStatements.add(parseExpressionNode(parserContext, e, isTopLevel));
        }
        return new ISLISPPrognNode(bodyStatements.toArray(ISLISPExpressionNode[]::new), sexpr.source());
    }

    ISLISPExpressionNode parseFunctionRef(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, 2);
        var name = downcast(args.get(1), Symbol.class);
        var maybeVar = parserContext.localFunctions.get(name.identityReference());
        if (maybeVar.isPresent()) {
            var variableContext = maybeVar.get();
            variableContext.markReferenced();
            var index = parserContext.currentFrameDepth() - variableContext.frameDepth;
            parserContext.markCapturingUntil(variableContext.frameDepth);
            return new ISLISPLexicalIdentifierNode(index, variableContext.slot, sexpr.source());
        } else {
            return new ISLISPFunctionRefNode(parserContext.module, name, sexpr.source());
        }
    }

    ISLISPClassRefNode parseClassRef(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, 2);
        var name = downcast(args.get(1), Symbol.class);
        return new ISLISPClassRefNode(parserContext.module, name, sexpr.source());
    }

    ISLISPIfNode parseIfNode(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 3, 4);
        var body = new ArrayList<ISLISPExpressionNode>();
        for (var e: args.subList(1, args.size())) {
            body.add(parseExpressionNode(parserContext, e));
        }
        var test = body.get(0);
        var truthy = body.get(1);
        var falsy = body.size() == 2 ? new ISLISPLiteralNode(ISLISPContext.get(null).getNil(), null) : body.get(2);
        return new ISLISPIfNode(test, truthy, falsy, sexpr.source());
    }

    ISLISPDefMacroNode parseDefMacro(ParserContext parserContext, SyntaxObject sexpr) {
        return new ISLISPDefMacroNode(parseDefun(parserContext, sexpr));
    }

    ISLISPQuasiquoteNode parseQuasiquote(ParserContext parserContext, SyntaxObject sexpr) {
        var qq = QuasiquoteTree.parseQuasiquoteTree(sexpr.source(), sexpr);
        var childNodes = new ISLISPExpressionNode[qq.expressions().length];
        for (var i = 0; i < childNodes.length; i++) {
            childNodes[i] = parseExpressionNode(parserContext, qq.expressions()[i]);
        }
        return new ISLISPQuasiquoteNode(sexpr.source(), qq.tree(), childNodes);
    }

    ISLISPLetNode parseLetNode(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, -1);
        var variablesList = requireList(args.get(1), -1, -1);
        var bodyExpressions = args.subList(2, args.size());
        var variableSlots = new int[variablesList.size()];
        var variableInitializers = new ISLISPExpressionNode[variablesList.size()];
        var variableNameMap = new HashMap<SymbolReference, ParserContext.VariableContext>();
        for (var i = 0; i < variablesList.size(); i++) {
            var variable = requireList(variablesList.get(i), 2, 2);
            var variableName = downcast(variable.get(0), Symbol.class);
            var variableInitializer = variable.get(1);
            variableSlots[i] = parserContext.frameBuilder.addSlot(FrameSlotKind.Object, null, null);
            variableInitializers[i] = parseExpressionNode(parserContext, variableInitializer);
            if (variableNameMap.containsKey(variableName.identityReference())) {
                throw new ParsingException(sexpr.source(), "Duplicate variable declaration in let");
            }
            var variableContext = new ParserContext.VariableContext();
            variableContext.slot = variableSlots[i];
            variableContext.frameDepth = parserContext.currentFrameDepth();
            variableContext.name = variableName.name();
            variableContext.declarationLocation = variable.get(0).source();
            variableNameMap.put(variableName.identityReference(), variableContext);
        }
        parserContext = parserContext.pushLexicalScope(variableNameMap);
        var body = new ISLISPExpressionNode[bodyExpressions.size()];
        for (int i = 0; i < bodyExpressions.size(); i++) {
            body[i] = parseExpressionNode(parserContext, bodyExpressions.get(i));
            body[i].setParserContext(parserContext);
        }
        return new ISLISPLetNode(variableSlots, variableInitializers, body, sexpr.source());
    }

    ISLISPLetNode parseLetStarNode(ParserContext parserContext, SyntaxObject sexpr) {
        var args = requireList(sexpr, 2, -1);
        var variablesList = requireList(args.get(1), -1, -1);
        var bodyExpressions = args.subList(2, args.size());
        var variableSlots = new int[variablesList.size()];
        var variableInitializers = new ISLISPExpressionNode[variablesList.size()];
        for (var i = 0; i < variablesList.size(); i++) {
            var variable = requireList(variablesList.get(i), 2, 2);
            var variableName = downcast(variable.get(0), Symbol.class);
            var variableInitializer = variable.get(1);
            variableSlots[i] = parserContext.frameBuilder.addSlot(FrameSlotKind.Object, null, null);
            variableInitializers[i] = parseExpressionNode(parserContext, variableInitializer);
            variableInitializers[i].setParserContext(parserContext);
            var variableContext = new ParserContext.VariableContext();
            variableContext.slot = variableSlots[i];
            variableContext.frameDepth = parserContext.currentFrameDepth();
            variableContext.name = variableName.name();
            variableContext.declarationLocation = variable.get(0).source();
            parserContext = parserContext.pushLexicalScope(Map.of(variableName.identityReference(), variableContext));
        }
        var body = new ISLISPExpressionNode[bodyExpressions.size()];
        for (int i = 0; i < bodyExpressions.size(); i++) {
            body[i] = parseExpressionNode(parserContext, bodyExpressions.get(i));
        }
        return new ISLISPLetNode(variableSlots, variableInitializers, body, sexpr.source());
    }

    ISLISPLetNode parseFletNode(ParserContext parserContext, SyntaxObject sexpr) {
        return parseFunctionLetNode(parserContext, sexpr, false);
    }

    ISLISPLetNode parseLabelsNode(ParserContext parserContext, SyntaxObject sexpr) {
        return parseFunctionLetNode(parserContext, sexpr, true);
    }

    ISLISPLetNode parseFunctionLetNode(ParserContext parserContext, SyntaxObject sexpr, boolean augmentFunctionScope) {
        var args = requireList(sexpr, 2, -1);
        var functionList = requireList(args.get(1), -1, -1);
        var bindingSlots = new int[functionList.size()];
        var lambdaInitializers = new ISLISPExpressionNode[functionList.size()];
        var bindingNameMap = new HashMap<SymbolReference, ParserContext.VariableContext>();
        for (int i = 0; i < functionList.size(); i++) {
            var function = requireList(functionList.get(i), 3, -1);
            var name = downcast(function.get(0), Symbol.class);
            bindingSlots[i] = parserContext.frameBuilder.addSlot(FrameSlotKind.Object, null, null);
            var variableContext = new ParserContext.VariableContext();
            variableContext.slot = bindingSlots[i];
            variableContext.frameDepth = parserContext.currentFrameDepth();
            variableContext.name = name.name();
            variableContext.declarationLocation = function.get(0).source();
            if (bindingNameMap.containsKey(name.identityReference())) {
                throw new ParsingException(sexpr.source(), "Duplicate variable declaration.");
            }
            bindingNameMap.put(name.identityReference(), variableContext);
        }
        var augmentedParserContext = parserContext.pushLexicalFunctionScope(bindingNameMap);
        var lambdaBodyContext = augmentFunctionScope
            ? augmentedParserContext
            : parserContext;
        for (int i = 0; i < functionList.size(); i++) {
            var function = requireList(functionList.get(i), 3, -1);
            var argumentList = function.get(1);
            var body = function.subList(2, function.size());
            lambdaInitializers[i] = makeLambdaNode(lambdaBodyContext, argumentList, body, functionList.get(i).source());
        }
        var body = args
            .stream()
            .skip(2)
            .map(e -> parseExpressionNode(augmentedParserContext, e))
            .toArray(ISLISPExpressionNode[]::new);
        return new ISLISPLetNode(bindingSlots, lambdaInitializers, body, sexpr.source());
    }

    ISLISPUnwindProtectNode parseUnwindProtectNode(
            ParserContext parserContext,
            SyntaxObject sexpr
    ) {
        var args = requireList(sexpr, 2, -1);
        var body = parseExpressionNode(parserContext, args.get(1));
        var cleanups = new ISLISPExpressionNode[args.size() - 2];
        for (int i = 0; i < cleanups.length; i++) {
            cleanups[i] = parseExpressionNode(parserContext, args.get(i + 2));
        }
        return new ISLISPUnwindProtectNode(body, cleanups, sexpr.source());
    }

    ISLISPDeclaimNode parseDeclaim(ParserContext context, SyntaxObject sexpr) {
        var lst = new ArrayList<Declaration>();
        var args = requireList(sexpr, 1, -1);
        for (var arg: args.subList(1, args.size())) {
            var declarationSexpr = requireList(arg, 1, -1);
            var maybeSymbol = tryDowncast(declarationSexpr.get(0), Symbol.class);
            if (maybeSymbol.isPresent() && maybeSymbol.get().name().equalsIgnoreCase("inline")) {
                for (int i = 1; i < declarationSexpr.size(); i++) {
                    var symbolRef = downcast(declarationSexpr.get(i), Symbol.class);
                    lst.add(new Declaration.Inline(symbolRef));
                }
            }
        }
        return new ISLISPDeclaimNode(context.module, lst, sexpr.source());
    }

    <T> T downcast(SyntaxObject value, Class<T> clazz) throws ParsingException {
        var v = value.value();
        if (clazz.isAssignableFrom(v.getClass())) {
            return (T) v;
        }
        throw new ParsingException(
            value.source(),
            "Expected " + clazz.getSimpleName() + "; was " + value.getClass().getSimpleName() + ".");
    }

    <T> Optional<T> tryDowncast(SyntaxObject value, Class<T> clazz) {
        var v = value.value();
        if (clazz.isAssignableFrom(v.getClass())) {
            return Optional.of((T) v);
        }
        return Optional.empty();
    }

    Optional<Symbol> carSymbol(SyntaxObject o) {
        if (o.value() instanceof Pair p && p.car() instanceof SyntaxObject car && car.value() instanceof Symbol s) {
            return Optional.of(s);
        }
        return Optional.empty();
    }

    List<SyntaxObject> requireList(SyntaxObject value, int minLength, int maxLength) throws ParsingException {
        if (value.value() instanceof Pair || (value.value() instanceof Symbol s && s.name().equals("nil"))) {
            List<SyntaxObject> lst;
            try {
                lst = Utils.readList(value.value());
            } catch (Utils.NotAList e) {
                throw new ParsingException(
                    value.source(),
                    "Failed to read a list literal");
            }
            if (minLength >= 0 && minLength == maxLength && lst.size() != minLength) {
                throw new ParsingException(
                    value.source(),
                    "Expected a list of length " + minLength + "; was " + lst.size() + ".");
            }
            if (minLength >= 0 && lst.size() < minLength) {
                throw new ParsingException(
                    value.source(),
                    "Expected a list of at least length " + minLength + "; was " + lst.size() + ".");
            }
            if (maxLength >= 0 && lst.size() > maxLength) {
                throw new ParsingException(
                    value.source(),
                    "Expected a list of at most length " + minLength + "; was " + lst.size() + ".");
            }
            return lst;
        }
        throw new ParsingException(
            value.source(),
            "Expected a list; was " + value.getClass().getSimpleName() + ".");
    }

    /**
     * Loads all given modules (and all their transitive dependencies).
     *
     * @param requires list of modules to load
     */
    public void ensureRequiresLoaded(List<Symbol> requires) {
        var ctx = ISLISPContext.get(null);
        for (var req: requires) {
            if (ctx.getModule(req) == null) {
                if (moduleLoadInProgress.contains(req)) {
                    throw new ParsingException(null, "Cyclical import detected");
                }
                moduleLoadInProgress.add(req);
                loadModule(req);
                moduleLoadInProgress.remove(req);
            }
        }
    }

    void loadModule(Symbol module) {
        try {
            var ctx = ISLISPContext.get(null);
            var file = locateModuleSourceFile(module);
            var source = Source.newBuilder("islisp", file).build();
            var moduleSource = parseModuleSource(source);
            ensureRequiresLoaded(moduleSource.requires());
            ctx.createModule(moduleSource.name(), moduleSource.requires(), moduleSource.provides());
            var root = new ISLISPRootNode(
                    ctx.getLanguage(),
                    new ISLISPExpressionNode[]{new ISLISPModuleNode(this, moduleSource)},
                    null
            );
            root.getCallTarget().call();
        } catch (IOException e) {
            throw new ParsingException(
                null,
                "Failed to load module source for " + module + ". " + e.getMessage());
        }
    }

    TruffleFile locateModuleSourceFile(Symbol module) {
        var relativeFileName = module.name().replace('.', '/') + ".lisp";
        var env = ISLISPContext.get(null).getEnv();
        for (var rootPath: env.getOptions().get(ISLISPTruffleLanguage.Sourcepath).split(":")) {
            var root = env.getPublicTruffleFile(rootPath);
            var resolved = root.resolve(relativeFileName);
            if (resolved.exists()) {
                return resolved;
            }
        }
        throw new ParsingException(null, "Failed to find module source for " + module + ".");
    }

    static class SlotsAndNewContext {
        int[] namedArgsSlots;
        int restArgsSlot;
        ParserContext context;
    }
}
