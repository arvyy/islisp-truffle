package com.github.arvyy.islisp;

import com.github.arvyy.islisp.functions.*;
import com.github.arvyy.islisp.nodes.ISLISPDefGenericExecutionNodeGen;
import com.github.arvyy.islisp.parser.ParsingException;
import com.github.arvyy.islisp.parser.SyntaxObject;
import com.github.arvyy.islisp.runtime.*;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.CompilerDirectives.TruffleBoundary;
import com.oracle.truffle.api.TruffleLanguage.Env;
import com.oracle.truffle.api.interop.InteropLibrary;
import com.oracle.truffle.api.interop.TruffleObject;
import com.oracle.truffle.api.interop.UnknownIdentifierException;
import com.oracle.truffle.api.interop.UnsupportedMessageException;
import com.oracle.truffle.api.library.ExportLibrary;
import com.oracle.truffle.api.library.ExportMessage;
import com.oracle.truffle.api.nodes.Node;
import com.oracle.truffle.api.utilities.CyclicAssumption;

import java.util.*;
import java.util.function.Function;

/**
 * Context class holding all active data for the execution.
 */
public class ISLISPContext {

    private static final TruffleLanguage.ContextReference<ISLISPContext> CTX_REF
            = TruffleLanguage.ContextReference.create(ISLISPTruffleLanguage.class);

    /**
     * Get current islisp context.
     *
     * @param node node where context used, can be null.
     * @return context
     */
    public static ISLISPContext get(Node node) {
        return CTX_REF.get(node);
     }
    private final ISLISPTruffleLanguage language;
    private final Env env;

    @CompilerDirectives.CompilationFinal
    private Symbol nil;

    @CompilerDirectives.CompilationFinal
    private Symbol t;

    private final Map<Symbol, ISLISPModule> modules;
    private final Map<Symbol, CyclicAssumption> modulesNotReloadedAssumptions;
    private ISLISPModule currentModule = null;

    private final Map<SymbolReference, Map<SymbolReference, ValueReference>> symbolProperties;
    private final Map<String, SymbolReference> symbols;
    private final ValueReference currentOutputStream;
    private final ValueReference currentInputStream;
    private final ValueReference currentErrorStream;

    private HandlerChain handlerChain;

    /**
     * Create islisp context.
     *
     * @param language
     * @param env
     */
    public ISLISPContext(ISLISPTruffleLanguage language, Env env) {
        this.language = language;
        this.env = env;
        symbols = new HashMap<>();
        modules = new HashMap<>();
        modulesNotReloadedAssumptions = new HashMap<>();
        modules.put(namedSymbol("ROOT"), new ISLISPModule(namedSymbol("ROOT")));
        modulesNotReloadedAssumptions.put(
                namedSymbol("ROOT"),
                new CyclicAssumption("Reload for module ROOT"));
        var truffleModule = new ISLISPModule(namedSymbol("builtin.truffle"));
        truffleModule.addImport(modules.get(namedSymbol("ROOT")));
        modules.put(namedSymbol("builtin.truffle"), truffleModule);
        modulesNotReloadedAssumptions.put(
                namedSymbol("builtin.truffle"),
                new CyclicAssumption("Reload for module builtin.truffle"));
        var introspectionModule = new ISLISPModule(namedSymbol("builtin.introspection"));
        introspectionModule.addImport(modules.get(namedSymbol("ROOT")));
        modules.put(namedSymbol("builtin.introspection"), introspectionModule);
        modulesNotReloadedAssumptions.put(
                namedSymbol("builtin.introspection"),
                new CyclicAssumption("Reload for module builtin.introspection"));
        symbolProperties = new HashMap<>();
        currentOutputStream = new ValueReference(new LispStream(null, env.out()), false, null);
        currentInputStream = new ValueReference(new LispStream(env.in(), null), false, null);
        currentErrorStream = new ValueReference(new LispStream(null, env.err()), false, null);
        initBuiltinVars();
        initBuiltinClasses();
        initGlobalFunctions();
        initSetfExpanders();
    }

    /**
     * Get module by name.
     *
     * @param module name
     * @return module instance, or null if not defined
     */
    @CompilerDirectives.TruffleBoundary
    public ISLISPModule getModule(Symbol module) {
        return modules.get(module);
    }

    /**
     * Get cyclic assumption, invalidated whenever a module is reloaded.
     *
     * @param module name
     * @return assumption for checking if it was reloaded
     */
    @CompilerDirectives.TruffleBoundary
    public CyclicAssumption getModuleNotReloadedAssumption(Symbol module) {
        return modulesNotReloadedAssumptions.get(module);
    }

    /**
     * Get root (prelude) module.
     *
     * @return module instance.
     */
    @CompilerDirectives.TruffleBoundary
    public ISLISPModule getRootModule() {
        return modules.get(namedSymbol("ROOT"));
    }

    private ISLISPModule getModule(String module) {
        return modules.get(namedSymbol(module));
    }

    /**
     * Create a module and include it in the context.
     * All necessary module's dependency should already be loaded.
     *
     * @param module module name
     * @param requiredModules list of required modules, must exist.
     * @param exports list of exports.
     * @return reference to created module object
     */
    public ISLISPModule createModule(Symbol module, List<Symbol> requiredModules, List<Symbol> exports) {
        if (modules.containsKey(module)) {
            throw new ParsingException(null, "Module already defined: " + module);
        }
        var m = new ISLISPModule(module);
        m.addImport(getRootModule());
        for (var req: requiredModules) {
            if (!modules.containsKey(req)) {
                throw new ParsingException(null, "No module found: " + req);
            }
            m.addImport(modules.get(req));
        }
        for (var export: exports) {
            m.addExport(export);
        }
        modules.put(module, m);
        modulesNotReloadedAssumptions.put(module, new CyclicAssumption("Reload for module " + module));
        return m;
    }

    /**
    * Update information on which module is currently being executed.
    * @param m module
    */
    public void setCurrentModule(ISLISPModule m) {
        currentModule = m;
    }

    /**
    * Get reference to currently executed module.
    * @return current module
    */
    public ISLISPModule getCurrentModule() {
        return currentModule;
    }

    /**
     * Push handler into active handler stack, making it first handler to be hit by the condition signal.
     * @param f handler function
     */
    public void pushHandler(LispFunction f) {
        handlerChain = new HandlerChain(f, handlerChain);
    }

    /**
     * Pop a signal handler from the active handler stack.
     *
     * @return popped handler
     */
    public LispFunction popHandler() {
        if (handlerChain == null) {
            return null;
        }
        var f = handlerChain.handler();
        handlerChain = handlerChain.rest();
        return f;
    }

    void initGlobalFunction(String name, Function<TruffleLanguage<?>, LispFunction> f) {
        getRootModule().registerFunction(namedSymbol(name), f.apply(language));
    }

    void initGlobalFunction(String name, LispFunction f) {
        getRootModule().registerFunction(namedSymbol(name), f);
    }

    void initTruffleLibFunction(String name, Function<TruffleLanguage<?>, LispFunction> f) {
        getModule("builtin.truffle").registerFunction(namedSymbol(name), f.apply(language));
    }

    void initIntrospectionLibFunction(String name, Function<TruffleLanguage<?>, LispFunction> f) {
        getModule("builtin.introspection").registerFunction(namedSymbol(name), f.apply(language));
    }

    void initIntrospectionLibFunction(String name, LispFunction f) {
        getModule("builtin.introspection").registerFunction(namedSymbol(name), f);
    }

    /**
     * Initialize builtin functions into function namespace storage.
     */
    void initGlobalFunctions() {
        // standard
        initGlobalFunction("+", ISLISPAddNodeGen.create(language).makeLispFunction());
        initGlobalFunction("-", ISLISPSubtractNodeGen.create(language).makeLispFunction());
        initGlobalFunction("*", ISLISPMul::makeLispFunction);
        initGlobalFunction("=", ISLISPNumericEqual::makeLispFunction);
        initGlobalFunction(">", ISLISPNumericGt::makeLispFunction);
        initGlobalFunction("aref", ISLISPArefNodeGen.create(language).makeLispFunction());
        initGlobalFunction("car", ISLISPCarNodeGen.create(language).makeLispFunction());
        initGlobalFunction("cdr", ISLISPCdrNodeGen.create(language).makeLispFunction());
        initGlobalFunction("ceiling", ISLISPRoundingFunctions::makeLispFunctionCeiling);
        initGlobalFunction("char=", ISLISPCharEqualNodeGen.create(language).makeLispFunction());
        initGlobalFunction("char<", ISLISPCharLtNodeGen.create(language).makeLispFunction());
        initGlobalFunction("class-of", ISLISPClassOfNodeGen.create(language).makeLispFunction());
        initGlobalFunction("close", new ISLISPClose(language).makeLispFunction());
        initGlobalFunction("cons", new ISLISPCons(language).makeLispFunction());
        initGlobalFunction("continue-condition", new ISLISPContinueCondition(language).makeLispFunction());
        initGlobalFunction("cos", ISLISPTrigFunctions::makeLispFunctionCos);
        initGlobalFunction("create-array", ISLISPCreateArrayNodeGen.create(language).makeLispFunction());
        initGlobalFunction("create-string", ISLISPCreateStringNodeGen.create(language).makeLispFunction());
        initGlobalFunction("create-string-input-stream",
            new ISLISPCreateStringInputStream(language).makeLispFunction());
        initGlobalFunction("create-string-output-stream",
            new ISLISPCreateStringOutputStream(language).makeLispFunction());
        initGlobalFunction("create-vector", ISLISPCreateVector::makeLispFunction);
        initGlobalFunction("div", ISLISPDivisionFunctions::makeLispFunctionDiv);
        initGlobalFunction("elt", ISLISPElt::makeLispFunction);
        initGlobalFunction("error-output", ISLISPErrorOutputStream::makeLispFunction);
        initGlobalFunction("eq", ISLISPEq::makeLispFunction);
        initGlobalFunction("equal", ISLISPEqual::makeLispFunction);
        initGlobalFunction("eval", ISLISPEval::makeLispFunction);
        initGlobalFunction("file-position", ISLISPFilePosition::makeLispFunction);
        initGlobalFunction("finish-output", ISLISPFinishOutput::makeLispFunction);
        initGlobalFunction("float", ISLISPFloat::makeLispFunction);
        initGlobalFunction("floor", ISLISPRoundingFunctions::makeLispFunctionFloor);
        initGlobalFunction("format", ISLISPFormat::makeLispFunction);
        initGlobalFunction("format-char", ISLISPFormatChar::makeLispFunction);
        initGlobalFunction("format-integer", ISLISPFormatInteger::makeLispFunction);
        initGlobalFunction("format-float", ISLISPFormatFloat::makeLispFunction);
        initGlobalFunction("format-object", ISLISPFormatObject::makeLispFunction);
        initGlobalFunction("format-fresh-line", ISLISPFormatFreshLine::makeLispFunction);
        initGlobalFunction("gcd", ISLISPGcd::makeLispFunction);
        initGlobalFunction("gensym", ISLISPGensym::makeLispFunction);
        initGlobalFunction("get-internal-real-time", ISLISPGetInternalRealTime::makeLispFunction);
        initGlobalFunction("get-universal-time", ISLISPGetUniversalTime::makeLispFunction);
        initGlobalFunction("get-output-stream-string", ISLISPGetOutputStreamString::makeLispFunction);
        initGlobalFunction("input-stream-p", ISLISPInputStreamp::makeLispFunction);
        initGlobalFunction("instancep", ISLISPInstancep::makeLispFunction);
        initGlobalFunction("isqrt", ISLISPIsqrt::makeLispFunction);
        initGlobalFunction("length", ISLISPLength::makeLispFunction);
        initGlobalFunction("list", ISLISPList::makeLispFunction);
        initGlobalFunction("mapcar", ISLISPMapcar::makeLispFunction);
        initGlobalFunction("mapc", ISLISPMapc::makeLispFunction);
        initGlobalFunction("mapcan", ISLISPMapcan::makeLispFunction);
        initGlobalFunction("mapcon", ISLISPMapcon::makeLispFunction);
        initGlobalFunction("maplist", ISLISPMaplist::makeLispFunction);
        initGlobalFunction("mapl", ISLISPMapl::makeLispFunction);
        initGlobalFunction("mod", ISLISPDivisionFunctions::makeLispFunctionMod);
        initGlobalFunction("open-input-file", ISLISPOpenInputFile::makeLispFunction);
        initGlobalFunction("open-io-file", ISLISPOpenIOFile::makeLispFunction);
        initGlobalFunction("open-output-file", ISLISPOpenOutputFile::makeLispFunction);
        initGlobalFunction("output-stream-p", ISLISPOutputStreamp::makeLispFunction);
        initGlobalFunction("preview-char", ISLISPPreviewChar::makeLispFunction);
        initGlobalFunction("probe-file", ISLISPProbeFile::makeLispFunction);
        initGlobalFunction("property", ISLISPProperty::makeLispFunction);
        initGlobalFunction("quotient", ISLISPQuotient::makeLispFunction);
        initGlobalFunction("read", ISLISPRead::makeLispFunction);
        initGlobalFunction("read-byte", ISLISPReadByte::makeLispFunction);
        initGlobalFunction("read-char", ISLISPReadChar::makeLispFunction);
        initGlobalFunction("read-line", ISLISPReadLine::makeLispFunction);
        initGlobalFunction("remove-property", ISLISPRemoveProperty::makeLispFunction);
        initGlobalFunction("round", ISLISPRoundingFunctions::makeLispFunctionRound);
        initGlobalFunction("set-aref", ISLISPSetAref::makeLispFunction);
        initGlobalFunction("set-car", ISLISPSetCar::makeLispFunction);
        initGlobalFunction("set-cdr", ISLISPSetCdr::makeLispFunction);
        initGlobalFunction("set-elt", ISLISPSetElt::makeLispFunction);
        initGlobalFunction("set-file-position", ISLISPSetFilePosition::makeLispFunction);
        initGlobalFunction("set-property", ISLISPSetProperty::makeLispFunction);
        initGlobalFunction("sin", ISLISPTrigFunctions::makeLispFunctionSin);
        initGlobalFunction("signal-condition", ISLISPSignalCondition::makeLispFunction);
        initGlobalFunction("sqrt", ISLISPSqrt::makeLispFunction);
        initGlobalFunction("standard-output", ISLISPStandardOutputStream::makeLispFunction);
        initGlobalFunction("standard-input", ISLISPStandardInputStream::makeLispFunction);
        initGlobalFunction("tan", ISLISPTrigFunctions::makeLispFunctionTan);
        initGlobalFunction("truncate", ISLISPRoundingFunctions::makeLispFunctionTruncate);
        initGlobalFunction("error-output", ISLISPErrorOutputStream::makeLispFunction);
        initGlobalFunction("subclassp", ISLISPSubclassp::makeLispFunction);
        initGlobalFunction("vector", ISLISPVector::makeLispFunction);
        initGlobalFunction("write-byte", ISLISPWriteByte::makeLispFunction);
        initCreateMethod();
        initInitializeObjectMethod();

        //extension
        initGlobalFunction("current-stacktrace", ISLISPCurrentStacktrace::makeLispFunction);
        initGlobalFunction("exit", ISLISPExit::makeLispFunction);
        initGlobalFunction("closed-p", ISLISPClosedp::makeLispFunction);
        initGlobalFunction("delete-file", ISLISPDeleteFile::makeLispFunction);
        initGlobalFunction("documentation", new ISLISPDocumentation(language).makeLispFunction());
        initGlobalFunction("set-documentation", new ISLISPSetDocumentation(language).makeLispFunction());

        // truffle lib
        initTruffleLibFunction("truffle-object-fields", ISLISPTruffleObjectFields::makeLispFunction);
        initTruffleLibFunction("truffle-object-field", ISLISPTruffleObjectField::makeLispFunction);
        initTruffleLibFunction("set-truffle-object-field", ISLISPSetTruffleObjectField::makeLispFunction);
        initTruffleLibFunction("load-native-library", ISLISPLoadNativeLibrary::makeLispFunction);
        initTruffleLibFunction("native-library-symbol", ISLISPNativeLibrarySymbol::makeLispFunction);
        getModule("builtin.truffle").exportAll();

        initIntrospectionLibFunction("lookup-module", new ISLISPLookupModule(language).makeLispFunction());
        //initIntrospectionLibFunction("list-module-declarations", ISLISPListModuleDeclarations::makeLispFunction);
        initIntrospectionLibFunction("list-module-documentations",
            new ISLISPListModuleDocumentations(language).makeLispFunction());
        getModule("builtin.introspection").exportAll();
    }

    private void initInitializeObjectMethod() {
        var object = getRootModule().lookupClass(namedSymbol("<object>"));
        var initializeObjectDescriptor = new GenericFunctionDescriptor(1, true);
        initializeObjectDescriptor.addPrimaryMethod(
            new LispClass[] {object},
            ISLISPInitializeObject.makeLispFunction(language).callTarget(),
            false,
            null);
        var initializeObjectExecutionNode = ISLISPDefGenericExecutionNodeGen.create(
            namedSymbol("ROOT"),
            namedSymbol("initialize-object"),
            false,
            getLanguage(),
            null);
        getRootModule().registerGenericFunction(
                namedSymbol("initialize-object"),
                false,
                new LispFunction(initializeObjectExecutionNode.getCallTarget()),
                initializeObjectDescriptor);
    }

    private void initCreateMethod() {
        var stdClass = getRootModule().lookupClass(namedSymbol("<standard-class>"));
        var createDescriptor = new GenericFunctionDescriptor(1, true);
        createDescriptor.addPrimaryMethod(
                new LispClass[] {stdClass},
                ISLISPCreateStandardClassObject.makeLispFunction(language).callTarget(),
                false,
                null);
        var createExecutionNode = ISLISPDefGenericExecutionNodeGen.create(
            namedSymbol("ROOT"),
            namedSymbol("create"),
            false,
            getLanguage(),
            null);
        getRootModule().registerGenericFunction(
                namedSymbol("create"),
                false,
                new LispFunction(createExecutionNode.getCallTarget()),
                createDescriptor);
    }

    void initSetfExpanders() {
        // standard
        initBasicSetfExpander("ROOT", "car", "set-car");
        initBasicSetfExpander("ROOT", "cdr", "set-cdr");
        initBasicSetfExpander("ROOT", "property", "set-property");
        initBasicSetfExpander("ROOT", "aref", "set-aref");
        initBasicSetfExpander("ROOT", "garef", "set-garef");
        initBasicSetfExpander("ROOT", "dynamic", "set-dynamic");
        initBasicSetfExpander("ROOT", "elt", "set-elt");

        //extensions
        initBasicSetfExpander("ROOT", "documentation", "set-documentation");

        initBasicSetfExpander("builtin.truffle", "truffle-object-field", "set-truffle-object-field");
    }

    void initBasicSetfExpander(String module, String setfForm, String expandedForm) {
        SetfTransformer transformer = (forms, value) -> {
            var lst = new ArrayList<>();
            lst.add(new SyntaxObject(namedSymbol(expandedForm), null));
            lst.add(value);
            lst.addAll(forms.subList(1, forms.size()));
            return new SyntaxObject(Utils.listToValue(lst), null);
        };
        getRootModule().registerSetfTransformer(namedSymbol(setfForm), transformer);
    }

    void initBuiltin(String name, String... parents) {
        var root = getRootModule();
        var symbol = namedSymbol(name);
        var parentClasses = Arrays.stream(parents)
                .map(pname -> root.lookupClass(namedSymbol(pname)))
                .toList();
        root.registerClass(symbol, new BuiltinClass(parentClasses, symbol, false));
    }

    /**
     * Initialize builtin class graph.
     */
    void initBuiltinClasses() {
        initBuiltin("<object>");
        initBuiltin("<standard-class>", "<object>");
        initBuiltin("<function>", "<object>");
        initBuiltin("<generic-function>", "<function>");
        initBuiltin("<standard-generic-function>", "<generic-function>");
        initBuiltin("<number>", "<object>");
        initBuiltin("<symbol>", "<object>");
        initBuiltin("<list>", "<object>");
        initBuiltin("<null>", "<symbol>", "<list>");
        initBuiltin("<cons>", "<list>");
        initBuiltin("<integer>", "<number>");
        initBuiltin("<float>", "<number>");
        initBuiltin("<built-in-class>", "<object>");
        initBuiltin("<basic-array>", "<object>");
        initBuiltin("<basic-vector>", "<basic-array>");
        initBuiltin("<string>", "<basic-vector>");
        initBuiltin("<general-vector>", "<basic-vector>");
        initBuiltin("<basic-array*>", "<basic-array>");
        initBuiltin("<general-array*>", "<basic-array*>");
        initBuiltin("<stream>", "<object>");
        initBuiltin("<character>", "<object>");
        initBuiltin("<standard-object>", "<object>");
        initBuiltin("<standard-class>", "<object>");

        //truffle interop
        initBuiltin("<truffle-object>", "<object>");
        initBuiltin("<truffle-native-library>", "<object>");
        initBuiltin("<truffle-vector>", "<basic-vector>");

        // introspection
        initBuiltin("<module>", "<object>");
    }

    /**
     * Initialize builtin constants.
     */
    void initBuiltinVars() {
        var root = getRootModule();
        root.registerGlobalVar(getNil(), getNil(), true, null);
        root.registerGlobalVar(getT(), getT(), true, null);
        root.registerGlobalVar(namedSymbol("*most-positive-float*"), Double.MAX_VALUE, true, null);
        root.registerGlobalVar(namedSymbol("*most-negative-float*"), -Double.MAX_VALUE, true, null);
    }

    /**
     * Find an associated property's value reference with a symbol. Creates if missing.
     *
     * @param symbol symbol
     * @param property property
     * @return property's value reference
     */
    @CompilerDirectives.TruffleBoundary
    public ValueReference lookupSymbolProperty(SymbolReference symbol, SymbolReference property) {
        symbolProperties.putIfAbsent(symbol, new HashMap<>());
        var properties = symbolProperties.get(symbol);
        properties.putIfAbsent(property, new ValueReference(null, false, null));
        return properties.get(property);
    }

    /**
     * @return currently active output stream reference.
     */
    public ValueReference currentOutputStreamReference() {
        return currentOutputStream;
    }

    /**
     * @return currently active input stream reference.
     */
    public ValueReference currentInputStreamReference() {
        return currentInputStream;
    }

    /**
     * @return currently active input stream reference.
     */
    public ValueReference currentErrorStreamReference() {
        return currentErrorStream;
    }

    /**
     * Get associated language reference.
     *
     * @return islisp language object
     */
    public ISLISPTruffleLanguage getLanguage() {
        return language;
    }

    /**
     * Get execution environment.
     *
     * @return execution environment
     */
    public Env getEnv() {
        return env;
    }

    /**
     * Get a named symbol name. Creates if doesn't exist.
     * @param name symbol name
     * @return symbol
     */
    @CompilerDirectives.TruffleBoundary
    public Symbol namedSymbol(String name) {
        var v = symbols.computeIfAbsent(name, k -> new SymbolReference());
        return new Symbol(name, v);
    }

    /**
     * Returns an interned version of the symbol.
     * @param s symbol
     * @return interned symbol reference
     */
    @CompilerDirectives.TruffleBoundary
    public Symbol namedSymbol(Symbol s) {
        var v = symbols.computeIfAbsent(s.name(), k -> new SymbolReference());
        if (v.equals(s.identityReference())) {
            return s;
        }
        return new Symbol(s.name(), v);
    }

    /**
     * Get `nil` symbol.
     *
     * @return nil symbol
     */
    public Symbol getNil() {
        if (nil == null) {
            CompilerDirectives.transferToInterpreterAndInvalidate();
            nil = namedSymbol("nil");
        }
        return nil;
    }

    /**
     * Get `t` symbol.
     *
     * @return t symbol
     */
    public Symbol getT() {
        if (t == null) {
            CompilerDirectives.transferToInterpreterAndInvalidate();
            t = namedSymbol("t");
        }
        return t;
    }

    private int gensymIndex = 1;

    /**
     * Get next index to be used in gensym's autogenerated name.
     *
     * @return next gensym index.
     */
    public int gensymIndex() {
        return gensymIndex++;
    }


    /**
     * Gives "top level scope" view over the context,
     * keying modules by their name.
     */
    @ExportLibrary(InteropLibrary.class)
    public class TopScopeView implements TruffleObject {

        @ExportMessage
        boolean isScope() {
            return true;
        }

        @ExportMessage
        boolean hasScopeParent() {
            return false;
        }

        @ExportMessage
        Object getScopeParent() throws UnsupportedMessageException {
            throw UnsupportedMessageException.create();
        }

        @ExportMessage
        @TruffleBoundary
        boolean hasMembers() {
            return modules.size() > 0;
        }

        @ExportMessage
        @TruffleBoundary
        Object getMembers(boolean ignored) {
            return new LispVector(
                    modules.keySet()
                        .stream()
                        .map(s -> s.name())
                        .toArray());
        }

        @ExportMessage
        @TruffleBoundary
        boolean isMemberReadable(String name) {
            return modules.containsKey(namedSymbol(name));
        }

        @ExportMessage
        @TruffleBoundary
        Object readMember(String name) throws UnknownIdentifierException {
            var s = namedSymbol(name);
            if (!modules.containsKey(s)) {
                throw UnknownIdentifierException.create(name);
            }
            return modules.get(s);
        }

        @ExportMessage
        Object toDisplayString(boolean ignored) {
            return "TopLevel Scope";
        }

        @ExportMessage
        boolean hasLanguage() {
            return true;
        }

        @ExportMessage
        Class<ISLISPTruffleLanguage> getLanguage() {
            return ISLISPTruffleLanguage.class;
        }

    }

}
