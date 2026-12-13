package com.github.arvyy.islisp.nodes;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.functions.ISLISPClassOf;
import com.github.arvyy.islisp.functions.ISLISPClassOfNodeGen;
import com.github.arvyy.islisp.runtime.GenericFunctionDescriptor;
import com.github.arvyy.islisp.runtime.GenericMethodApplicableMethods;
import com.github.arvyy.islisp.runtime.LispClass;
import com.github.arvyy.islisp.runtime.Symbol;
import com.oracle.truffle.api.Assumption;
import com.oracle.truffle.api.CompilerAsserts;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.dsl.Cached;
import com.oracle.truffle.api.dsl.Idempotent;
import com.oracle.truffle.api.dsl.ReportPolymorphism;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.nodes.DirectCallNode;
import com.oracle.truffle.api.nodes.ExplodeLoop;
import com.oracle.truffle.api.nodes.IndirectCallNode;
import com.oracle.truffle.api.nodes.RootNode;
import com.oracle.truffle.api.source.SourceSection;

/**
 * Helper node that acts as an entry point when invoking a generic function. Collects applicable
 * methods before initiating dispatch chain.
 */
@ReportPolymorphism
public abstract class ISLISPDefGenericExecutionNode extends RootNode {

    private final Symbol module;
    private final Symbol name;
    private final boolean setf;
    private final SourceSection sourceSection;

    @CompilerDirectives.CompilationFinal
    GenericFunctionDescriptor genericFunctionDescriptor;

    @CompilerDirectives.CompilationFinal
    ISLISPClassOf classOf;

    @Child
    ISLISPErrorSignalerNode errorSignalerNode;

    @Children 
    DirectCallNode classOfCalls[] = {};

    /**
     * Create defgeneric execution node.
     *
     * @param module module name whose source's this node is part of
     * @param name generic function name
     * @param setf whether function is of setf form
     * @param language language reference
     * @param sourceSection corresponding source section to this node
     */
    public ISLISPDefGenericExecutionNode(
        Symbol module,
        Symbol name,
        boolean setf,
        TruffleLanguage<?> language,
        SourceSection sourceSection
    ) {
        super(language);
        this.module = module;
        this.name = name;
        this.setf = setf;
        this.sourceSection = sourceSection;
        this.classOf = ISLISPClassOfNodeGen.create(language);
        errorSignalerNode = new ISLISPErrorSignalerNode(this);
    }

    @Override
    @ExplodeLoop
    public final Object execute(VirtualFrame frame) {
        if (genericFunctionDescriptor == null) {
            CompilerDirectives.transferToInterpreterAndInvalidate();
            genericFunctionDescriptor = ISLISPContext.get(this).getModule(module)
                .lookupGenericFunctionDispatchTree(name, setf);
            
            classOfCalls = new DirectCallNode[genericFunctionDescriptor.getRequiredArgCount()];
            for (var i = 0; i < classOfCalls.length; i++) {
                var n = DirectCallNode.create(classOf.getCallTarget());
                n.cloneCallTarget();
                classOfCalls[i] = n;
                insert(n);
            }
        }
        var argCount = frame.getArguments().length - 1;
        if (argCount < genericFunctionDescriptor.getRequiredArgCount()
            || (argCount > genericFunctionDescriptor.getRequiredArgCount() && !genericFunctionDescriptor.hasRest())
        ) {
            var min = genericFunctionDescriptor.getRequiredArgCount();
            var max = genericFunctionDescriptor.hasRest() ? -1 : min;
            return errorSignalerNode.signalWrongArgumentCount(argCount, min, max);
        }
        CompilerAsserts.partialEvaluationConstant(genericFunctionDescriptor.getRequiredArgCount());
        var argumentTypes = new LispClass[genericFunctionDescriptor.getRequiredArgCount()];
        for (int i = 1; i <= genericFunctionDescriptor.getRequiredArgCount(); i++) {
            var value = frame.getArguments()[i];
            argumentTypes[i - 1] = (LispClass) classOfCalls[i - 1].call(null, value);
        }
        return executeGeneric(argumentTypes, frame.getArguments());
    }

    abstract Object executeGeneric(LispClass[] classes, Object[] arguments);

    @Specialization(
            limit = "10",
            guards = {
                "classesEqual(lastClasses, classes)",
                "isSinglePrimaryNoNextMethod(applicableMethods)"
            },
            assumptions = "genericFunctionDidntChange")
    Object doCachedSinglePrimaryMethod(
        LispClass[] classes,
        Object[] arguments,
        @Cached(value = "classes", dimensions = 1) LispClass[] lastClasses,
        @Cached("getApplicableMethods(classes)") GenericMethodApplicableMethods applicableMethods,
        @Cached("genericFunctionDescriptor.getAssumption()") Assumption genericFunctionDidntChange,
        @Cached("createDirectCallNode(applicableMethods)") DirectCallNode callNode
    ) {
        return callNode.call(arguments);
    }

    @Idempotent
    boolean isSinglePrimaryNoNextMethod(GenericMethodApplicableMethods applicableMethods) {
        return applicableMethods.primaryMethods().size() == 1
            && !applicableMethods.primaryMethods().get(0).usesNextMethod()
            && applicableMethods.beforeMethods().size() == 0
            && applicableMethods.afterMethods().size() == 0
            && applicableMethods.aroundMethods().size() == 0;
    }

    DirectCallNode createDirectCallNode(GenericMethodApplicableMethods applicableMethods) {
        var target = applicableMethods.primaryMethods().get(0).callTarget();
        return DirectCallNode.create(target);
    }

    @Specialization(
            limit = "10",
            guards = "classesEqual(lastClasses, classes)",
            assumptions = "genericFunctionDidntChange")
    Object doCached(
        LispClass[] classes,
        Object[] arguments,
        @Cached(value = "classes", dimensions = 1) LispClass[] lastClasses,
        @Cached("getApplicableMethods(classes)") GenericMethodApplicableMethods applicableMethods,
        @Cached("genericFunctionDescriptor.getAssumption()") Assumption genericFunctionDidntChange,
        @Cached("createDispatchNode()") ISLISPGenericFunctionDispatchNode dispatchNode
    ) {
        if (applicableMethods.primaryMethods().size() == 0) {
            return errorSignalerNode.signalNoApplicableGenericMethods(name, classes);
        }
        // arguments come with prepended null (closure) for the fastest direct call node
        // needs to be dropped because dispatch node expects "real" args only
        return dispatchNode.executeDispatch(applicableMethods, dropFirst(arguments));
    }

    @Specialization
    Object doUncached(
        LispClass[] classes,
        Object[] arguments,
        @Cached("createDispatchNode()") ISLISPGenericFunctionDispatchNode dispatchNode,
        @Cached IndirectCallNode indirectCallNode
    ) {
        var applicableMethods = getApplicableMethods(classes);
        if (isSinglePrimaryNoNextMethod(applicableMethods)) {
            var target = applicableMethods.primaryMethods().get(0).callTarget();
            return indirectCallNode.call(target, arguments);
        }
        if (applicableMethods.primaryMethods().size() == 0) {
            return errorSignalerNode.signalNoApplicableGenericMethods(name, classes);
        }
        // arguments come with prepended null (closure) for the fastest direct call node
        // needs to be dropped because dispatch node expects "real" args only
        return dispatchNode.executeDispatch(applicableMethods, dropFirst(arguments));
    }

    ISLISPGenericFunctionDispatchNode createDispatchNode() {
        return ISLISPGenericFunctionDispatchNodeGen.create();
    }

    GenericMethodApplicableMethods getApplicableMethods(LispClass[] classes) {
        return genericFunctionDescriptor.getApplicableMethods(classes);
    }

    Object[] dropFirst(Object[] objs) {
        var newObjs = new Object[objs.length - 1];
        System.arraycopy(objs, 1, newObjs, 0, newObjs.length);
        return newObjs;
    }

    @ExplodeLoop
    boolean classesEqual(LispClass[] classes1, LispClass[] classes2) {
        CompilerAsserts.partialEvaluationConstant(classes1.length);
        for (int i = 0; i < classes1.length; i++) {
            if (classes1[i] != classes2[i]) {
                return false;
            }
        }
        return true;
    }

    @Override
    public SourceSection getSourceSection() {
        return sourceSection;
    }

    @Override
    public boolean isCloningAllowed() {
        return true;
    }
}
