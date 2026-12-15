package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.functions.ISLISPCreateStandardClassObjectFactory.StandardClassObjectCreationNodeGen;
import com.github.arvyy.islisp.nodes.ISLISPFunctionDispatchNode;
import com.github.arvyy.islisp.nodes.ISLISPFunctionDispatchNodeGen;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.github.arvyy.islisp.runtime.StandardClass;
import com.github.arvyy.islisp.runtime.StandardClassObject;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.dsl.Cached;
import com.oracle.truffle.api.dsl.ReportPolymorphism;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.nodes.Node;

/**
 * Implements `create` method for &lt;standard-class&gt;.
 */
public class ISLISPCreateStandardClassObject extends ISLISPBuiltinFunctionRootNode {

    @Child
    ISLISPFunctionDispatchNode dispatchNode;

    @Child
    StandardClassObjectCreationNode objCreationNode;

    @CompilerDirectives.CompilationFinal
    private LispFunction initializeObjectFunction;

    ISLISPCreateStandardClassObject(TruffleLanguage<?> language) {
        super("create", vararg(1), language);
        dispatchNode = ISLISPFunctionDispatchNodeGen.create();
        objCreationNode = StandardClassObjectCreationNodeGen.create();
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        if (initializeObjectFunction == null) {
            CompilerDirectives.transferToInterpreterAndInvalidate();
            var ctx = ISLISPContext.get(this);
            initializeObjectFunction = ctx.getRootModule().lookupFunction(ctx.namedSymbol("initialize-object"));
        }
        var clazz = (StandardClass) frame.getArguments()[1];
        var obj = objCreationNode.execute(clazz);
        var args = new Object[frame.getArguments().length];
        args[0] = initializeObjectFunction.closure();
        args[1] = obj;
        System.arraycopy(frame.getArguments(), 2, args, 2, args.length - 2);
        return dispatchNode.executeDispatch(initializeObjectFunction, args, true);
    }

    /**
     * Construct LispFunction using this root node.
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(new ISLISPCreateStandardClassObject(lang).getCallTarget());
    }

    /**
     * Node that creates standard class object instances.
     */
    public abstract static class StandardClassObjectCreationNode extends Node {

        /**
         * Create object instance for given class.
         *
         * @param clazz standard class
         * @return created object
         */
        public abstract StandardClassObject execute(StandardClass clazz);

        @Specialization(
            guards = {
                "arg == clazz"
            },
            limit = "5"
        )
        StandardClassObject doCached(
            StandardClass arg,
            @Cached(value = "arg", neverDefault = true) StandardClass clazz
        ) {
            return new StandardClassObject(clazz, clazz.shape().getFactory().create());
        }

        @Specialization
        @ReportPolymorphism.Megamorphic
        StandardClassObject doFallback(StandardClass clazz) {
            return new StandardClassObject(clazz, clazz.shape().getFactory().create());
        }


    }

}
