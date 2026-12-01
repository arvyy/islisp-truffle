package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.nodes.ISLISPFunctionDispatchNode;
import com.github.arvyy.islisp.nodes.ISLISPFunctionDispatchNodeGen;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.github.arvyy.islisp.runtime.StandardClass;
import com.github.arvyy.islisp.runtime.StandardClassObject;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements `create` method for &lt;standard-class&gt;.
 */
public class ISLISPCreateStandardClassObject extends ISLISPBuiltinFunctionRootNode {

    @Child
    ISLISPFunctionDispatchNode dispatchNode;

    @CompilerDirectives.CompilationFinal
    private LispFunction initializeObjectFunction;

    ISLISPCreateStandardClassObject(TruffleLanguage<?> language) {
        super("create", vararg(1), language);
        dispatchNode = ISLISPFunctionDispatchNodeGen.create();
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        if (initializeObjectFunction == null) {
            CompilerDirectives.transferToInterpreterAndInvalidate();
            var ctx = ISLISPContext.get(this);
            initializeObjectFunction = ctx.getRootModule().lookupFunction(ctx.namedSymbol("initialize-object"));
        }
        var clazz = (StandardClass) frame.getArguments()[1];
        var obj = new StandardClassObject(clazz, clazz.shape().getFactory().create());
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

}
