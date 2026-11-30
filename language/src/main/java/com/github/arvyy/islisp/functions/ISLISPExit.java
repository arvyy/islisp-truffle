package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements `exit` function for early whole-program abort.
 */
public class ISLISPExit extends ISLISPBuiltinFunctionRootNode {

    ISLISPExit(TruffleLanguage<?> language) {
        super("exit", arg(1), language);
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        var ctx = ISLISPContext.get(this);
        ctx.getEnv().getContext().closeExited(this, (int) frame.getArguments()[1]);
        return ctx.getNil();
    }

    /**
     * Construct LispFunction using this root node.
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(new ISLISPExit(lang).getCallTarget());
    }
}
