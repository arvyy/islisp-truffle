package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements `error-output` function.
 */
public class ISLISPErrorOutputStream extends ISLISPBuiltinFunctionRootNode {

    ISLISPErrorOutputStream(TruffleLanguage<?> language) {
        super("error-output", arg(0), language);
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        return ISLISPContext.get(this).currentErrorStreamReference().getValue();
    }

    /**
     * Construct LispFunction using this root node.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(new ISLISPErrorOutputStream(lang).getCallTarget());
    }

}
