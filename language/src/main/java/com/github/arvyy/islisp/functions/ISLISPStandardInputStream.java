package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements `standard-input` function.
 */
public class ISLISPStandardInputStream extends ISLISPBuiltinFunctionRootNode {

    ISLISPStandardInputStream(TruffleLanguage<?> language) {
        super("standard-input", arg(0), language);
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        return ISLISPContext.get(this).currentInputStreamReference().getValue();
    }

    /**
     * Construct LispFunction using this root node.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(new ISLISPStandardInputStream(lang).getCallTarget());
    }

}
