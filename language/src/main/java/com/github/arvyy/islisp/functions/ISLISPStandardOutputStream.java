package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements `standard-output` function.
 */
public class ISLISPStandardOutputStream extends ISLISPBuiltinFunctionRootNode {

    ISLISPStandardOutputStream(TruffleLanguage<?> language) {
        super("standard-output", arg(0), language);
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        return ISLISPContext.get(this).currentOutputStreamReference().getValue();
    }

    /**
     * Construct LispFunction using this root node.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(new ISLISPStandardOutputStream(lang).getCallTarget());
    }

}
