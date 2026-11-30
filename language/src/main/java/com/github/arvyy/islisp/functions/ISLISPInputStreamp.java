package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.Utils;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.github.arvyy.islisp.runtime.LispStream;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * implements `input-stream-p` function.
 */
public class ISLISPInputStreamp extends ISLISPBuiltinFunctionRootNode {

    ISLISPInputStreamp(TruffleLanguage<?> language) {
        super("input-stream-p", arg(1), language);
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        var obj = frame.getArguments()[1];
        var isInput = (obj instanceof LispStream s && s.hasInput());
        return Utils.booleanToSymbol(isInput);
    }

    /**
     * Construct LispFunction using this root node.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(new ISLISPInputStreamp(lang).getCallTarget());
    }
}
