package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.Utils;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.github.arvyy.islisp.runtime.LispStream;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * implements `output-stream-p` function.
 */
public class ISLISPOutputStreamp extends ISLISPBuiltinFunctionRootNode {

    ISLISPOutputStreamp(TruffleLanguage<?> language) {
        super("output-stream-p", arg(1), language);
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        var obj = frame.getArguments()[1];
        var isOutput = (obj instanceof LispStream s && s.hasOutput());
        return Utils.booleanToSymbol(isOutput);
    }

    /**
     * Construct LispFunction using this root node.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(new ISLISPOutputStreamp(lang).getCallTarget());
    }
}
