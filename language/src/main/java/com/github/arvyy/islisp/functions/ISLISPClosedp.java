package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.Utils;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.github.arvyy.islisp.runtime.LispStream;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements `closed-p` function.
 */
public class ISLISPClosedp extends ISLISPBuiltinFunctionRootNode {

    ISLISPClosedp(TruffleLanguage<?> language) {
        super("closed-p", arg(1), language);
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        var obj = frame.getArguments()[1];
        var isInput = (obj instanceof LispStream s && s.isClosed());
        return Utils.booleanToSymbol(isInput);
    }

    /**
     * Construct LispFunction using this root node.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(new ISLISPClosedp(lang).getCallTarget());
    }
}
