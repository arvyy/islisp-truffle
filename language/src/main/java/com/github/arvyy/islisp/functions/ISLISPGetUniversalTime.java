package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.nodes.ISLISPTypes;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements a `get-universal-time` function, unix timestamp in seconds.
 */
public class ISLISPGetUniversalTime extends ISLISPBuiltinFunctionRootNode {

    ISLISPGetUniversalTime(TruffleLanguage<?> language) {
        super("get-universal-time", arg(0), language);
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        var time = System.currentTimeMillis() / 1000;
        return ISLISPTypes.longToBigInt(time);
    }

    /**
     * Construct LispFunction using this root node.
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(new ISLISPGetUniversalTime(lang).getCallTarget());
    }

}
