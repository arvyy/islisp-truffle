package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.github.arvyy.islisp.runtime.Pair;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements `list` function.
 */
public class ISLISPList extends ISLISPBuiltinFunctionRootNode {

    ISLISPList(TruffleLanguage<?> language) {
        super("list", vararg(0), language);
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        Object tail = ISLISPContext.get(this).getNil();
        for (int i = frame.getArguments().length - 1; i > 0; i--) {
            tail = new Pair(frame.getArguments()[i], tail);
        }
        return tail;
    }

    /**
     * Construct LispFunction using this root node.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(new ISLISPList(lang).getCallTarget());
    }
}
