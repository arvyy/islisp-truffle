package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.github.arvyy.islisp.runtime.Symbol;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements eq function, reference equality comparator.
 */
public class ISLISPEq extends ISLISPBuiltinFunctionRootNode {

    ISLISPEq(TruffleLanguage<?> language) {
        super("eq", arg(2), language);
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        if (isEq(frame.getArguments()[1], frame.getArguments()[2])) {
            return ISLISPContext.get(null).getT();
        } else {
            return ISLISPContext.get(null).getNil();
        }
    }

    boolean isEq(Object o1, Object o2) {
        // lisp symbol might not be pointerwise equal to a symbol with same name but different source location
        // therefore identityReference must be used
        if (o1 instanceof Symbol s1 && o2 instanceof Symbol s2) {
            return s1.identityReference().getId() == s2.identityReference().getId();
        }
        return o1 == o2; // TODO
    }

    /**
     * Construct LispFunction using this root node.
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(new ISLISPEq(lang).getCallTarget());
    }

}
