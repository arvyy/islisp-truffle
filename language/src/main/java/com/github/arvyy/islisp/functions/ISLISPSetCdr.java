package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.github.arvyy.islisp.runtime.Pair;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.dsl.Fallback;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements `set-cdr` function, assigns value to the second slot of a pair.
 */
public abstract class ISLISPSetCdr extends ISLISPBuiltinFunctionRootNode {

    ISLISPSetCdr(TruffleLanguage<?> language) {
        super("set-cdr", arg(2), language);
    }

    abstract Object executeGeneric(Object arg1, Object arg2);

    @Override
    public final Object executeImpl(VirtualFrame frame) {
        return executeGeneric(frame.getArguments()[1], frame.getArguments()[2]);
    }

    @Specialization
    Object doPair(Object v, Pair p) {
        p.setCdr(v);
        return v;
    }

    @Fallback
    Object fallback(Object arg1, Object arg2) {
        ISLISPContext r = ISLISPContext.get(this);
        return errorSignalerNode.signalWrongType(arg2, r.getRootModule().lookupClass(r.namedSymbol("<pair>")));
    }

    /**
     * Construct LispFunction using this root node.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(ISLISPSetCdrNodeGen.create(lang).getCallTarget());
    }

}
