package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.nodes.ISLISPTypes;
import com.github.arvyy.islisp.nodes.ISLISPTypesGen;
import com.github.arvyy.islisp.runtime.Closure;
import com.github.arvyy.islisp.runtime.LispBigInteger;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.dsl.Fallback;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.dsl.TypeSystemReference;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements `gcd` function.
 */
@TypeSystemReference(ISLISPTypes.class)
public abstract class ISLISPGcd extends ISLISPBuiltinFunctionRootNode {

    protected ISLISPGcd(TruffleLanguage<?> language) {
        super("gcd", arg(2), language);
    }

    @Override
    public final Object executeImpl(VirtualFrame frame) {
        return executeGeneric(frame.getArguments()[1], frame.getArguments()[2]);
    }

    abstract Object executeGeneric(Object a, Object b);

    @Specialization
    int doInts(int a, int b) {
        if (b == 0) {
            return Math.abs(a);
        }
        return doInts(b, a % b);
    }

    @Specialization
    @CompilerDirectives.TruffleBoundary
    LispBigInteger doBigInts(LispBigInteger a, LispBigInteger b) {
        var value = a.data().gcd(b.data());
        return new LispBigInteger(value);
    }

    @Fallback
    Object fallback(Object a, Object b) {
        var ctx = ISLISPContext.get(this);
        var integerClass = ctx.getRootModule().lookupClass(ctx.namedSymbol("<integer>"));
        if (!ISLISPTypesGen.isImplicitLispBigInteger(a)) {
            return errorSignalerNode.signalWrongType(a, integerClass);
        }
        return errorSignalerNode.signalWrongType(b, integerClass);
    }

    /**
     * Construct LispFunction using this root node.
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        var callTarget = ISLISPGcdNodeGen.create(lang).getCallTarget();
        return new LispFunction(
            new Closure(null, null, null),
            callTarget,
            false,
            true);
    }

}
