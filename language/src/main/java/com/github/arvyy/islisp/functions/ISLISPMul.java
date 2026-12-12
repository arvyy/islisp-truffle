package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.nodes.ISLISPTypes;
import com.github.arvyy.islisp.nodes.ISLISPTypesGen;
import com.github.arvyy.islisp.runtime.LispBigInteger;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.dsl.Fallback;
import com.oracle.truffle.api.dsl.ReportPolymorphism;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.dsl.TypeSystemReference;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.nodes.ExplodeLoop;

/**
 * Implements numeric multiplication function `*`.
 */
@TypeSystemReference(ISLISPTypes.class)
@ReportPolymorphism
public abstract class ISLISPMul extends ISLISPBuiltinFunctionRootNode {

    ISLISPMul(TruffleLanguage<?> language) {
        super("*", vararg(0), language);
    }

    abstract Object executeGeneric(Object a, Object b);

    @Override
    @ExplodeLoop
    public final Object executeImpl(VirtualFrame frame) {
        Object product = 1;
        for (int i = 1; i < frame.getArguments().length; i++) {
            product = executeGeneric(product, frame.getArguments()[i]);
        }
        return product;
    }

    @Specialization
    Object doInts(int a, int b) {
        try {
            return Math.multiplyExact(a, b);
        } catch(ArithmeticException ignored) {
            return doBigInts(ISLISPTypesGen.asImplicitLispBigInteger(a), ISLISPTypesGen.asImplicitLispBigInteger(b));
        }
    }

    @Specialization
    @CompilerDirectives.TruffleBoundary
    LispBigInteger doBigInts(LispBigInteger a, LispBigInteger b) {
        return a.multiply(b);
    }

    @Specialization
    double doDoubles(double a, double b) {
        return a * b;
    }

    @Fallback
    Object notNumbers(Object a, Object b) {
        var ctx = ISLISPContext.get(this);
        var numberClass = ctx.getRootModule().lookupClass(ctx.namedSymbol("<number>"));
        return errorSignalerNode.signalWrongType(b, numberClass);
    }

    /**
     * Construct LispFunction using this root node.
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(ISLISPMulNodeGen.create(lang).getCallTarget());
    }

}
