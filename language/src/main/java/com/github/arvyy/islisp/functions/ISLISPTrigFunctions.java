package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.nodes.ISLISPTypes;
import com.github.arvyy.islisp.runtime.LispBigInteger;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.dsl.Fallback;
import com.oracle.truffle.api.dsl.ReportPolymorphism;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.dsl.TypeSystemReference;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements various single-argument trig functions.
 */
@TypeSystemReference(ISLISPTypes.class)
@ReportPolymorphism
public abstract class ISLISPTrigFunctions extends ISLISPBuiltinFunctionRootNode {

    private final DoubleFunction impl;

    ISLISPTrigFunctions(TruffleLanguage<?> language, String name, DoubleFunction impl) {
        super(name, arg(1), language);
        this.impl = impl;
    }

    @Override
    public final Object executeImpl(VirtualFrame frame) {
        var args = frame.getArguments();
        return executeGeneric(args[1]);
    }

    abstract Object executeGeneric(Object arg);

    @Specialization
    Object doDouble(double d) {
        return impl.compute(d);
    }

    @Specialization
    @CompilerDirectives.TruffleBoundary
    Object doBigInt(LispBigInteger b) {
        return impl.compute(b.data().doubleValue());
    }

    @Fallback
    Object fallback(Object o) {
        var ctx = ISLISPContext.get(this);
        return errorSignalerNode.signalWrongType(o, ctx.getRootModule().lookupClass(ctx.namedSymbol("<number>")));
    }

    interface DoubleFunction {
        double compute(double arg);
    }

    static final class SinFunction implements ISLISPTrigFunctions.DoubleFunction {
        @Override
        public double compute(double arg) {
            return Math.sin(arg);
        }
    }

    static final class CosFunction implements ISLISPTrigFunctions.DoubleFunction {
        @Override
        public double compute(double arg) {
            return Math.cos(arg);
        }
    }

    static final class TanFunction implements ISLISPTrigFunctions.DoubleFunction {
        @Override
        public double compute(double arg) {
            return Math.tan(arg);
        }
    }

    /**
     * Construct LispFunction for sin function.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunctionSin(TruffleLanguage<?> lang) {
        return new LispFunction(ISLISPTrigFunctionsNodeGen.create(lang, "sin", new SinFunction()).getCallTarget());
    }

    /**
     * Construct LispFunction for cos function.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunctionCos(TruffleLanguage<?> lang) {
        return new LispFunction(ISLISPTrigFunctionsNodeGen.create(lang, "cos", new CosFunction()).getCallTarget());
    }

    /**
     * Construct LispFunction for tag function.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunctionTan(TruffleLanguage<?> lang) {
        return new LispFunction(ISLISPTrigFunctionsNodeGen.create(lang, "tan", new TanFunction()).getCallTarget());
    }

}
