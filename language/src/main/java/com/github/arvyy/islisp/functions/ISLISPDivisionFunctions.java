package com.github.arvyy.islisp.functions;

import java.math.BigInteger;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.nodes.ISLISPTypes;
import com.github.arvyy.islisp.nodes.ISLISPTypesGen;
import com.github.arvyy.islisp.runtime.LispBigInteger;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.CompilerDirectives.TruffleBoundary;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.dsl.Fallback;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.dsl.TypeSystemReference;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements integer division functions `div` and `mod`.
 */
@TypeSystemReference(ISLISPTypes.class)
public abstract class ISLISPDivisionFunctions extends ISLISPBuiltinFunctionRootNode {

    static final BigInteger MAX_INT = BigInteger.valueOf(Integer.MAX_VALUE);
    static final BigInteger MIN_INT = BigInteger.valueOf(Integer.MIN_VALUE);

    enum Op {
        mod, div
    }

    private final Op op;

    ISLISPDivisionFunctions(Op op, TruffleLanguage<?> language) {
        super(op.toString(), arg(2), language);
        this.op = op;
    }

    abstract Object executeGeneric(Object arg1, Object arg2);

    @Override
    protected final Object executeImpl(VirtualFrame frame) {
        return executeGeneric(frame.getArguments()[1], frame.getArguments()[2]);
    }

    @Specialization
    int doInts(int a, int b) {
        if (op == Op.mod) {
            return a % b;
        } else {
            return a / b;
        }
    }

    @Specialization
    @TruffleBoundary
    Object doBigIntegers(LispBigInteger a, LispBigInteger b) {
        BigInteger result;
        if (op == Op.mod) {
            result = a.data().mod(b.data());
        } else {
            result = a.data().divide(b.data());
        }
        if (result.compareTo(MAX_INT) < 1 && result.compareTo(MIN_INT) > -1) {
            return result.intValueExact();
        } else {
            return new LispBigInteger(result);
        }
    }

    @Fallback
    Object doFallback(Object a, Object b) {
        var ctx = ISLISPContext.get(this);
        var expectedClass = ctx.getRootModule().lookupClass(ctx.namedSymbol("<integer>"));
        if (ISLISPTypesGen.isImplicitLispBigInteger(a)) {
            return errorSignalerNode.signalWrongType(a, expectedClass);
        } else {
            return errorSignalerNode.signalWrongType(b, expectedClass);
        }
    }

    /**
     * Construct LispFunction for div function.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunctionDiv(TruffleLanguage<?> lang) {
        return ISLISPDivisionFunctionsNodeGen.create(Op.div, lang).makeLispFunction();
    }

    /**
     * Construct LispFunction for mod function.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunctionMod(TruffleLanguage<?> lang) {
        return ISLISPDivisionFunctionsNodeGen.create(Op.mod, lang).makeLispFunction();
    }

}
