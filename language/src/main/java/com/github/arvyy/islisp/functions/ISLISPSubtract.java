package com.github.arvyy.islisp.functions;

import java.math.BigInteger;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.functions.ISLISPSubtractNodeGen.Subtract2NumbersNodeGen;
import com.github.arvyy.islisp.nodes.ISLISPErrorSignalerNode;
import com.github.arvyy.islisp.nodes.ISLISPTypes;
import com.github.arvyy.islisp.nodes.ISLISPTypesGen;
import com.github.arvyy.islisp.runtime.LispBigInteger;
import com.oracle.truffle.api.CompilerDirectives.TruffleBoundary;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.dsl.Fallback;
import com.oracle.truffle.api.dsl.ReportPolymorphism;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.dsl.TypeSystemReference;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.nodes.Node;

/**
 * Implements numeric subtraction function `-`.
 */
@TypeSystemReference(ISLISPTypes.class)
@ReportPolymorphism
public abstract class ISLISPSubtract extends ISLISPBuiltinFunctionRootNode {

    @Child
    Subtract2Numbers subtract2Numbers;

    ISLISPSubtract(TruffleLanguage<?> language) {
        super("-", vararg(1), language);
        subtract2Numbers = Subtract2NumbersNodeGen.create();
    }

    @Override
    public boolean isCloningAllowed() {
        return true;
    }

    @Specialization(
        guards = "frame.getArguments().length == 2"
    )
    Object doOneArg(VirtualFrame frame) {
        var arg = frame.getArguments()[1];
        if (arg instanceof Double || arg instanceof Float) {
            return -ISLISPTypesGen.asImplicitDouble(arg);
        }
        return subtract2Numbers.execute(0, arg);
    }

    @Specialization(
        guards = "frame.getArguments().length == 3"
    )
    Object doTwoArgs(VirtualFrame frame) {
        return subtract2Numbers.execute(
                frame.getArguments()[1],
                frame.getArguments()[2]);
    }

    @Specialization
    Object doNArgs(VirtualFrame frame) {
        var v = subtract2Numbers.execute(
                frame.getArguments()[1],
                frame.getArguments()[2]);
        for (int i = 3; i < frame.getArguments().length; i++) {
            v = subtract2Numbers.execute(v, frame.getArguments()[i]);
        }
        return v;
    }


    @TypeSystemReference(ISLISPTypes.class)
    abstract static class Subtract2Numbers extends Node {

        static final BigInteger MAX_INT = BigInteger.valueOf(Integer.MAX_VALUE);
        static final BigInteger MIN_INT = BigInteger.valueOf(Integer.MIN_VALUE);

        @Child
        ISLISPErrorSignalerNode errorSignalerNode;

        Subtract2Numbers() {
            errorSignalerNode = new ISLISPErrorSignalerNode(this);
        }

        abstract Object execute(Object a, Object b);

        @Specialization(rewriteOn = ArithmeticException.class)
        int doInts(int a, int b) {
            return Math.subtractExact(a, b);
        }

        @Specialization
        @TruffleBoundary
        Object doBigInts(LispBigInteger a, LispBigInteger b) {
            var result = new LispBigInteger(a.data().subtract(b.data()));
            if (a.data().signum() == b.data().signum()) {
                if (result.data().compareTo(MIN_INT) > -1 && result.data().compareTo(MAX_INT) < 1) {
                    return result.data().intValueExact();
                }
            }
            return result;
        }

        @Specialization
        double doDoubles(double a, double b) {
            return a - b;
        }

        @Fallback
        Object fallback(Object a, Object b) {
            var ctx = ISLISPContext.get(this);
            var numberClass = ctx.getRootModule().lookupClass(ctx.namedSymbol("<number>"));
            if (ISLISPTypesGen.isImplicitDouble(a) || ISLISPTypesGen.isImplicitLispBigInteger(a)) {
                return errorSignalerNode.signalWrongType(b, numberClass);
            } else {
                return errorSignalerNode.signalWrongType(a, numberClass);
            }
        }

    }

}
