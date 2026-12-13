package com.github.arvyy.islisp.functions;

import java.math.BigInteger;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.functions.ISLISPAddNodeGen.Add2NumbersNodeGen;
import com.github.arvyy.islisp.nodes.ISLISPErrorSignalerNode;
import com.github.arvyy.islisp.nodes.ISLISPTypes;
import com.github.arvyy.islisp.nodes.ISLISPTypesGen;
import com.github.arvyy.islisp.runtime.LispBigInteger;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.TruffleSafepoint;
import com.oracle.truffle.api.CompilerDirectives.TruffleBoundary;
import com.oracle.truffle.api.dsl.Fallback;
import com.oracle.truffle.api.dsl.ReportPolymorphism;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.dsl.TypeSystemReference;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.nodes.Node;
import com.oracle.truffle.api.nodes.UnexpectedResultException;
import com.oracle.truffle.api.source.Source;
import com.oracle.truffle.api.source.SourceSection;

/**
 * Implements numeric adition function `+`.
 */
@TypeSystemReference(ISLISPTypes.class)
public abstract class ISLISPAdd extends ISLISPBuiltinFunctionRootNode {

    @Child
    Add2Numbers add2Numbers;

    ISLISPAdd(TruffleLanguage<?> language) {
        super("+", vararg(0), language);
        add2Numbers = Add2NumbersNodeGen.create();
    }

    @Override
    public boolean isCloningAllowed() {
        return true;
    }

    @Specialization(
        guards = "frame.getArguments().length == 1"
    )
    int doZeroArgs(VirtualFrame frame) {
        return 0;
    }

    @Specialization(
        guards = "frame.getArguments().length == 2"
    )
    Object doOneArg(VirtualFrame frame) {
        return add2Numbers.execute(0, frame.getArguments()[1]);
    }

    @Specialization(
        guards = "frame.getArguments().length == 3"
    )
    Object doTwoArgs(VirtualFrame frame) {
        return add2Numbers.execute(
                frame.getArguments()[1],
                frame.getArguments()[2]);
    }

    @Specialization
    Object doNArgs(VirtualFrame frame) {
        var v = add2Numbers.execute(
                frame.getArguments()[1],
                frame.getArguments()[2]);
        for (int i = 3; i < frame.getArguments().length; i++) {
            v = add2Numbers.execute(v, frame.getArguments()[3]);
        }
        return v;
    }


    @TypeSystemReference(ISLISPTypes.class)
    abstract static class Add2Numbers extends Node {

        final static BigInteger MAX_INT = BigInteger.valueOf(Integer.MAX_VALUE);
        final static BigInteger MIN_INT = BigInteger.valueOf(Integer.MIN_VALUE);

        @Child
        ISLISPErrorSignalerNode errorSignalerNode;

        Add2Numbers() {
            errorSignalerNode = new ISLISPErrorSignalerNode(this);
        }

        abstract Object execute(Object a, Object b);

        @Specialization(rewriteOn = ArithmeticException.class)
        int doInts(int a, int b) {
            return Math.addExact(a, b);
        }

        @Specialization
        @TruffleBoundary
        Object doBigInts(LispBigInteger a, LispBigInteger b) {
            var result = a.add(b);
            if (a.data().signum() != b.data().signum()) {
                if (result.data().compareTo(MIN_INT) > -1 && result.data().compareTo(MAX_INT) < 1) {
                    return result.data().intValueExact();
                }
            }
            return result;
        }

        @Specialization
        double doDoubles(double a, double b) {
            return a + b;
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
