package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.Utils;
import com.github.arvyy.islisp.exceptions.ISLISPError;
import com.github.arvyy.islisp.functions.ISLISPEltNodeGen.IntegerReaderNodeGen;
import com.github.arvyy.islisp.nodes.ISLISPErrorSignalerNode;
import com.github.arvyy.islisp.nodes.ISLISPTypes;
import com.github.arvyy.islisp.runtime.*;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.CompilerDirectives.TruffleBoundary;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.dsl.Fallback;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.dsl.TypeSystemReference;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.interop.InteropException;
import com.oracle.truffle.api.interop.InteropLibrary;
import com.oracle.truffle.api.library.CachedLibrary;
import com.oracle.truffle.api.nodes.Node;
import com.oracle.truffle.api.source.Source;
import com.oracle.truffle.api.source.SourceSection;

/**
 * Implements `elt` function, that returns an element in sequence for a given index.
 */
@TypeSystemReference(ISLISPTypes.class)
public abstract class ISLISPElt extends ISLISPBuiltinFunctionRootNode {

    @Child
    IntegerReaderNode integerReader;

    @CompilerDirectives.CompilationFinal
    LispClass cList, cInteger;

    ISLISPElt(TruffleLanguage<?> language) {
        super("elt", arg(2), language);
        integerReader = IntegerReaderNodeGen.create();
    }

    @Override
    @CompilerDirectives.TruffleBoundary
    public SourceSection getSourceSection() {
        return Source.newBuilder("islisp", "", ISLISPElt.class.getSimpleName())
            .internal(true)
            .build()
            .createSection(1);
    }

    LispClass cList() {
        if (cList == null) {
            CompilerDirectives.transferToInterpreterAndInvalidate();
            var ctx = ISLISPContext.get(this);
            cList = ctx.getModule(ctx.namedSymbol("ROOT")).lookupClass(ctx.namedSymbol("<list>"));
        }
        return cList;
    }

    LispClass cInteger() {
        if (cInteger == null) {
            CompilerDirectives.transferToInterpreterAndInvalidate();
            var ctx = ISLISPContext.get(this);
            cInteger = ctx.getModule(ctx.namedSymbol("ROOT")).lookupClass(ctx.namedSymbol("<integer>"));
        }
        return cInteger;
    }

    @Override
    public final Object executeImpl(VirtualFrame frame) {
        var seq = frame.getArguments()[1];
        var index = integerReader.execute(frame.getArguments()[2]);
        return executeGeneric(seq, index);
    }

    abstract Object executeGeneric(Object seq, int index);

    @Specialization
    Object doList(Pair p, int index) {
        var value = p;
        if (index < 0) {
            try {
                return errorSignalerNode.signalIndexOutOfRange(index, getListSize(p));
            } catch (Utils.NotAList e) {
                return errorSignalerNode.signalWrongType(
                    p,
                    cList());
            }
        }
        for (int i = 0; i < index; i++) {
            if (value.cdr() instanceof Pair pair) {
                value = pair;
                continue;
            }
            if (Utils.isNil(this, value.cdr())) {
                try {
                    return errorSignalerNode.signalIndexOutOfRange(index,  getListSize(p));
                } catch (Utils.NotAList e) {
                    return errorSignalerNode.signalWrongType(
                        p,
                        cList());
                }
            } else {
                return errorSignalerNode.signalDomainError(
                    "Not a proper list",
                    value.cdr(),
                    cList());
            }
        }
        return value.car();
    }

    @CompilerDirectives.TruffleBoundary
    int getListSize(Pair p) throws Utils.NotAList {
        return Utils.readList(p).size();
    }

    @Specialization
    Object doVector(LispVector vec, int index) {
        if (index < 0 || index >= vec.values().length) {
            return errorSignalerNode.signalIndexOutOfRange(index, vec.values().length);
        }
        return vec.values()[index];
    }

    @Specialization
    Object doString(String str, int index) {
        if (index < 0 || index >= str.length()) {
            return errorSignalerNode.signalIndexOutOfRange(index, str.length());
        }
        return new LispChar(str.codePointAt(index));
    }

    @Specialization
    Object doMutableString(LispMutableString str, int index) {
        if (index < 0 || index >= str.chars().length) {
            return errorSignalerNode.signalIndexOutOfRange(index, str.chars().length);
        }
        return str.chars()[index];
    }

    @Specialization(guards = {
        "interop.hasArrayElements(o)"
    }, limit = "3")
    Object doTruffleVector(
        Object o,
        int index,
        @CachedLibrary("o") InteropLibrary interop
    ) {
        try {
            return interop.readArrayElement(o, index);
        } catch (InteropException e) {
            return errorSignalerNode.signalTruffleInteropError(e);
        }
    }

    @Fallback
    Object fallback(Object seq, int index) {
        return errorSignalerNode.signalWrongType(
            seq,
            cList());
    }

    /**
     * Construct LispFunction using this root node.
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        var callTarget = ISLISPEltNodeGen.create(lang).getCallTarget();
        return new LispFunction(
            new Closure(null, null, null),
            callTarget,
            false,
            true);
    }

    @TypeSystemReference(ISLISPTypes.class)
    abstract static class IntegerReaderNode extends Node {

        @CompilerDirectives.CompilationFinal
        LispClass cList, cInteger;

        LispClass cInteger() {
            if (cInteger == null) {
                CompilerDirectives.transferToInterpreterAndInvalidate();
                var ctx = ISLISPContext.get(this);
                cInteger = ctx.getModule(ctx.namedSymbol("ROOT")).lookupClass(ctx.namedSymbol("<integer>"));
            }
            return cInteger;
        }

        @Child
        ISLISPErrorSignalerNode errorSignaller;

        abstract int execute(Object o);

        @Specialization
        int doInt(int i) {
            return i;
        }

        @Specialization
        @TruffleBoundary
        int doBigInt(LispBigInteger i) {
            return i.data().intValueExact();
        }

        @Fallback
        int fallback(Object o) {
            errorSignaller.signalWrongType(
                o,
                cInteger());
            throw new ISLISPError("shouldn't reach here", this);
        }

    }

}
