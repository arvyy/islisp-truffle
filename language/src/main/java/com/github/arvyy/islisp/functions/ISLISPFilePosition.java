package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispBigInteger;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.github.arvyy.islisp.runtime.LispStream;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.dsl.Fallback;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.frame.VirtualFrame;

import java.io.IOException;
import java.math.BigInteger;

/**
 * Implements `file-position` function.
 */
public abstract class ISLISPFilePosition extends ISLISPBuiltinFunctionRootNode {

    ISLISPFilePosition(TruffleLanguage<?> language) {
        super("file-position", arg(1), language);
    }

    @Override
    public final Object executeImpl(VirtualFrame frame) {
        return executeGeneric(frame.getArguments()[1]);
    }

    abstract Object executeGeneric(Object obj);

    @Specialization
    @CompilerDirectives.TruffleBoundary
    Object doProper(LispStream stream) {
        if (stream.isFileBased()) {
            try {
                return new LispBigInteger(BigInteger.valueOf(stream.getFilePosition()));
            } catch (IOException e) {
                return errorSignalerNode.signalIOError(e);
            }
        }
        ISLISPContext r = ISLISPContext.get(this);
        return errorSignalerNode.signalDomainError(
            "file-position called on non-file stream",
            stream,
            r.getRootModule().lookupClass(r.namedSymbol("<stream>")));
    }

    @Fallback
    Object doFallback(Object obj) {
        ISLISPContext r = ISLISPContext.get(this);
        return errorSignalerNode.signalWrongType(obj, r.getRootModule().lookupClass(r.namedSymbol("<stream>")));
    }

    /**
     * Construct LispFunction using this root node.
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(ISLISPFilePositionNodeGen.create(lang).getCallTarget());
    }

}
