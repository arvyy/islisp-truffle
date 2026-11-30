package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.github.arvyy.islisp.runtime.LispStream;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.dsl.Fallback;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.interop.InteropLibrary;
import com.oracle.truffle.api.interop.UnsupportedMessageException;
import com.oracle.truffle.api.library.CachedLibrary;

import java.io.IOException;
import java.nio.file.StandardOpenOption;
import java.util.Set;

/**
 * Implements `open-output-file` function.
 */
public abstract class ISLISPOpenOutputFile extends ISLISPBuiltinFunctionRootNode {

    ISLISPOpenOutputFile(TruffleLanguage<?> language) {
        super("open-output-file", arg(1, 2), language);
    }

    @Override
    public final Object executeImpl(VirtualFrame frame) {
        return executeGeneric(frame.getArguments()[1]);
    }

    abstract Object executeGeneric(Object filename);

    @Specialization
    @CompilerDirectives.TruffleBoundary
    Object doString(String filename) {
        var file = ISLISPContext.get(this).getEnv().getPublicTruffleFile(filename);
        try {
            var channel = file.newByteChannel(Set.of(
                StandardOpenOption.WRITE,
                StandardOpenOption.CREATE));
            return new LispStream(channel, false, true);
        } catch (IOException e) {
            return errorSignalerNode.signalIOError(e);
        }
    }

    @Specialization(guards = {
        "interopLibrary.isString(o)"
    }, limit = "3")
    Object doInterop(
        Object o,
        @CachedLibrary(value = "o") InteropLibrary interopLibrary
    ) {
        try {
            return doString(interopLibrary.asString(o));
        } catch (UnsupportedMessageException e) {
            return errorSignalerNode.signalTruffleInteropError(e);
        }
    }

    @Fallback
    Object doFallback(Object obj) {
        ISLISPContext r = ISLISPContext.get(this);
        return errorSignalerNode.signalWrongType(obj, r.getRootModule().lookupClass(r.namedSymbol("<string>")));
    }

    /**
     * Construct LispFunction using this root node.
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(ISLISPOpenOutputFileNodeGen.create(lang).getCallTarget());
    }

}
