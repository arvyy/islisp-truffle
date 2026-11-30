package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.dsl.Fallback;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.interop.InteropLibrary;
import com.oracle.truffle.api.interop.UnsupportedMessageException;
import com.oracle.truffle.api.library.CachedLibrary;

import java.io.IOException;

/**
 * Implements `delete-file` function.
 */
public abstract class ISLISPDeleteFile extends ISLISPBuiltinFunctionRootNode {

    ISLISPDeleteFile(TruffleLanguage<?> language) {
        super("delete-file", arg(1), language);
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
            file.delete();
        } catch (IOException e) {
        }
        return ISLISPContext.get(this).getNil();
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
        return new LispFunction(ISLISPDeleteFileNodeGen.create(lang).getCallTarget());
    }

}
