package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.github.arvyy.islisp.runtime.LispStream;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.frame.VirtualFrame;

import java.io.IOException;

/**
 * Implements `finish-output` function.
 */
public class ISLISPFinishOutput extends ISLISPBuiltinFunctionRootNode {

    ISLISPFinishOutput(TruffleLanguage<?> language) {
        super("finish-output", arg(1), language);
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        var ctx = ISLISPContext.get(this);
        if (frame.getArguments()[1] instanceof LispStream stream) {
            flush(stream);
            return ctx.getNil();
        }
        return errorSignalerNode.signalWrongType(
                frame.getArguments()[1],
                ctx.getRootModule().lookupClass(ctx.namedSymbol("<stream>")));
    }

    @CompilerDirectives.TruffleBoundary
    void flush(LispStream out) {
        try {
            out.flush();
        } catch (IOException ignored) {
        }
    }

    /**
     * Construct LispFunction using this root node.
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(new ISLISPFinishOutput(lang).getCallTarget());
    }
}
