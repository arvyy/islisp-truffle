package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.source.Source;

/**
 * Implements `eval` function used for interop with other truffle languages.
 */
public class ISLISPEval extends ISLISPBuiltinFunctionRootNode {

    ISLISPEval(TruffleLanguage<?> lang) {
        super("eval", arg(2), lang);
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        var lang = (String) frame.getArguments()[1];
        var script = (String) frame.getArguments()[2];
        return executeBoundary(lang, script);
    }

    @CompilerDirectives.TruffleBoundary
    Object executeBoundary(String lang, String script) {
        var ctx = ISLISPContext.get(this);
        var env = ctx.getEnv();
        var source = Source.newBuilder(lang, script, "<eval>").build();
        var target = env.parsePublic(source);
        return target.call();
    }

    /**
     * Construct LispFunction using this root node.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(new ISLISPEval(lang).getCallTarget());
    }
}
