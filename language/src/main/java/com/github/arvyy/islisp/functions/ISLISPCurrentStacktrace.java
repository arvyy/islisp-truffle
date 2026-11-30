package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.runtime.LispFunction;
import com.github.arvyy.islisp.runtime.LispVector;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.TruffleStackTrace;
import com.oracle.truffle.api.TruffleStackTraceElement;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.nodes.Node;
import com.oracle.truffle.api.source.SourceSection;

import java.util.ArrayList;
import java.util.List;

/**
 * Get current stacktrace; used as a default method implementation for
 * fill-stacktrace for condition.
 */
public class ISLISPCurrentStacktrace extends ISLISPBuiltinFunctionRootNode {

    ISLISPCurrentStacktrace(TruffleLanguage<?> language) {
        super("current-stacktrace", arg(0), language);
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        return currentStacktrace();
    }

    /**
     * @return current ISLISP stacktrace as a vector of strings.
     */
    public static LispVector currentStacktrace() {
        var e = new RuntimeException();
        var stacktrace = TruffleStackTrace.getStackTrace(e);
        return stacktraceLines(stacktrace);
    }

    @CompilerDirectives.TruffleBoundary
    static LispVector stacktraceLines(List<TruffleStackTraceElement> stackTraceElementList) {
        var lst = new ArrayList<Object>();
        for (var e: stackTraceElementList) {
            var source = findSourceSection(e.getLocation());
            if (source != null && !source.getSource().isInternal())  {
                var element = new Object[]{
                    source.getSource().getName(),
                    source.getStartLine(),
                    source.getStartColumn(),
                    source.getEndLine(),
                    source.getEndColumn()
                };
                lst.add(new LispVector(element));
            }
        }
        return new LispVector(lst.toArray());
    }

    static SourceSection findSourceSection(Node n) {
        if (n == null) {
            return null;
        }
        if (n.getSourceSection() != null) {
            return n.getSourceSection();
        }
        return findSourceSection(n.getParent());
    }

    /**
     * Construct LispFunction using this root node.
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(new ISLISPCurrentStacktrace(lang).getCallTarget());
    }
}
