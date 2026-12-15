package com.github.arvyy.islisp.parser;

import com.github.arvyy.islisp.runtime.Symbol;
import com.github.arvyy.islisp.runtime.SymbolReference;
import com.oracle.truffle.api.frame.FrameDescriptor;
import com.oracle.truffle.api.source.SourceSection;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Necessary parser context while doing recursive paring descent.
 * Needs to be public since it gets saved under debugger node to be reused during
 * inline parsing context from debugger.
 */
public final class ParserContext {
    final Symbol module;
    final List<ClosureScope> closureScopes;
    final LexicalScope<SymbolReference, VariableContext> variables;
    final LexicalScope<SymbolReference, VariableContext> localFunctions;
    final IdGen blocksIdGen;
    final LexicalScope<SymbolReference, Integer> blocks;
    final LexicalScope<SymbolReference, Integer> tagbodyTags;

    final FrameDescriptor.Builder frameBuilder;


    /**
     * Create parser context for given module.
     *
     * @param module module symbol
     * @return parser context
     */
    public static ParserContext create(Symbol module) {
        return new ParserContext(
                module,
                List.of(),
                new LexicalScope<>(),
                new LexicalScope<>(),
                new IdGen(),
                new LexicalScope<>(),
                new LexicalScope<>(),
                FrameDescriptor.newBuilder());
    }

    private ParserContext(
            Symbol module,
            List<ClosureScope> closureScopes,
            LexicalScope<SymbolReference, VariableContext> variables,
            LexicalScope<SymbolReference, VariableContext> localFunctions,
            IdGen blocksIdGen,
            LexicalScope<SymbolReference, Integer> blocks,
            LexicalScope<SymbolReference, Integer> tagbodyTags,
            FrameDescriptor.Builder frameBuilder) {
        this.module = module;
        this.closureScopes = closureScopes;
        this.variables = variables;
        this.localFunctions = localFunctions;
        this.blocksIdGen = blocksIdGen;
        this.blocks = blocks;
        this.frameBuilder = frameBuilder;
        this.tagbodyTags = tagbodyTags;
    }

    ParserContext pushClosureScope() {
        List<ClosureScope> lst;
        if (closureScopes.isEmpty()) {
            lst = List.of(new ClosureScope(1));
        } else {
            lst = new ArrayList<>(closureScopes);
            lst.add(new ClosureScope(lst.size() + 1));
        }
        return new ParserContext(
                module,
                lst,
                variables,
                localFunctions,
                blocksIdGen,
                blocks,
                tagbodyTags,
                frameBuilder);
    }

    ParserContext pushLexicalScope(Map<SymbolReference, VariableContext> vars) {
        return new ParserContext(
                module,
                closureScopes,
                new LexicalScope<>(variables, vars),
                localFunctions,
                blocksIdGen,
                blocks,
                tagbodyTags,
                frameBuilder);
    }

    ParserContext pushLexicalFunctionScope(Map<SymbolReference, VariableContext> vars) {
        return new ParserContext(
                module,
                closureScopes,
                variables,
                new LexicalScope<>(localFunctions, vars),
                blocksIdGen,
                blocks,
                tagbodyTags,
                frameBuilder);
    }

    ParserContext pushBlockScope(SymbolReference blockName) {
        var newBlocks = new LexicalScope<>(blocks, Map.of(blockName, blocksIdGen.next()));
        return new ParserContext(
                module,
                closureScopes,
                variables,
                localFunctions,
                blocksIdGen,
                newBlocks,
                tagbodyTags,
                frameBuilder);
    }

    ParserContext pushTagbodyScope(List<SymbolReference> tags) {
        var map = new HashMap<SymbolReference, Integer>();
        for (var tag: tags) {
            map.put(tag, blocksIdGen.next());
        }
        var newTagbodyTags = new LexicalScope<>(tagbodyTags, map);
        return new ParserContext(
                module,
                closureScopes,
                variables,
                localFunctions,
                blocksIdGen,
                blocks,
                newTagbodyTags,
                frameBuilder);
    }

    ParserContext pushFrameDescriptor() {
        return new ParserContext(
                module,
                closureScopes,
                variables,
                localFunctions,
                blocksIdGen,
                blocks,
                tagbodyTags,
                FrameDescriptor.newBuilder());
    }

    int currentFrameDepth() {
        if (closureScopes.isEmpty()) {
            return 0;
        }
        return closureScopes.get(closureScopes.size() - 1).getFrameDepth();
    }

    boolean currentClosureIsCapturing() {
        if (closureScopes.isEmpty()) {
            return false;
        }
        return closureScopes.get(closureScopes.size() - 1).isCapturing();
    }

    void markCapturingUntil(int frameDepth) {
        for (var c: closureScopes) {
            if (c.frameDepth > frameDepth) {
                c.markAsCapturing();
            }
        }
    }

    static class VariableContext {
        private boolean referenced = false;

        String name;
        int frameDepth;
        int slot;
        SourceSection declarationLocation;

        public void markReferenced() {
            referenced = true;
        }

        public boolean isReferenced() {
            return referenced;
        }
    }

    static class ClosureScope {
        private final int frameDepth;
        private boolean capturing;

        ClosureScope(int frameDepth) {
            this.frameDepth = frameDepth;
            capturing = false;
        }

        public int getFrameDepth() {
            return frameDepth;
        }

        public boolean isCapturing() {
            return capturing;
        }

        public void markAsCapturing() {
            capturing = true;
        }
    }

    /**
     * Build local scope variable info from the context.
     *
     * @return a list, where each element represents a scope, wherein each scope is a list of variables it contains.
     * list are ordered from parent scope to child scope.
     *
     */
    public List<List<LocalScopeVariable>> getLocalScopeVariables() {
        var lst = new ArrayList<List<LocalScopeVariable>>();
        var lexicalScope = variables;
        while (lexicalScope != null) {
            var scopevars = new ArrayList<LocalScopeVariable>();
            for (var key: lexicalScope.listLocalKeys()) {
                var value = lexicalScope.get(key).get();
                var scopevar = new LocalScopeVariable(value.name, currentFrameDepth() - value.frameDepth, value.slot);
                scopevars.add(scopevar);
            }
            if (!scopevars.isEmpty()) {
                lst.add(scopevars);
            }
            lexicalScope = lexicalScope.getParent();
        }
        return lst;
    }

}
