package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.github.arvyy.islisp.runtime.Symbol;
import com.github.arvyy.islisp.runtime.ValueReference;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.dsl.Cached;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements `set-property` function.
 */
public abstract class ISLISPSetProperty extends ISLISPBuiltinFunctionRootNode {

    ISLISPSetProperty(TruffleLanguage<?> language) {
        super("set-property", arg(3), language);
    }

    @Override
    public final Object executeImpl(VirtualFrame frame) {
        return executeGeneric(frame.getArguments()[1], frame.getArguments()[2], frame.getArguments()[3]);
    }

    abstract Object executeGeneric(Object value, Object symbol, Object property);

    @Specialization(guards = {
        "symbol.identityReference().getId() == symbolLastId",
        "property.identityReference().getId() == propertyLastId"
    })
    Object doSymbols(
        Object value,
        Symbol symbol,
        Symbol property,
        @Cached("symbol.identityReference().getId()") int symbolLastId,
        @Cached("property.identityReference().getId()") int propertyLastId,
        @Cached("getPropertyReference(symbol, property)") ValueReference reference
    ) {
        reference.setValue(value);
        return value;
    }

    @Specialization(guards = {
        "notSymbol(symbol, property)"
    })
    Object doFallback(Object value, Object symbol, Object property) {
        var offender = symbol instanceof Symbol ? property : symbol;
        var ctx = ISLISPContext.get(this);
        return errorSignalerNode.signalWrongType(
                offender,
                ctx.getRootModule().lookupClass(ctx.namedSymbol("<symbol>")));
    }

    ValueReference getPropertyReference(Symbol symbol, Symbol property) {
        var ctx = ISLISPContext.get(this);
        return ctx.lookupSymbolProperty(symbol.identityReference(), property.identityReference());
    }

    boolean notSymbol(Object symbol, Object property) {
        return !(symbol instanceof Symbol && property instanceof Symbol);
    }

    /**
     * Construct LispFunction using this root node.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(ISLISPSetPropertyNodeGen.create(lang).getCallTarget());
    }

}
