package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.runtime.LispFunction;
import com.github.arvyy.islisp.runtime.StandardClass;
import com.github.arvyy.islisp.runtime.StandardClass.Slot;
import com.github.arvyy.islisp.runtime.StandardClassObject;
import com.github.arvyy.islisp.runtime.Symbol;
import com.oracle.truffle.api.CompilerAsserts;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.dsl.Cached;
import com.oracle.truffle.api.dsl.Fallback;
import com.oracle.truffle.api.dsl.ReportPolymorphism;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.nodes.ExplodeLoop;

/**
 * Implements base `initialize-object` method for any standard-class object.
 * Assigns uninitialized fields initform or supplied initarg values.
 */
public abstract class ISLISPInitializeObject extends ISLISPBuiltinFunctionRootNode {

    ISLISPInitializeObject(TruffleLanguage<?> language) {
        super("initialize-object", vararg(1), language);
    }

    @Specialization(
        limit = "20",
        guards = {
            "clazz == getClazz(frame)",
            "initArgsMatchOrder(frame, initArgNames)"
        }
    )
    @ExplodeLoop
    Object doCached(
        VirtualFrame frame,
        @Cached("getClazz(frame)") StandardClass clazz,
        @Cached(value = "getInitArgNames(frame)", dimensions = 1) Symbol[] initArgNames,
        @Cached(value = "computeSlots(clazz, initArgNames)", dimensions = 1) Slot[] slots
    ) {
        var obj = (StandardClassObject) frame.getArguments()[1];
        for (var i = 0; i < slots.length; i++) {
            var slot = slots[i];
            if (slot.property().getObject(obj.data()) == null) {
                slot.property().setObject(obj.data(), frame.getArguments()[2 + 2 * i + 1]);
            }
        }
        return obj;
    }

    StandardClass getClazz(VirtualFrame frame) {
        return ((StandardClassObject) frame.getArguments()[1]).clazz();
    }

    Symbol[] getInitArgNames(VirtualFrame frame) {
        var argc = frame.getArguments().length;
        var initArgsLen = (argc - 2) / 2;
        var symbols = new Symbol[initArgsLen];
        for (var i = 0; i < initArgsLen; i++) {
            symbols[i] = (Symbol) frame.getArguments()[2 + i * 2];
        }
        return symbols;
    }

    Slot[] computeSlots(StandardClass clazz, Symbol[] initArgNames) {
        var slots = new Slot[initArgNames.length];
        for (var i = 0; i < slots.length; i++) {
            var initArg = initArgNames[i];
            for (int j = 0; j < clazz.slots().length; j++) {
                var slot = clazz.slots()[j];
                if (slot.initArg() != null
                    && slot.initArg().identityReference().getId() == initArg.identityReference().getId())
                {
                    slots[i] = slot;
                }
            }
        }
        return slots;
    }

    @ExplodeLoop
    boolean initArgsMatchOrder(VirtualFrame frame, Symbol[] a) {
        CompilerAsserts.partialEvaluationConstant(a.length);
        var argc = frame.getArguments().length;
        var initArgsLen = (argc - 2) / 2;
        if (a.length != initArgsLen) {
            return false;
        }
        for (var i = 0; i < a.length; i++) {
            var argName = (Symbol) frame.getArguments()[2 + i * 2];
            if (a[i].identityReference().getId() != argName.identityReference().getId()) {
                return false;
            }
        }
        return true;
    }

    @Specialization
    @ReportPolymorphism.Megamorphic
    Object doFallback(VirtualFrame frame) {
        var obj = (StandardClassObject) frame.getArguments()[1];
        var clazz = obj.clazz();
        for (int i = 2; i < frame.getArguments().length; i += 2) {
            var initArg = (Symbol) frame.getArguments()[i];
            for (int j = 0; j < clazz.slots().length; j++) {
                var slot = clazz.slots()[j];
                if (slot.initArg() != null
                    && slot.initArg().identityReference().getId() == initArg.identityReference().getId()
                    && slot.property().getObject(obj.data()) == null
                ) {
                    slot.property().setObject(obj.data(), frame.getArguments()[i + 1]);
                }
            }
        }
        return obj;
    }

    /**
     * Construct LispFunction using this root node.
     *
     * @param lang truffle language reference
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang) {
        return new LispFunction(ISLISPInitializeObjectNodeGen.create(lang).getCallTarget());
    }

}
