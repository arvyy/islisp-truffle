package com.github.arvyy.islisp.nodes;

import com.github.arvyy.islisp.runtime.ArraySlice;
import com.github.arvyy.islisp.runtime.Closure;
import com.github.arvyy.islisp.runtime.GenericMethodApplicableMethods;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.CallTarget;
import com.oracle.truffle.api.CompilerAsserts;
import com.oracle.truffle.api.dsl.Cached;
import com.oracle.truffle.api.dsl.ReportPolymorphism;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.nodes.ExplodeLoop;
import com.oracle.truffle.api.nodes.Node;

/**
 * Helper node for dispatching generic calls. Invoked on initial generic call and subsequent `call-next-method` calls.
 */
public abstract class ISLISPGenericFunctionDispatchNode extends Node {

    /**
     * Execute dispatch of the generic function.
     *
     * @param methods collected applicable methods for this specific invocation
     * @param arguments function arguments
     * @return generic function result
     */
    public abstract Object executeDispatch(GenericMethodApplicableMethods methods, Object[] arguments);

    @ExplodeLoop
    @Specialization(
        // applicableMethods must come first, first arg must be compilation-constant
        guards = { "applicableMethodsEqual(applicableMethods, applicableMethodsArg)" },
        limit = "3"
    )
    Object doCached(
        GenericMethodApplicableMethods applicableMethodsArg,
        Object[] args,
        @Cached("applicableMethodsArg") GenericMethodApplicableMethods applicableMethods,
        @Cached ISLISPFunctionDispatchNode functionDispatchNode
    ) {
        if (applicableMethods.aroundMethods().size() != 0) {
            var newApplicableMethods = new GenericMethodApplicableMethods(
                applicableMethods.primaryMethods(),
                applicableMethods.aroundMethods().drop(1),
                applicableMethods.beforeMethods(),
                applicableMethods.afterMethods()
            );
            var closure = new Closure(null, newApplicableMethods, args);
            var fun = new LispFunction(closure, applicableMethods.aroundMethods().get(0).callTarget());
            return functionDispatchNode.executeDispatch(fun, args, false);
        } else {
            for (int i = applicableMethods.beforeMethods().start(); i < applicableMethods.beforeMethods().end(); i++) {
                var fun = new LispFunction(applicableMethods.beforeMethods().els()[i].callTarget());
                functionDispatchNode.executeDispatch(fun, args, false);
            }
            var newApplicableMethods = new GenericMethodApplicableMethods(
                applicableMethods.primaryMethods().drop(1),
                ArraySlice.empty(),
                ArraySlice.empty(),
                ArraySlice.empty()
            );
            var closure = new Closure(null, newApplicableMethods, args);
            var fun = new LispFunction(closure, applicableMethods.primaryMethods().get(0).callTarget());
            var result = functionDispatchNode.executeDispatch(fun, args, false);
            for (int i = applicableMethods.afterMethods().start(); i < applicableMethods.afterMethods().end(); i++) {
                var afterFun = new LispFunction(applicableMethods.afterMethods().els()[i].callTarget());
                functionDispatchNode.executeDispatch(afterFun, args, false);
            }
            return result;
        }
    }

    boolean applicableMethodsEqual(GenericMethodApplicableMethods m1, GenericMethodApplicableMethods m2) {
        if (m1 == m2) return true;
        CompilerAsserts.partialEvaluationConstant(m1);
        return arraySliceEqual(m1.primaryMethods().size(), m1.primaryMethods(), m2.primaryMethods())
            && arraySliceEqual(m1.aroundMethods().size(), m1.aroundMethods(), m2.aroundMethods())
            && arraySliceEqual(m1.beforeMethods().size(), m1.beforeMethods(), m2.beforeMethods())
            && arraySliceEqual(m1.afterMethods().size(), m1.afterMethods(), m2.afterMethods());
    }

    @ExplodeLoop
    boolean arraySliceEqual(int size, ArraySlice s1, ArraySlice s2) {
        CompilerAsserts.partialEvaluationConstant(size);
        if (s1.size() != s2.size()) {
            return false;
        }
        for (var i = 0; i < size; i++) {
            if (s1.get(i) != s2.get(i)) {
                return false;
            }
        }
        return true;
    }

    @Specialization
    @ReportPolymorphism.Megamorphic
    Object doUncached(
        GenericMethodApplicableMethods applicableMethods,
        Object[] args,
        @Cached ISLISPFunctionDispatchNode functionDispatchNode
    ) {
        if (applicableMethods.aroundMethods().size() != 0) {
            var newApplicableMethods = new GenericMethodApplicableMethods(
                applicableMethods.primaryMethods(),
                applicableMethods.aroundMethods().drop(1),
                applicableMethods.beforeMethods(),
                applicableMethods.afterMethods()
            );
            var closure = new Closure(null, newApplicableMethods, args);
            var fun = new LispFunction(closure, applicableMethods.aroundMethods().get(0).callTarget());
            return functionDispatchNode.executeDispatch(fun, args, false);
        } else {
            for (int i = applicableMethods.beforeMethods().start(); i < applicableMethods.beforeMethods().end(); i++) {
                var fun = new LispFunction(applicableMethods.beforeMethods().els()[i].callTarget());
                functionDispatchNode.executeDispatch(fun, args, false);
            }
            var newApplicableMethods = new GenericMethodApplicableMethods(
                applicableMethods.primaryMethods().drop(1),
                ArraySlice.empty(),
                ArraySlice.empty(),
                ArraySlice.empty()
            );
            var closure = new Closure(null, newApplicableMethods, args);
            var fun = new LispFunction(closure, applicableMethods.primaryMethods().get(0).callTarget());
            var result = functionDispatchNode.executeDispatch(fun, args, false);
            for (int i = applicableMethods.afterMethods().start(); i < applicableMethods.afterMethods().end(); i++) {
                var afterFun = new LispFunction(applicableMethods.afterMethods().els()[i].callTarget());
                functionDispatchNode.executeDispatch(afterFun, args, false);
            }
            return result;
        }
    }


}
