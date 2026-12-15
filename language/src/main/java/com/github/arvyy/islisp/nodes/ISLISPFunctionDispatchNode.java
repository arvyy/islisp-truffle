package com.github.arvyy.islisp.nodes;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.functions.ISLISPBuiltinFunctionRootNode;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.CallTarget;
import com.oracle.truffle.api.RootCallTarget;
import com.oracle.truffle.api.dsl.Cached;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.interop.ArityException;
import com.oracle.truffle.api.interop.InteropLibrary;
import com.oracle.truffle.api.interop.UnsupportedMessageException;
import com.oracle.truffle.api.interop.UnsupportedTypeException;
import com.oracle.truffle.api.library.CachedLibrary;
import com.oracle.truffle.api.nodes.DirectCallNode;
import com.oracle.truffle.api.nodes.IndirectCallNode;
import com.oracle.truffle.api.nodes.Node;

/**
 * Util node for dispatching a function call. Exists to reuse same specialization mechanism of Direct/Indirect calls
 * regardless if function being called is a global function or a funcall of a value.
 */
public abstract class ISLISPFunctionDispatchNode extends Node {

    @Child
    private ISLISPErrorSignalerNode errorSignalerNode;

    /**
     * Create dispatch node.
     */
    public ISLISPFunctionDispatchNode() {
        errorSignalerNode = new ISLISPErrorSignalerNode(this);
    }

    /**
     * Execute function dispatch.
     *
     * @param lispFunction function to be called
     * @param arguments function arguments
     * @param closureInFirstArg whether closure is already first argument
     * @return function result
     */
    public abstract Object executeDispatch(Object lispFunction, Object[] arguments, boolean closureInFirstArg);

    @Specialization(guards = {
        "f.callTarget() == callTarget",
        "closureInFirstArg == true"
    }, limit = "3")
    Object doLispFunctionDirectCallWithClosure(
        LispFunction f,
        Object[] args,
        boolean closureInFirstArg,
        @Cached("f.callTarget()") CallTarget callTarget,
        @Cached("createDirectCallNode(f)") DirectCallNode callNode
    ) {
        return callNode.call(args);
    }

    @Specialization(guards = {
        "f.callTarget() == callTarget",
        "closureInFirstArg == false"
    }, limit = "3")
    Object doLispFunctionDirectCallWithoutClosure(
        LispFunction f,
        Object[] args,
        boolean closureInFirstArg,
        @Cached("f.callTarget()") CallTarget callTarget,
        @Cached("createDirectCallNode(f)") DirectCallNode callNode
    ) {
        var fullArgs = new Object[args.length + 1];
        fullArgs[0] = f.closure();
        System.arraycopy(args, 0, fullArgs, 1, args.length);
        return callNode.call(fullArgs);
    }

    static DirectCallNode createDirectCallNode(LispFunction f) {
        var n = DirectCallNode.create(f.callTarget());
        if (f.inline()) {
            n.forceInlining();
        }
        boolean shouldClone = false;
        if (f.callTarget() instanceof RootCallTarget root
            && root.getRootNode() instanceof ISLISPBuiltinFunctionRootNode r) {
            if (r.forceClone()) {
                shouldClone = true;
            }
        }
        if (f.isGeneric()) {
            shouldClone = true;
        }
        if (shouldClone) {
            n.cloneCallTarget();
        }
        return n;
    }

    @Specialization(guards = {
        "closureInFirstArg == true"
    })
    Object doLispFunctionIndirectCall(
        LispFunction f,
        Object[] args,
        boolean closureInFirstArg,
        @Cached IndirectCallNode callNode
    ) {
        return callNode.call(f.callTarget(), args);
    }

    @Specialization(guards = {
        "interopLibrary.isExecutable(o)",
        "closureInFirstArg == false"
    }, limit = "3")
    Object doCached(
        Object o,
        Object[] args,
        boolean closureInFirstArg,
        @CachedLibrary("o") InteropLibrary interopLibrary
    ) {
        try {
            return interopLibrary.execute(o, args);
        } catch (UnsupportedMessageException | UnsupportedTypeException | ArityException e) {
            return errorSignalerNode.signalTruffleInteropError(e);
        }
    }

    @Specialization
    Object doUncached(Object o, Object[] args, boolean closureInFirstArg) {
        var interopLibrary = InteropLibrary.getUncached();
        Object[] realArgs;
        if (closureInFirstArg) {
            // should never happen
            realArgs = new Object[args.length - 1];
            System.arraycopy(args, 1, realArgs, 0, realArgs.length);
        } else {
            realArgs = args;
        }
        if (interopLibrary.isExecutable(o)) {
            try {
                return interopLibrary.execute(o, realArgs);
            } catch (UnsupportedMessageException | UnsupportedTypeException | ArityException e) {
                return errorSignalerNode.signalTruffleInteropError(e);
            }
        } else {
            var ctx = ISLISPContext.get(this);
            var functionClass = ctx.getModule(ctx.namedSymbol("ROOT")).lookupClass(ctx.namedSymbol("<function>"));
            return errorSignalerNode.signalWrongType(o, functionClass);
        }
    }

}
