package com.github.arvyy.islisp.runtime;

import com.oracle.truffle.api.CallTarget;
import com.oracle.truffle.api.RootCallTarget;
import com.oracle.truffle.api.dsl.Cached;
import com.oracle.truffle.api.dsl.ReportPolymorphism;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.frame.MaterializedFrame;
import com.oracle.truffle.api.interop.InteropLibrary;
import com.oracle.truffle.api.interop.TruffleObject;
import com.oracle.truffle.api.library.ExportLibrary;
import com.oracle.truffle.api.library.ExportMessage;
import com.oracle.truffle.api.nodes.DirectCallNode;
import com.oracle.truffle.api.nodes.ExplodeLoop;
import com.oracle.truffle.api.nodes.IndirectCallNode;
import com.oracle.truffle.api.source.SourceSection;

/**
 * ISLISP invocable function object.
 *
 * @param meta meta information
 * @param closure necessary context to be passed when calling
 * @param callTarget function implementation
 * @param isGeneric whether this is plain or generic function
 * @param inline whether this function should be inlined when called directly
 */
@ExportLibrary(InteropLibrary.class)
public record LispFunction(
    Meta meta,
    Closure closure,
    CallTarget callTarget,
    boolean isGeneric,
    boolean inline
) implements TruffleObject {

    /**
    * Data bag for storing meta information associated with the function
    * to be used through introspection.
    *
    * @param name function name
    * @param argcMask bitwise mask to infer if function can be called with given count of args
    */
    public record Meta(
        String name,
        int argcMask
    ) { }

    /**
     * Create lisp function.
     *
     * @param meta meta information
     * @param callTarget call target
     * @param isGeneric whether this is plain or generic function
     * @param inline whether this function should be inlined when called directly
     */
    public LispFunction(
        Closure closure,
        CallTarget callTarget,
        boolean isGeneric,
        boolean inline
    ) {
        this(null, closure, callTarget, isGeneric, inline);
    }

    /**
     * Create plain lisp function.
     * @param meta meta information
     * @param callTarget call target
     */
    public LispFunction(Meta meta, CallTarget callTarget) {
        this(meta, new Closure(null, null, null), callTarget, false, false);
    }

    /**
     * Create plain lisp function.
     * @param callTarget call target
     */
    public LispFunction(CallTarget callTarget) {
        this(null, new Closure(null, null, null), callTarget, false, false);
    }

    /**
     * Create lisp function with given frame as closure.
     * @param meta meta information
     * @param frame materialized closure frame
     * @param callTarget call target
     */
    public LispFunction(Meta meta, MaterializedFrame frame, CallTarget callTarget) {
        this(meta, new Closure(frame, null, null), callTarget, false, false);
    }

    /**
     * Create lisp function with given frame as closure.
     * @param frame materialized closure frame
     * @param callTarget call target
     */
    public LispFunction(MaterializedFrame frame, CallTarget callTarget) {
        this(null, new Closure(frame, null, null), callTarget, false, false);
    }

    /**
     * Create lisp function with given generic invocation context.
     *
     * @param meta meta information
     * @param nextMethods applicable next methods
     * @param args initial invocation arguments
     * @param callTarget call target
     */
    public LispFunction(Meta meta, GenericMethodApplicableMethods nextMethods, Object[] args, CallTarget callTarget) {
        this(meta, new Closure(null, nextMethods, args), callTarget, true, false);
    }

    /**
     * Create lisp function with given generic invocation context.
     *
     * @param nextMethods applicable next methods
     * @param args initial invocation arguments
     * @param callTarget call target
     */
    public LispFunction(GenericMethodApplicableMethods nextMethods, Object[] args, CallTarget callTarget) {
        this(null, new Closure(null, nextMethods, args), callTarget, true, false);
    }

    /**
     * Create lisp function with given closure value.
     * @param meta meta information
     * @param closure closure
     * @param callTarget call target
     */
    public LispFunction(Meta meta, Closure closure, CallTarget callTarget) {
        this(meta, closure, callTarget, false, false);
    }

    /**
     * Create lisp function with given closure value.
     * @param closure closure
     * @param callTarget call target
     */
    public LispFunction(Closure closure, CallTarget callTarget) {
        this(null, closure, callTarget, false, false);
    }

    @ExportMessage
    boolean hasSourceLocation() {
        return callTarget instanceof RootCallTarget;
    }

    @ExportMessage
    SourceSection getSourceLocation() {
        if (callTarget instanceof RootCallTarget r) {
            return r.getRootNode().getSourceSection();
        }
        return null;
    }

    @ExportMessage
    boolean isExecutable() {
        return true;
    }

    @ExportMessage
    abstract static class Execute {

        @Specialization(
            limit = "3",
            guards = "function.callTarget() == prevCallTarget"
        )
        static Object doDirect(
            LispFunction function,
            Object[] args,
            @Cached("function.callTarget()") CallTarget prevCallTarget,
            @Cached("createDirectCallNode(function)") DirectCallNode callNode
        ) {
            var realArgs = new Object[args.length + 1];
            realArgs[0] = function.closure();
            System.arraycopy(args, 0, realArgs, 1, args.length);
            return callNode.call(realArgs);
        }

        static DirectCallNode createDirectCallNode(LispFunction fun) {
            var node = DirectCallNode.create(fun.callTarget());
            // generic calls have good chance that they're only used with same
            // type on call site (probably)
            if (fun.isGeneric) {
                node.cloneCallTarget();
            }
            if (fun.inline) {
                node.forceInlining();
            }
            return node;
        }

        @Specialization(replaces = "doDirect")
        @ReportPolymorphism.Megamorphic
        static Object doIndirect(
            LispFunction function,
            Object[] args,
            @Cached IndirectCallNode callNode
        ) {
            var realArgs = new Object[args.length + 1];
            realArgs[0] = function.closure();
            System.arraycopy(args, 0, realArgs, 1, args.length);
            return callNode.call(function.callTarget(), realArgs);
        }
    }

}
