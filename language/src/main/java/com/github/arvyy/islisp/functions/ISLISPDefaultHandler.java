package com.github.arvyy.islisp.functions;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.exceptions.ISLISPError;
import com.github.arvyy.islisp.nodes.ISLISPFunctionDispatchNode;
import com.github.arvyy.islisp.nodes.ISLISPFunctionDispatchNodeGen;
import com.github.arvyy.islisp.nodes.ISLISPInteractiveDebugger;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.TruffleLanguage;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements default condition-handler. Equivalent to
 * (lambda (condition)
 *   (report-condition condition (error-output))
 *   (exit 1))
 */
public class ISLISPDefaultHandler extends ISLISPBuiltinFunctionRootNode {

    @Child
    private ISLISPFunctionDispatchNode dispatchNode;

    @Child
    private ISLISPInteractiveDebugger interactiveDebugger;

    private final boolean isInteractive;

    ISLISPDefaultHandler(
        TruffleLanguage<?> language,
        boolean isInteractive
    ) {
        super("default-handler", arg(1), language);
        this.isInteractive = isInteractive;
        dispatchNode = ISLISPFunctionDispatchNodeGen.create();
        interactiveDebugger = new ISLISPInteractiveDebugger();
    }

    @Override
    public Object executeImpl(VirtualFrame frame) {
        var ctx = ISLISPContext.get(this);
        var exitFunction = ctx.getRootModule().lookupFunction(ctx.namedSymbol("exit"));
        var reportConditionFunction = ctx.getRootModule().lookupFunction(ctx.namedSymbol("report-condition"));
        var errorOutputFunction = ctx.getRootModule().lookupFunction(ctx.namedSymbol("error-output"));
        var errorOutput = dispatchNode.executeDispatch(
                errorOutputFunction,
                new Object[]{errorOutputFunction.closure()},
                true);
        var condition = frame.getArguments()[1];
        dispatchNode.executeDispatch(
                reportConditionFunction,
                new Object[]{reportConditionFunction.closure(), condition, errorOutput},
                true);
        if (isInteractive) {
            interactiveDebugger.startRepl(condition);
            throw new ISLISPError("Interactive debugger returned normally", this);
        } else {
            return dispatchNode.executeDispatch(exitFunction, new Object[] {exitFunction.closure(), 1}, true);
        }
    }

    /**
     * Construct LispFunction using this root node.
     * @param lang truffle language reference
     * @param isInteractive if true, do not exit on unexpected exception
     * @return lisp function
     */
    public static LispFunction makeLispFunction(TruffleLanguage<?> lang, boolean isInteractive) {
        return new LispFunction(new ISLISPDefaultHandler(lang, isInteractive).getCallTarget());
    }
}
