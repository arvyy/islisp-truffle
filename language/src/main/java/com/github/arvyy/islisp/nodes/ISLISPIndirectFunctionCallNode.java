package com.github.arvyy.islisp.nodes;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.Utils;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.instrumentation.StandardTags;
import com.oracle.truffle.api.instrumentation.Tag;
import com.oracle.truffle.api.nodes.ExplodeLoop;
import com.oracle.truffle.api.source.SourceSection;

/**
 * Implements indirect function call, through funcall or apply syntax.
 */
public class ISLISPIndirectFunctionCallNode extends ISLISPExpressionNode {

    @Child
    private ISLISPExpressionNode fn;

    @Children
    private ISLISPExpressionNode[] arguments;

    @Child
    private ISLISPFunctionDispatchNode dispatchNode;

    @Child
    ISLISPErrorSignalerNode errorSignalerNode;

    private final boolean lastArgRest;

    /**
     * Create indirect function call node.
     *
     * @param fn expression that must yield a function value
     * @param arguments expressions which when executed form the function arguments
     * @param lastArgRest if last argument should be a list of remaining arguments that will be spliced
     *                    upon invocation.
     * @param sourceSection corresponding source section to this node
     */
    public ISLISPIndirectFunctionCallNode(
            ISLISPExpressionNode fn,
            ISLISPExpressionNode[] arguments,
            boolean lastArgRest,
            SourceSection sourceSection
    ) {
        super(sourceSection);
        this.fn = fn;
        this.arguments = arguments;
        this.lastArgRest = lastArgRest;
        errorSignalerNode = new ISLISPErrorSignalerNode(this);
        dispatchNode = ISLISPFunctionDispatchNodeGen.create();
    }

    @Override
    @ExplodeLoop
    public Object executeGeneric(VirtualFrame frame) {
        Object[] argValues;
        if (lastArgRest) {
            Object[] restArgValues;
            var restValue = arguments[arguments.length - 1].executeGeneric(frame);
            try {
                restArgValues = Utils.readListAsArray(restValue);
            } catch (Utils.NotAList ignored) {
                ISLISPContext r = ISLISPContext.get(this);
                return errorSignalerNode.signalWrongType(
                    restValue,
                    r.getRootModule().lookupClass(r.namedSymbol("<list>")));
            }
            argValues = new Object[restArgValues.length + arguments.length];
            for (int i = 0; i < arguments.length - 1; i++) {
                argValues[i + 1] = arguments[i].executeGeneric(frame);
            }
            System.arraycopy(restArgValues, 0, argValues, arguments.length, restArgValues.length);
        } else {
            argValues = new Object[1 + arguments.length];
            for (int i = 0; i < arguments.length; i++) {
                var argument = arguments[i];
                argValues[i + 1] = argument.executeGeneric(frame);
            }
        }
        var functionValue = fn.executeGeneric(frame);
        if (functionValue instanceof LispFunction f) {
            argValues[0] = f.closure();
        }
        return dispatchNode.executeDispatch(functionValue, argValues, true);
    }

    @Override
    public boolean hasTag(Class<? extends Tag> tag) {
        if (tag == StandardTags.CallTag.class) {
            return true;
        }
        return super.hasTag(tag);
    }
}
