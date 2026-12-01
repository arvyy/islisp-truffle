package com.github.arvyy.islisp.nodes;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.nodes.ExplodeLoop;
import com.oracle.truffle.api.source.SourceSection;

/**
 * Implements `with-handler` syntax for installing condition handler.
 */
public class ISLISPWithHandlerNode extends ISLISPExpressionNode {

    @Child
    private ISLISPExpressionNode handlerFunctionExpression;

    @Children
    private ISLISPExpressionNode[] body;

    @Child
    ISLISPErrorSignalerNode errorSignalerNode;

    /**
     * Create with-handler node.
     *
     * @param handlerFunctionExpression expression that should yield handler function.
     * @param body set of expressions for the duration of which the handler will be installed
     * @param sourceSection corresponding source section to this node
     */
    public ISLISPWithHandlerNode(
        ISLISPExpressionNode handlerFunctionExpression,
        ISLISPExpressionNode[] body,
        SourceSection sourceSection
    ) {
        super(sourceSection);
        this.handlerFunctionExpression = handlerFunctionExpression;
        this.body = body;
    }

    @Override
    @ExplodeLoop
    public Object executeGeneric(VirtualFrame frame) {
        var handlerFunctionValue = handlerFunctionExpression.executeGeneric(frame);
        // TODO allow handlers to be truffle interop executable objects, not just islisp functions?
        if (handlerFunctionValue instanceof LispFunction handlerFunction)  {
            var ctx = ISLISPContext.get(this);
            ctx.pushHandler(handlerFunction);
            try {
                if (body.length == 0) {
                    return ctx.getNil();
                } else {
                    for (var i = 0; i < body.length - 1; i++) {
                        body[i].executeGeneric(frame);
                    }
                    return body[body.length - 1].executeGeneric(frame);
                }
            } finally {
                ctx.popHandler();
            }
        } else {
            ISLISPContext r = ISLISPContext.get(this);
            return errorSignalerNode.signalWrongType(
                handlerFunctionValue,
                r.getRootModule().lookupClass(r.namedSymbol("<function>")));
        }
    }
}
