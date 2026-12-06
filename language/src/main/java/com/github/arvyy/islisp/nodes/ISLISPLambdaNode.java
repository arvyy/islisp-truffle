package com.github.arvyy.islisp.nodes;

import com.github.arvyy.islisp.runtime.LispFunction;
import com.oracle.truffle.api.frame.VirtualFrame;

/**
 * Implements `lambda` anonymous function.
 */
public class ISLISPLambdaNode extends ISLISPExpressionNode {

    final ISLISPRootNode functionNode;
    final LispFunction noClosureFn;

    /**
     * Create lambda node.
     *
     * @param nnedsClosure whether or not lambda actually closes over and requires materialized frame. 
     * @param functionNode root node that acts as entry point to lambda execution.
     */
    public ISLISPLambdaNode(boolean needsClosure, ISLISPRootNode functionNode) {
        super(functionNode.getSourceSection());
        this.functionNode = functionNode;
        if (needsClosure) {
            noClosureFn = null;
        } else {
            noClosureFn = new LispFunction(functionNode.getCallTarget());
        }
    }

    @Override
    public LispFunction executeGeneric(VirtualFrame frame) {
        if (noClosureFn != null) {
            return noClosureFn;
        } else {
            return new LispFunction(frame.materialize(), functionNode.getCallTarget());
        }
    }
}
