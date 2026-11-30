package com.github.arvyy.islisp.nodes;

import com.github.arvyy.islisp.ISLISPContext;
import com.github.arvyy.islisp.runtime.LispClass;
import com.github.arvyy.islisp.runtime.Symbol;
import com.oracle.truffle.api.Assumption;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.CompilerDirectives.CompilationFinal;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.source.SourceSection;

/**
 * Implements `class` syntax, allows retrieving class from the class namespace as a value.
 */
public class ISLISPClassRefNode extends ISLISPExpressionNode {

    private final Symbol module;
    private final Symbol name;

    @CompilationFinal
    private LispClass clazz;

    @CompilationFinal
    private Assumption moduleValid;

    @Child
    ISLISPErrorSignalerNode errorSignalerNode;

    /**
     * Create class node.
     *
     * @param module module name whose source's this node is part of
     * @param name class name
     * @param sourceSection corresponding source section to this node
     */
    public ISLISPClassRefNode(Symbol module, Symbol name, SourceSection sourceSection) {
        super(sourceSection);
        this.module = module;
        this.name = name;
        errorSignalerNode = new ISLISPErrorSignalerNode(this);
    }

    @Override
    public Object executeGeneric(VirtualFrame frame) {
        if (clazz == null || moduleValid == null || !moduleValid.isValid()) {
            CompilerDirectives.transferToInterpreterAndInvalidate();
            var ctx = ISLISPContext.get(this);
            moduleValid = ctx.getModuleNotReloadedAssumption(module).getAssumption();
            clazz = ctx.getModule(module).lookupClass(name);
            if (clazz == null) {
                return errorSignalerNode.signalUndefinedClass(name);
            }
        }
        return clazz;
    }

}
