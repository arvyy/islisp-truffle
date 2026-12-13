package com.github.arvyy.islisp.runtime;

import com.github.arvyy.islisp.parser.ParsingException;
import com.oracle.truffle.api.CallTarget;
import com.oracle.truffle.api.CompilerAsserts;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.CompilerDirectives.CompilationFinal;
import com.oracle.truffle.api.CompilerDirectives.TruffleBoundary;
import com.oracle.truffle.api.nodes.ExplodeLoop;
import com.oracle.truffle.api.nodes.Node;

import java.util.Objects;

/**
 * A tree of all generic function's method instances for specific type (primary, before, after, around).
 * For each generic parameter, it has as many branches as there are different classes
 * used for said parameter in declared methods, with each branch leading to examination of following generic parameter.
 * The methods are automatically sorted by specificity. Given a set of argument types, returned applicable methods' set
 * is sorted from most specific to least specific.
 */
public class GenericDispatchTree {

    public static record ApplicableMethod(CallTarget callTarget, boolean usesNextMethod) {}

    @CompilationFinal
    private int size;

    @CompilationFinal
    private ApplicableMethod method;

    @CompilationFinal
    private LispClass clazz;

    @CompilationFinal(dimensions = 1)
    private GenericDispatchTree children[];

    /**
     * Create generic dispatch tree.
     */
    public GenericDispatchTree() {
        size = 0;
        method = null;
        clazz = null;
        children = new GenericDispatchTree[0];
    }

    /**
     * Add new method entry.
     *
     * @param argTypes array of parameter types for the signature
     * @param pCallTarget implementation
     * @param node relevant node to signal error from
     */
    @TruffleBoundary
    public void addMethod(ArraySlice<LispClass> argTypes, CallTarget pCallTarget, boolean pUsesNextMethod, Node node) {
        CompilerDirectives.transferToInterpreterAndInvalidate();
        Objects.requireNonNull(pCallTarget);
        size++;
        if (argTypes.size() == 0) {
            if (method != null) {
                throw new ParsingException(node.getSourceSection(), "Duplicate generic implementation");
            }
            method = new ApplicableMethod(pCallTarget, pUsesNextMethod);
        } else {
            var index = -1;
            var nextArg = argTypes.get(0);
            for (int i = 0; i < children.length; i++) {
                if (children[i].clazz == nextArg) {
                    index = i;
                    break;
                }
            }
            if (index != -1) {
                children[index].addMethod(argTypes.drop(1), pCallTarget, pUsesNextMethod, node);
            } else {
                var newNode = new GenericDispatchTree();
                newNode.clazz = nextArg;
                newNode.addMethod(argTypes.drop(1), pCallTarget, pUsesNextMethod, node);
                int insertionIndex = findInsertionPoint(newNode.clazz);
                var newChildren = new GenericDispatchTree[children.length + 1];
                System.arraycopy(children, 0, newChildren, 0, insertionIndex);
                System.arraycopy(children, insertionIndex, newChildren, insertionIndex + 1, children.length - insertionIndex);
                newChildren[insertionIndex] = newNode;
                children = newChildren;
            }
        }
    }

    int findInsertionPoint(LispClass clazz) {
        int index = children.length;
        for (int i = 0; i < children.length; i++) {
            if (isSubclassOf(clazz, children[i].clazz)) {
                index = i;
                break;
            }
        }
        return index;
    }

    @ExplodeLoop
    private boolean isSubclassOf(LispClass cls1, LispClass cls2) {
        Objects.requireNonNull(cls1);
        Objects.requireNonNull(cls2);
        CompilerAsserts.partialEvaluationConstant(cls1);
        CompilerAsserts.partialEvaluationConstant(cls1.getParents());
        CompilerAsserts.partialEvaluationConstant(cls2);
        if (cls1 == cls2) {
            return true;
        }
        for (var i = 0; i < cls1.getParents().length; i++) {
            var p = cls1.getParents()[i];
            if (isSubclassOf(p, cls2)) {
                return true;
            }
        }
        return false;
    }

    /**
     * @return count of the tree entries
     */
    public int size() {
        return  size;
    }

    /**
     * Find applicable methods for given type invocation.
     *
     * @param argTypes types for which found methods must be compatible with
     * @return array of applicable call targets
     */
    public ArraySlice<ApplicableMethod> getApplicableMethods(LispClass[] argTypes) {
        var result = new ApplicableMethod[size];
        var usedSize = collectApplicatableMethods(new ArraySlice<>(argTypes), result, 0);
        return new ArraySlice<>(result, 0, usedSize);
    }

    @ExplodeLoop
    int collectApplicatableMethods(ArraySlice<LispClass> argTypes, ApplicableMethod[] result, int resultIndex) {
        if (argTypes.size() == 0) {
            result[resultIndex] = method;
            return resultIndex + 1;
        }
        var nextArg = argTypes.get(0);
        int index = resultIndex;
        for (var i = 0; i < children.length; i++) {
            var child = children[i];
            if (isSubclassOf(nextArg, child.clazz)) {
                index = child.collectApplicatableMethods(argTypes.drop(1), result, index);
            }
        }
        return index;
    }

}
