package com.github.arvyy.islisp.runtime;

import com.github.arvyy.islisp.runtime.GenericDispatchTree.ApplicableMethod;
import com.oracle.truffle.api.CallTarget;

/**
 * Specifies active applicable methods for specific invocation of a generic method.
 *
 * @param primaryMethods
 * @param aroundMethods
 * @param beforeMethods
 * @param afterMethods
 */
public record GenericMethodApplicableMethods(
        ArraySlice<ApplicableMethod> primaryMethods,
        ArraySlice<ApplicableMethod> aroundMethods,
        ArraySlice<ApplicableMethod> beforeMethods,
        ArraySlice<ApplicableMethod> afterMethods
) {
}
