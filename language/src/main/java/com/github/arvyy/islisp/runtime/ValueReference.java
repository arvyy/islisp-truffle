package com.github.arvyy.islisp.runtime;

import com.github.arvyy.islisp.exceptions.ISLISPError;
import com.oracle.truffle.api.source.SourceSection;

/**
 * Value box, used to be able to cache location instead of doing lookup in map every time.
 */
public class ValueReference {

    private Object value;
    private final boolean readOnly;
    private final SourceSection sourceSection;

    /**
     * @param value held value, may be `null` until initialized
     * @param readOnly if the value is readonly; allow inlining value if yes
     * @param sourceSection associated source section
     */
    public ValueReference(Object value, boolean readOnly, SourceSection sourceSection) {
        this.value = value;
        this.readOnly = readOnly;
        this.sourceSection = sourceSection;
    }

    /**
     * @return current value
     */
    public Object getValue() {
        return value;
    }

    /**
     * Set value.
     *
     * @param v value
     */
    public void setValue(Object v) {
        if (readOnly) {
            throw new ISLISPError("Attempted to set value to readonly reference", null);
        }
        value = v;
    }

    /**
     * @return true if value is read only
     */
    public boolean isReadOnly() {
        return readOnly;
    }

    /**
     * @return source section of the declaration form.
     */
    public SourceSection getSourceLocation() {
        return sourceSection;
    }

}
