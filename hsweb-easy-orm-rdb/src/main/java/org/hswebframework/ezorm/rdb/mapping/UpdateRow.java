package org.hswebframework.ezorm.rdb.mapping;

import org.hswebframework.ezorm.core.StaticMethodReferenceColumn;
import org.hswebframework.ezorm.rdb.executor.NullValue;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateAssignments;

import java.util.function.BiConsumer;

/** 当前实体的额外赋值。只允许修改可更新的非主键列，显式赋值优先于实体值。 */
public final class UpdateRow<E> implements UpdateAssignments<UpdateRow<E>> {
    private final EntityColumnMapping mapping;
    private final BiConsumer<String, Object> setter;

    public UpdateRow(EntityColumnMapping mapping, BiConsumer<String, Object> setter) {
        this.mapping = mapping;
        this.setter = setter;
    }

    private RDBColumnMetadata column(String name) {
        return mapping.getColumnByProperty(name)
            .or(() -> mapping.getColumnByName(name))
            .filter(column -> column.isUpdatable() && !column.isPrimaryKey())
            .orElseThrow(() -> new IllegalArgumentException("Not an updatable column: " + name));
    }

    @Override
    public UpdateRow<E> set(String name, Object value) {
        if (value != null) {
            UpdateAssignments.checkBatchValue(value);
            setter.accept(column(name).getName(), value);
        }
        return this;
    }

    public UpdateRow<E> setNull(String name) {
        var column = column(name);
        setter.accept(column.getName(), NullValue.of(column.getType()));
        return this;
    }

    public UpdateRow<E> set(StaticMethodReferenceColumn<E> column, Object value) {
        return set(column.getColumn(), value);
    }

    public UpdateRow<E> setNull(StaticMethodReferenceColumn<E> column) {
        return setNull(column.getColumn());
    }

    public UpdateRow<E> increment(StaticMethodReferenceColumn<E> column, Number delta) {
        return increment(column.getColumn(), delta);
    }

    public UpdateRow<E> setIfNull(StaticMethodReferenceColumn<E> column, Object value) {
        return setIfNull(column.getColumn(), value);
    }
}
