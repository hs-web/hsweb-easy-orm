package org.hswebframework.ezorm.rdb.operator.dml.update;

import java.io.Serializable;

/** 实体更新和底层更新共用的列赋值。表达式保留到 SQL 构造时再解析列和编码参数。 */
public interface UpdateAssignments<SELF> {

    SELF set(String column, Object value);

    /** 仅在数据库中当前列值为 NULL 时赋值。 */
    default SELF setIfNull(String column, Object value) {
        return set(column, value == null ? null : new IfNull(value));
    }

    /** 原子地将当前列增加指定值。 */
    default SELF increment(String column, Number delta) {
        return set(column, delta == null ? null : new Increment(delta));
    }

    record IfNull(Object value) implements Serializable { }

    record Increment(Number delta) implements Serializable { }
}
