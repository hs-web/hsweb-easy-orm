package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;

import java.util.Map;

/** 同一列按主键绑定的不同值。仅用于按主键批量更新。 */
public record ValuesById(RDBColumnMetadata key, Map<Object, Object> values) {
}
