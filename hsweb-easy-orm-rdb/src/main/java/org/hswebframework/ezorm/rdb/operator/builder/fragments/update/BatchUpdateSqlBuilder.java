package org.hswebframework.ezorm.rdb.operator.builder.fragments.update;

import org.hswebframework.ezorm.core.FeatureId;
import org.hswebframework.ezorm.rdb.operator.builder.SqlBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.update.BatchUpdateOperator;

/** 按主键批量更新的 SQL 方言。只更新已有行，不执行插入。 */
public interface BatchUpdateSqlBuilder extends SqlBuilder<BatchUpdateOperator> {

    FeatureId<BatchUpdateSqlBuilder> ID = FeatureId.of("batchUpdateSqlBuilder");

    /** 每条语句的参数上限，包含监听器追加的赋值和条件。方言可按驱动限制覆盖。 */
    default int maxParameters() {
        return 1_800;
    }

    @Override
    default String getId() {
        return ID.getId();
    }

    @Override
    default String getName() {
        return "批量更新 SQL 构造器";
    }
}
