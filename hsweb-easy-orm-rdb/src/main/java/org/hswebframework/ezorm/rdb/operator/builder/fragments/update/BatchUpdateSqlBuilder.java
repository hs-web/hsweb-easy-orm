package org.hswebframework.ezorm.rdb.operator.builder.fragments.update;

import org.hswebframework.ezorm.core.FeatureId;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.core.param.TermType;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.SqlBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.dml.update.BatchUpdateOperator;

import java.util.List;

/** 按主键批量更新的 SQL 方言。只更新已有行，不执行插入。 */
public interface BatchUpdateSqlBuilder extends SqlBuilder<BatchUpdateOperator> {

    FeatureId<BatchUpdateSqlBuilder> ID = FeatureId.of("batchUpdateSqlBuilder");

    /**
     * 用目标列的比较规则匹配每个输入，返回持久主键 db_key 和原始位置 input_pos。
     * 直接将参数与列比较，兼容不同排序规则。每个分支只按主键查一行。
     */
    default SqlRequest selectKeys(RDBTableMetadata table, RDBColumnMetadata key, List<?> ids, int offset) {
        var sql = new BatchSqlFragments();
        for (Object id : ids) {
            if (!sql.isEmpty()) sql.addSql("UNION ALL");
            sql.addSql("SELECT", key.getQuoteName(), "AS db_key,", String.valueOf(offset++), "AS input_pos FROM",
                       table.getFullName(), "WHERE", key.getQuoteName(), "=")
                .addValue(SqlFragments.encodeValue(key, id));
        }
        return sql.toRequest();
    }

    /** 构造快照的主键条件，仍由映射查询处理实体投影、附加条件和查询事件。 */
    default Term snapshotTerm(RDBColumnMetadata key, List<?> ids) {
        return Term.of(key.getName(), TermType.in, ids);
    }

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
