package org.hswebframework.ezorm.rdb.supports.mysql;

import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.EmptySqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.JoinedBatchUpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.update.BatchUpdateOperator;

import java.util.Set;

/** 使用派生表连接，兼容 MySQL 5.7 和 8。 */
public class MysqlBatchUpdateSqlBuilder extends JoinedBatchUpdateSqlBuilder {

    @Override
    protected SqlRequest buildJoined(BatchUpdateOperator batch, Set<Object> ids) {
        return new BatchSqlFragments()
            .addSql("UPDATE", batch.getTable().getFullName(), "AS t JOIN (")
            .add(unionAll(batch, ids, EmptySqlFragments.INSTANCE))
            .addSql(") AS v ON t." + batch.getKey().getQuoteName(), "= v.k SET")
            .add(assignments(batch, "t."))
            .toRequest();
    }
}
