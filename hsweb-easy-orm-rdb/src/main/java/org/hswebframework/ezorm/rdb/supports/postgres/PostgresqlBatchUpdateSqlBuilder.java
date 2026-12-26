package org.hswebframework.ezorm.rdb.supports.postgres;

import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.JoinedBatchUpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.update.BatchUpdateOperator;

import java.util.List;
import java.util.Set;

public class PostgresqlBatchUpdateSqlBuilder extends JoinedBatchUpdateSqlBuilder {

    @Override
    public SqlRequest selectKeys(RDBTableMetadata table, RDBColumnMetadata key, List<?> ids, int offset) {
        return selectKeysFromValues(table, key, ids, offset);
    }

    @Override
    protected SqlRequest buildJoined(BatchUpdateOperator batch, Set<Object> ids) {
        return new BatchSqlFragments()
            .addSql("UPDATE", batch.getTable().getFullName(), "AS t SET")
            .add(assignments(batch, ""))
            .addSql("FROM").add(values(batch, ids))
            .addSql("WHERE t." + batch.getKey().getQuoteName(), "= v.k")
            .toRequest();
    }
}
