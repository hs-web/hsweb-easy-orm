package org.hswebframework.ezorm.rdb.supports.mssql;

import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.core.param.TermType;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.JoinedBatchUpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.update.BatchUpdateOperator;

import java.util.List;
import java.util.Set;

public class SqlServerBatchUpdateSqlBuilder extends JoinedBatchUpdateSqlBuilder {

    @Override
    public Term snapshotTerm(RDBColumnMetadata key, List<?> ids) {
        if (ids.size() <= 1) return super.snapshotTerm(key, ids);
        return Term.of(key.getName(), TermType.in, ids, SqlServerInTermFragmentBuilder.OPTION_VALUES);
    }

    @Override
    public SqlRequest selectKeys(RDBTableMetadata table, RDBColumnMetadata key, List<?> ids, int offset) {
        return selectKeysFromValues(table, key, ids, offset);
    }

    @Override
    protected SqlRequest buildJoined(BatchUpdateOperator batch, Set<Object> ids) {
        return new BatchSqlFragments()
            .addSql("UPDATE t SET").add(assignments(batch, ""))
            .addSql("FROM", batch.getTable().getFullName(), "AS t JOIN").add(values(batch, ids))
            .addSql("ON t." + batch.getKey().getQuoteName(), "= v.k")
            .toRequest();
    }
}
