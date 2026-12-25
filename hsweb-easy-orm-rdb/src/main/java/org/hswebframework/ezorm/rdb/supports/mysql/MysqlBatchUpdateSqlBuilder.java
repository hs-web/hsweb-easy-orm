package org.hswebframework.ezorm.rdb.supports.mysql;

import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.JoinedBatchUpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.update.BatchUpdateOperator;

import java.util.Set;

/** 使用派生表连接，兼容 MySQL 5.7 和 8。 */
public class MysqlBatchUpdateSqlBuilder extends JoinedBatchUpdateSqlBuilder {

    @Override
    protected SqlRequest buildJoined(BatchUpdateOperator batch, Set<Object> ids) {
        var columns = batch.getColumns();
        var sql = new BatchSqlFragments().addSql("UPDATE", batch.getTable().getFullName(), "AS t JOIN (");
        boolean first = true;
        for (var id : ids) {
            if (!first) sql.addSql("UNION ALL");
            sql.addSql("SELECT").addValue(SqlFragments.encodeValue(batch.getKey(), id));
            if (first) sql.addSql("AS k");
            int index = 0;
            for (var entry : columns.entrySet()) {
                sql.add(SqlFragments.COMMA)
                   .addValue(SqlFragments.encodeValue(entry.getKey(), entry.getValue().get(id)));
                if (first) sql.addSql("AS c" + index++);
            }
            first = false;
        }
        sql.addSql(") AS v ON t." + batch.getKey().getQuoteName(), "= v.k SET");
        return sql.add(assignments(batch, "t.")).toRequest();
    }
}
