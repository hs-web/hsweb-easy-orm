package org.hswebframework.ezorm.rdb.operator.builder.fragments.update;

import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.dml.update.BatchUpdateOperator;
import org.hswebframework.ezorm.rdb.operator.dml.update.BuildParameterUpdateOperator;
import org.hswebframework.ezorm.rdb.operator.dml.update.NativeSqlUpdateColumn;

/** 使用普通 UPDATE 处理 WHERE、附加赋值和稀疏的逐行变更。 */
public class DefaultBatchUpdateSqlBuilder implements BatchUpdateSqlBuilder {

    @Override
    public SqlRequest build(BatchUpdateOperator batch) {
        var update = new BuildParameterUpdateOperator();
        batch.getParameter().getWhere().forEach(update::where);
        batch.getParameter().getColumns().forEach(update::set);
        var key = batch.getKey();
        batch.getColumns().forEach((column, values) -> {
            String name = column.getQuoteName();
            var sql = new BatchSqlFragments();
            sql.addSql(name, "= CASE", key.getQuoteName());
            values.forEach((id, value) -> {
                sql.addSql("WHEN").addValue(SqlFragments.encodeValue(key, id)).addSql("THEN");
                DefaultUpdateSqlBuilder.appendValue(sql, column, value, name, null);
            });
            var request = sql.addSql("ELSE", name, "END").toRequest();
            var assignment = NativeSqlUpdateColumn.of(column.getName(), request.getSql(), request.getParameters());
            assignment.setValue(values);
            update.set(assignment);
        });
        return batch.getTable().findFeatureNow(UpdateSqlBuilder.ID).build(update.getParameter());
    }
}
