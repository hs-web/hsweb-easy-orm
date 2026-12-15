package org.hswebframework.ezorm.rdb.supports.oracle;

import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.metadata.RDBFeatures;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;
import org.hswebframework.ezorm.rdb.operator.dml.update.LockingConditionalUpdateReturning;

/** Oracle 11g 的 ROWNUM 分页位于子查询，锁只施加在外层基表上。 */
final class OracleConditionalUpdateReturning extends LockingConditionalUpdateReturning {
    @Override
    protected SqlRequest lock(RDBTableMetadata table, QueryOperatorParameter query) {
        var selected = build(table, query);
        String key = table.getColumnNow(query.getSelect().get(0).getColumn()).getQuoteName();
        return new BatchSqlFragments()
            .addSql("select", key, "as", alias(0), "from", table.getFullName(), query.getFromAlias(),
                    "where", key, "in (select", table.getDialect().quote(alias(0), false),
                    "from (", selected.getSql(), ")) order by")
            .addParameter(selected.getParameters())
            .add(table.findFeatureNow(RDBFeatures.orderBy).createFragments(query))
            .addSql("for update skip locked")
            .toRequest();
    }
}
