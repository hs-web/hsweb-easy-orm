package org.hswebframework.ezorm.rdb.supports.oracle;

import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.dml.update.ConditionalUpdateReturningRequest;
import org.hswebframework.ezorm.rdb.operator.dml.update.LockingConditionalUpdateReturning;

import java.util.StringJoiner;

/** Oracle 11g 的 ROWNUM 分页位于子查询，锁只施加在外层基表上。 */
final class OracleConditionalUpdateReturning extends LockingConditionalUpdateReturning {
    @Override
    protected SqlRequest lock(ConditionalUpdateReturningRequest request, SqlRequest selected) {
        var table = request.table();
        var key = table.getColumnNow(request.identity().get(0));
        String name = key.getQuoteName();
        var order = new StringJoiner(", ");
        boolean orderedByKey = false;
        for (var sort : request.candidates().getOrderBy()) {
            var column = table.getColumnNow(sort.getColumn());
            order.add(column.getQuoteName() + " " + sort.getOrder());
            orderedByKey |= column == key;
        }
        if (!orderedByKey) order.add(name);
        return new BatchSqlFragments()
            .addSql("select", name, "as", alias(0), "from", table.getFullName(),
                    "where", name, "in (select", table.getDialect().quote(alias(0), false),
                    "from (", selected.getSql(), ")) order by", order.toString(), "for update skip locked")
            .addParameter(selected.getParameters())
            .toRequest();
    }
}
