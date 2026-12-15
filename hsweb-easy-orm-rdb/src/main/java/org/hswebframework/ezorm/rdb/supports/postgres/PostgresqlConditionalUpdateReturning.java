package org.hswebframework.ezorm.rdb.supports.postgres;

import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.DefaultUpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.update.ConditionalUpdateReturningRequest;
import org.hswebframework.ezorm.rdb.operator.dml.update.DefaultReactiveConditionalUpdateReturning;
import reactor.core.publisher.Mono;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.StringJoiner;

/** PostgreSQL 和 openGauss 行存用同一语句锁定候选并返回更新后的投影，避免在并发领取时等待已锁行。 */
public final class PostgresqlConditionalUpdateReturning extends DefaultReactiveConditionalUpdateReturning {

    @Override
    protected Mono<List<Map<String, Object>>> execute(ConditionalUpdateReturningRequest request, ReactiveSqlExecutor sql) {
        return sql.select(buildStatement(request), ResultWrappers.map())
                  .concatMap(row -> returning(row, request.returning()), 1)
                  .collectList();
    }

    private SqlRequest buildStatement(ConditionalUpdateReturningRequest request) {
        var table = request.table();
        var columns = new ArrayList<>(request.identity());
        var order = new StringJoiner(", ");
        for (var sort : request.candidates().getOrderBy()) {
            if (!columns.contains(sort.getColumn())) columns.add(sort.getColumn());
            order.add("s" + columns.indexOf(sort.getColumn()) + " " + sort.getOrder());
        }
        var join = new StringJoiner(" and ");
        for (int i = 0; i < request.identity().size(); i++) {
            join.add("t." + table.getColumnNow(columns.get(i)).getQuoteName() + " = picked." + alias(i));
            order.add("s" + i);
        }
        var selected = candidates(request, columns);
        var returned = new StringJoiner(", ");
        var projection = new StringJoiner(", ");
        for (int i = 0; i < request.returning().size(); i++) {
            returned.add("t." + table.getColumnNow(request.returning().get(i)).getQuoteName() + " as " + alias(i));
            projection.add(alias(i));
        }
        // 使用修改前的排序列，避免更新排序字段后改变已选批次的相对顺序。
        for (int i = 0; i < columns.size(); i++) returned.add("picked." + alias(i) + " as s" + i);
        return new BatchSqlFragments()
            .addSql("with picked as (", selected.getSql(), "for update skip locked ), changed as (")
            .addParameter(selected.getParameters())
            .addSql("update", table.getFullName(), "as t set")
            .add(DefaultUpdateSqlBuilder.of(table).assignments(request.mutation()))
            .addSql("from picked where", join.toString(), "returning", returned.toString(), ")")
            .addSql("select", projection.toString(), "from changed order by", order.toString())
            .toRequest();
    }
}
