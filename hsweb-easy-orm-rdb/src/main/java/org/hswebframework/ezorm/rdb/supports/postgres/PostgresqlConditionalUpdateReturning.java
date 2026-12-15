package org.hswebframework.ezorm.rdb.supports.postgres;

import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.DefaultUpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;
import org.hswebframework.ezorm.rdb.operator.dml.query.SelectColumn;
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
    protected Mono<List<Map<String, Object>>> execute(ConditionalUpdateReturningRequest request,
                                                       QueryOperatorParameter candidates, ReactiveSqlExecutor sql) {
        return sql.select(buildStatement(request, candidates), ResultWrappers.map())
                  .concatMap(row -> returning(row, request.returning()), 1)
                  .collectList();
    }

    private SqlRequest buildStatement(ConditionalUpdateReturningRequest request, QueryOperatorParameter query) {
        var table = request.table();
        var columns = new ArrayList<RDBColumnMetadata>();
        var join = new StringJoiner(" and ");
        for (String id : request.identity()) {
            var key = table.getColumnNow(id);
            join.add("t." + key.getQuoteName() + " = picked." + alias(columns.size()));
            columns.add(key);
        }
        // 在修改前的投影上重新排序，复用原排序器的优先值和 NULLS 语义。
        for (var sort : query.getOrderBy()) {
            var column = table.getColumnNow(sort.getColumn());
            if (!columns.contains(column)) {
                query.getSelect().add(SelectColumn.of(column.getName(), alias(columns.size())));
                columns.add(column);
            }
        }
        var order = new PostgresqlSortOrderFragmentBuilder(table) {
            @Override
            protected String columnName(QueryOperatorParameter parameter, RDBColumnMetadata column) {
                return "s" + columns.indexOf(column);
            }
        }.createFragments(query);
        var selected = build(table, query);
        var returned = new StringJoiner(", ");
        var projection = new StringJoiner(", ");
        for (int i = 0; i < request.returning().size(); i++) {
            returned.add("t." + table.getColumnNow(request.returning().get(i)).getQuoteName() + " as " + alias(i));
            projection.add(alias(i));
        }
        for (int i = 0; i < columns.size(); i++) returned.add("picked." + alias(i) + " as s" + i);
        return new BatchSqlFragments()
            .addSql("with picked as (", selected.getSql(), "for update skip locked ), changed as (")
            .addParameter(selected.getParameters())
            .addSql("update", table.getFullName(), "as t set")
            .add(DefaultUpdateSqlBuilder.of(table).assignments(request.mutation()))
            .addSql("from picked where", join.toString(), "returning", returned.toString(), ")")
            .addSql("select", projection.toString(), "from changed order by").add(order)
            .toRequest();
    }
}
