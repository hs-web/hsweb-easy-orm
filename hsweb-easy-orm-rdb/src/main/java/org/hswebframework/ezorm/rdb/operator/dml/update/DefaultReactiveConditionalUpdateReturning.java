package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.codec.ClobValueCodec;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.query.QuerySqlBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.UpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryTableBindings;
import org.hswebframework.ezorm.rdb.operator.dml.query.SelectColumn;
import org.hswebframework.ezorm.rdb.operator.dml.query.SortOrder;
import org.hswebframework.ezorm.rdb.utils.FeatureUtils;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.function.Function;
import java.util.stream.Collectors;

/**
 * 在调用方事务内按主键和原条件逐行更新。并发者可以竞争同一组候选，
 * 只有条件仍成立且更新成功的行才会返回，不对失败的批次自动重试。
 */
public class DefaultReactiveConditionalUpdateReturning implements ReactiveConditionalUpdateReturning {

    @Override
    public final Mono<List<Map<String, Object>>> execute(ConditionalUpdateReturningRequest request) {
        return Mono.defer(() -> execute(request, prepare(request),
                                        request.table().findFeatureNow(ReactiveSqlExecutor.ID)));
    }

    private static QueryOperatorParameter prepare(ConditionalUpdateReturningRequest request) {
        var table = request.table();
        var source = request.candidates();
        if ((source.getFrom() != null && !source.getFrom().equals(table.getName()))
            || !source.getJoins().isEmpty() || !source.getGroupBy().isEmpty() || !source.getHaving().isEmpty()
            || source.getPageIndex() != null && source.getPageIndex() != 0) {
            throw new IllegalArgumentException("Only a single table and the first page are supported");
        }
        Set<RDBColumnMetadata> keys = new LinkedHashSet<>();
        for (String id : request.identity()) keys.add(table.getColumnNow(id));
        var primary = table.getColumns().stream().filter(RDBColumnMetadata::isPrimaryKey).toList();
        if (primary.isEmpty() || !keys.containsAll(primary) || keys.size() != request.identity().size()) {
            throw new IllegalArgumentException("Identity must include the complete primary key without duplicates");
        }
        for (var update : request.mutation().getColumns()) {
            var column = table.getColumnNow(update.getColumn());
            if (keys.contains(column) || !column.isUpdatable() || update.getValue() == null) {
                throw new IllegalArgumentException("Invalid update column: " + update.getColumn());
            }
        }
        if (request.mutation().getColumns().isEmpty()) throw new IllegalArgumentException("No update columns");
        for (var column : request.returning()) table.getColumnNow(column);
        var query = projection(table, request.identity());
        if (source.getContext() != null && !source.getContext().isEmpty()) {
            var context = new LinkedHashMap<>(source.getContext());
            context.put(QueryOperatorParameter.STRICT_TERM_KEY, true);
            query.setContext(context);
        }
        if (source.getTableBindings() != null) {
            query.setTableBindings(query.getTableBindings().merge(source.getTableBindings()));
        }
        addConditions(request, query.getWhere());
        for (var order : source.getOrderBy()) {
            if (order.getFunction() != null) throw new IllegalArgumentException("Only column ordering is supported");
            var column = table.getColumnNow(order.getColumn());
            // 优先值只给记录分组，同组仍需按标识补序。列名和别名按同一列处理。
            if (order.getValue() == null) keys.remove(column);
            query.getOrderBy().add(order);
        }
        for (var key : keys) query.getOrderBy().add(SortOrder.asc(key.getName()));
        query.setPageIndex(0);
        query.setPageSize(request.limit());
        return query;
    }

    protected Mono<List<Map<String, Object>>> execute(ConditionalUpdateReturningRequest request,
                                                       QueryOperatorParameter candidates, ReactiveSqlExecutor sql) {
        var query = build(request.table(), candidates);
        return readCandidates(sql, query, request.limit(), row -> project(row, request.identity()))
            .flatMapMany(Flux::fromIterable)
            .concatMap(id -> updateOne(request, sql, id), 1)
            .collectList();
    }

    // 共享连接上先消费完候选，只保留标识。满批正常完成，仅在 SQL 实际越界时中断。
    static <T> Mono<List<T>> readCandidates(ReactiveSqlExecutor sql, SqlRequest query, int limit,
                                             Function<Map<String, Object>, T> key) {
        return sql.select(query, ResultWrappers.map())
                  .collect(ArrayList::new, (rows, row) -> {
                      if (rows.size() == limit) throw new IllegalStateException("Candidate limit exceeded");
                      rows.add(key.apply(row));
                  });
    }

    static QueryOperatorParameter projection(RDBTableMetadata table, List<String> columns) {
        var query = new QueryOperatorParameter();
        query.setFrom(table.getName());
        query.setTableBindings(new QueryTableBindings(Map.of(table.getName(), table)));
        query.setContext(Map.of(QueryOperatorParameter.STRICT_TERM_KEY, true));
        for (int i = 0; i < columns.size(); i++) query.getSelect().add(SelectColumn.of(columns.get(i), alias(i)));
        return query;
    }

    protected static SqlRequest build(RDBTableMetadata table, QueryOperatorParameter query) {
        return table.getSchema().findFeatureNow(QuerySqlBuilder.ID).build(query);
    }

    private static void addConditions(ConditionalUpdateReturningRequest request, List<Term> conditions) {
        // 分组后再追加主键，保证 (A OR B) AND id = ? 不会扩大更新范围。
        for (var source : List.of(request.candidates().getWhere(), request.mutation().getWhere())) {
            if (source.isEmpty()) continue;
            Term group = new Term();
            for (var term : source) group.getTerms().add(term.clone());
            conditions.add(group);
        }
    }

    static UpdateOperatorParameter mutation(ConditionalUpdateReturningRequest request) {
        var mutation = new UpdateOperatorParameter();
        mutation.getColumns().addAll(request.mutation().getColumns());
        addConditions(request, mutation.getWhere());
        return mutation;
    }

    private Mono<Map<String, Object>> updateOne(ConditionalUpdateReturningRequest request, ReactiveSqlExecutor sql,
                                                Map<String, Object> identity) {
        var mutation = mutation(request);
        identity.forEach((column, value) -> {
            if (value == null) throw new IllegalStateException("Null identity column: " + column);
            mutation.getWhere().add(Term.of(column, "eq", value));
        });
        return sql.update(request.table().findFeatureNow(UpdateSqlBuilder.ID).build(mutation))
            .flatMap(changed -> {
                if (changed == 0) return Mono.empty();
                if (changed != 1) return Mono.error(new IllegalStateException("Unexpected update count: " + changed));
                var query = projection(request.table(), request.returning());
                identity.forEach((column, value) -> query.getWhere().add(Term.of(column, "eq", value)));
                return sql.select(build(request.table(), query), ResultWrappers.map())
                          .single()
                          .flatMap(row -> returning(row, request.returning()));
            });
    }

    /** 长文本可能是依赖当前连接的流，须在事务结束前按序读取。 */
    protected static Mono<Map<String, Object>> returning(Map<String, Object> row, List<String> columns) {
        var values = project(row, columns);
        var result = Mono.just(values);
        for (var entry : values.entrySet()) {
            Object value = entry.getValue();
            if (value instanceof java.sql.Clob) {
                entry.setValue(ClobValueCodec.INSTANCE.decode(value));
            } else if (FeatureUtils.r2dbcIsAlive() && value instanceof io.r2dbc.spi.Clob text) {
                result = result.flatMap(current -> Flux.from(text.stream())
                    .collect(Collectors.joining())
                    .doOnNext(entry::setValue)
                    .thenReturn(current));
            }
        }
        return result;
    }

    protected static String alias(int index) {
        return "ezc" + index;
    }

    static Object value(Map<String, Object> row, int index) {
        String key = alias(index);
        if (!row.containsKey(key)) key = key.toUpperCase(Locale.ROOT);
        if (!row.containsKey(key)) throw new IllegalStateException("Missing result column: " + key);
        return row.get(key);
    }

    protected static Map<String, Object> project(Map<String, Object> row, List<String> columns) {
        var result = new LinkedHashMap<String, Object>();
        for (int i = 0; i < columns.size(); i++) {
            result.put(columns.get(i), value(row, i));
        }
        return result;
    }
}
