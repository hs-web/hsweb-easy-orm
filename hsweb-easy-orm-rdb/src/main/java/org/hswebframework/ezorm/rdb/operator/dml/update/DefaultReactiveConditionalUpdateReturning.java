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
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * 在调用方事务内按主键和原条件逐行更新。并发者可以竞争同一组候选，
 * 只有条件仍成立且更新成功的行才会返回，不对失败的批次自动重试。
 */
public class DefaultReactiveConditionalUpdateReturning implements ReactiveConditionalUpdateReturning {

    @Override
    public final Mono<List<Map<String, Object>>> execute(ConditionalUpdateReturningRequest request) {
        return Mono.defer(() -> {
            validate(request);
            return execute(request, request.table().findFeatureNow(ReactiveSqlExecutor.ID));
        });
    }

    private static void validate(ConditionalUpdateReturningRequest request) {
        var table = request.table();
        var source = request.candidates();
        if ((source.getFrom() != null && !source.getFrom().equals(table.getName()))
            || !source.getJoins().isEmpty() || !source.getGroupBy().isEmpty() || !source.getHaving().isEmpty()
            || source.getPageIndex() != null && source.getPageIndex() != 0) {
            throw new IllegalArgumentException("Only a single table and the first page are supported");
        }
        Set<RDBColumnMetadata> keys = new HashSet<>();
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
        for (var order : source.getOrderBy()) {
            if (order.getFunction() != null) throw new IllegalArgumentException("Only column ordering is supported");
            table.getColumnNow(order.getColumn());
        }
    }

    protected Mono<List<Map<String, Object>>> execute(ConditionalUpdateReturningRequest request,
                                                       ReactiveSqlExecutor sql) {
        var query = candidates(request, request.identity());
        // 共享事务连接上必须先读完前一条语句，结果集大小由 SQL 分页和请求上限共同约束。
        return readCandidates(sql, query, request.limit())
            .flatMapMany(Flux::fromIterable)
            .concatMap(row -> updateOne(request, sql, project(row, request.identity())), 1)
            .collectList();
    }

    static Mono<List<Map<String, Object>>> readCandidates(ReactiveSqlExecutor sql, SqlRequest query, int limit) {
        // SQL 已分页。多留一个位置以接收正常完成信号，避免满批时取消连接上的结果集。
        return sql.select(query, ResultWrappers.map())
                  .take((long) limit + 1)
                  .collectList()
                  .map(rows -> {
                      if (rows.size() > limit) throw new IllegalStateException("Candidate limit exceeded");
                      return rows;
                  });
    }

    protected static SqlRequest candidates(ConditionalUpdateReturningRequest request, List<String> columns) {
        var query = projection(request.table(), columns);
        query.getWhere().addAll(conditions(request));
        query.getOrderBy().addAll(request.candidates().getOrderBy());
        for (String id : request.identity()) {
            if (query.getOrderBy().stream().noneMatch(order -> order.getColumn().equals(id))) {
                query.getOrderBy().add(SortOrder.asc(id));
            }
        }
        query.setPageIndex(0);
        query.setPageSize(request.limit());
        return build(request.table(), query);
    }

    static QueryOperatorParameter projection(RDBTableMetadata table, List<String> columns) {
        var query = new QueryOperatorParameter();
        query.setFrom(table.getName());
        query.setTableBindings(new QueryTableBindings(Map.of(table.getName(), table)));
        query.setContext(Map.of(QueryOperatorParameter.STRICT_TERM_KEY, true));
        for (int i = 0; i < columns.size(); i++) query.getSelect().add(SelectColumn.of(columns.get(i), alias(i)));
        return query;
    }

    static SqlRequest build(RDBTableMetadata table, QueryOperatorParameter query) {
        return table.getSchema().findFeatureNow(QuerySqlBuilder.ID).build(query);
    }

    static List<Term> conditions(ConditionalUpdateReturningRequest request) {
        var conditions = new ArrayList<Term>();
        // 分组后再追加主键，保证 (A OR B) AND id = ? 不会扩大更新范围。
        for (var source : List.of(request.candidates().getWhere(), request.mutation().getWhere())) {
            if (source.isEmpty()) continue;
            Term group = new Term();
            for (var term : source) group.getTerms().add(term.clone());
            conditions.add(group);
        }
        return conditions;
    }

    private Mono<Map<String, Object>> updateOne(ConditionalUpdateReturningRequest request, ReactiveSqlExecutor sql,
                                                Map<String, Object> identity) {
        var mutation = new UpdateOperatorParameter();
        mutation.getColumns().addAll(request.mutation().getColumns());
        mutation.getWhere().addAll(conditions(request));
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
