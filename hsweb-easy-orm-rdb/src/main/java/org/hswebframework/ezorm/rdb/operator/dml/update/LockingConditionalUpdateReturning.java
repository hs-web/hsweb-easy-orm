package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.UpdateSqlBuilder;
import reactor.core.publisher.Mono;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * 适用于支持锁定读取、不能直接返回多行更新结果的数据库。
 * 三条语句必须使用调用方的同一个事务。锁定后只按原标识回读，排序列可以被修改。
 */
public class LockingConditionalUpdateReturning extends DefaultReactiveConditionalUpdateReturning {

    @Override
    protected Mono<List<Map<String, Object>>> execute(ConditionalUpdateReturningRequest request,
                                                       ReactiveSqlExecutor sql) {
        // 复合标识不能拆成独立的 IN，数组不能按对象引用匹配两次查询结果。
        var keyType = request.table().getColumnNow(request.identity().get(0)).getJavaType();
        if (request.identity().size() != 1 || request.limit() > 1000 || keyType != null && keyType.isArray()) {
            return super.execute(request, sql);
        }
        var query = lock(request, candidates(request, request.identity()));
        return readCandidates(sql, query, request.limit()).flatMap(rows -> {
            if (rows.isEmpty()) return Mono.just(List.of());
            var ids = rows.stream().map(row -> value(row, 0)).toList();
            var id = request.identity().get(0);
            var mutation = new UpdateOperatorParameter();
            mutation.getColumns().addAll(request.mutation().getColumns());
            mutation.getWhere().addAll(conditions(request));
            mutation.getWhere().add(Term.of(id, "in", ids));
            var update = request.table().findFeatureNow(UpdateSqlBuilder.ID).build(mutation);
            return sql.update(update).flatMap(count -> {
                // 无法从部分命中数判断成功的标识。交由调用方回滚，不能重发或返回整批。
                if (count != ids.size()) {
                    return Mono.error(new IllegalStateException("Locked row count differs from update count: " + count));
                }
                return readBack(request, sql, id, ids);
            });
        });
    }

    protected SqlRequest lock(ConditionalUpdateReturningRequest request, SqlRequest selected) {
        return new BatchSqlFragments()
            .addSql(selected.getSql(), "for update")
            .addParameter(selected.getParameters())
            .toRequest();
    }

    private Mono<List<Map<String, Object>>> readBack(ConditionalUpdateReturningRequest request,
                                                      ReactiveSqlExecutor sql, String id, List<Object> ids) {
        var columns = new ArrayList<>(request.returning());
        if (!columns.contains(id)) columns.add(id);
        int index = columns.indexOf(id);
        var query = projection(request.table(), columns);
        query.getWhere().add(Term.of(id, "in", ids));
        var ordered = new LinkedHashMap<Object, Map<String, Object>>();
        for (Object key : ids) ordered.put(key, null);
        return sql.select(build(request.table(), query), ResultWrappers.map())
                  .concatMap(row -> {
                      Object key = value(row, index);
                      return returning(row, request.returning()).doOnNext(result -> ordered.replace(key, result));
                  }, 1)
                  .then(Mono.fromSupplier(() -> {
                      if (ordered.size() != ids.size() || ordered.containsValue(null)) {
                          throw new IllegalStateException("Missing locked row in update results");
                      }
                      return List.copyOf(ordered.values());
                  }));
    }
}
