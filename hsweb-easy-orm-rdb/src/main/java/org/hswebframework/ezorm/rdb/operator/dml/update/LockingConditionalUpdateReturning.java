package org.hswebframework.ezorm.rdb.operator.dml.update;

import com.google.common.collect.Lists;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.UpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** 调用方事务中一次锁定候选，再按原顺序分批更新和回读。 */
public class LockingConditionalUpdateReturning extends DefaultReactiveConditionalUpdateReturning {

    // Oracle 11g 一个 IN 列表最多 1000 项。只限制每次绑定的标识数，不限制候选数。
    private static final int BATCH_SIZE = 1000;

    @Override
    protected Mono<List<Map<String, Object>>> execute(ConditionalUpdateReturningRequest request,
                                                       QueryOperatorParameter candidates, ReactiveSqlExecutor sql) {
        // 复合标识不能拆成独立的 IN，数组不能按对象引用匹配两次查询结果。
        String id = request.identity().get(0);
        var keyType = request.table().getColumnNow(id).getJavaType();
        if (request.identity().size() != 1 || keyType != null && keyType.isArray()) {
            return super.execute(request, candidates, sql);
        }
        var locked = lock(request.table(), candidates);
        return readCandidates(sql, locked, request.limit(), row -> value(row, 0)).flatMap(ids -> {
            if (ids.isEmpty()) return Mono.just(List.of());
            if (ids.size() <= BATCH_SIZE) return updateBatch(request, sql, id, ids);
            return Flux.fromIterable(Lists.partition(ids, BATCH_SIZE))
                       .concatMap(batch -> updateBatch(request, sql, id, batch), 1)
                       .collect(() -> new ArrayList<>(ids.size()), List::addAll);
        });
    }

    protected SqlRequest lock(RDBTableMetadata table, QueryOperatorParameter query) {
        var selected = build(table, query);
        return new BatchSqlFragments()
            .addSql(selected.getSql(), "for update")
            .addParameter(selected.getParameters())
            .toRequest();
    }

    private Mono<List<Map<String, Object>>> updateBatch(ConditionalUpdateReturningRequest request,
                                                         ReactiveSqlExecutor sql, String id, List<Object> ids) {
        var mutation = mutation(request);
        mutation.getWhere().add(Term.of(id, "in", ids));
        var update = request.table().findFeatureNow(UpdateSqlBuilder.ID).build(mutation);
        return sql.update(update).defaultIfEmpty(0).flatMap(count -> {
            if (count != ids.size()) {
                return Mono.error(new IllegalStateException("Locked row count differs from update count: " + count));
            }
            return readBack(request, sql, id, ids);
        });
    }

    private Mono<List<Map<String, Object>>> readBack(ConditionalUpdateReturningRequest request,
                                                      ReactiveSqlExecutor sql, String id, List<Object> ids) {
        var columns = new ArrayList<>(request.returning());
        boolean hidden = !columns.contains(id);
        if (hidden) columns.add(id);
        var query = projection(request.table(), columns);
        query.getWhere().add(Term.of(id, "in", ids));
        var ordered = new LinkedHashMap<Object, Map<String, Object>>();
        for (Object key : ids) ordered.put(key, null);
        return sql.select(build(request.table(), query), ResultWrappers.map())
                  .concatMap(row -> returning(row, columns), 1)
                  .collect(() -> ordered, (results, row) -> {
                      Object key = hidden ? row.remove(id) : row.get(id);
                      if (!results.containsKey(key) || results.put(key, row) != null) {
                          throw new IllegalStateException("Unexpected row in update results");
                      }
                  })
                  .map(results -> {
                      if (results.size() != ids.size() || results.containsValue(null)) {
                          throw new IllegalStateException("Missing locked row in update results");
                      }
                      return List.copyOf(results.values());
                  });
    }
}
