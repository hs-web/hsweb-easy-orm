package org.hswebframework.ezorm.rdb.mapping.defaults;

import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.SyncSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.BatchUpdateSqlBuilder;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/** 主键身份由目标列决定。按页只读取主键，不能用 Java 大小写转换模拟数据库排序规则。 */
final class BatchUpdateKeys {
    final RDBColumnMetadata column;
    private final RDBTableMetadata table;
    private final Object[] matches;
    private final List<SqlRequest> lookups = new ArrayList<>();

    <E> BatchUpdateKeys(DefaultRepository<E> repository, List<E> rows) {
        table = repository.getTable();
        var primary = table.getColumns().stream().filter(RDBColumnMetadata::isPrimaryKey).toList();
        if (primary.size() != 1) throw new IllegalArgumentException("Batch update requires one primary key");
        column = primary.get(0);
        matches = new Object[rows.size()];
        var builder = table.findFeatureNow(BatchUpdateSqlBuilder.ID);
        int limit = builder.maxParameters();
        if (limit < 1) throw new IllegalArgumentException("Invalid batch parameter limit: " + limit);
        List<Object> ids = rows.stream().map(row -> BatchUpdate.<E, Object>id(repository, row)).toList();
        for (int start = 0; start < ids.size(); start += limit) {
            int end = Math.min(ids.size(), start + limit);
            lookups.add(builder.selectKeys(table, column, ids.subList(start, end), start));
        }
    }

    Object get(int index) {
        return matches[index];
    }

    BatchUpdateKeys sync() {
        for (var sql : lookups) {
            table.findFeatureNow(SyncSqlExecutor.ID)
                .select(sql, ResultWrappers.lowerCase(ResultWrappers.mapList())).forEach(this::match);
        }
        return this;
    }

    Mono<BatchUpdateKeys> reactive() {
        return Flux.fromIterable(lookups)
            .concatMap(sql -> table.findFeatureNow(ReactiveSqlExecutor.ID)
                .select(sql, ResultWrappers.lowerCase(ResultWrappers.map())), 1)
            .doOnNext(this::match)
            .then(Mono.just(this));
    }

    private void match(Map<String, Object> row) {
        matches[((Number) row.get("input_pos")).intValue()] = column.decode(row.get("db_key"));
    }
}
