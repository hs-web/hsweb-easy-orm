package org.hswebframework.ezorm.rdb.mapping.defaults;

import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.codec.ClobValueCodec;
import org.hswebframework.ezorm.rdb.codec.NumberValueCodec;
import org.hswebframework.ezorm.rdb.events.EventListener;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.SyncSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.BatchUpdateSqlBuilder;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.sql.JDBCType;
import java.util.*;

/** 一页输入对应的持久主键，按需同时保留首轮修改前的实体。每次订阅独立创建。 */
final class BatchUpdateSnapshot {
    final RDBColumnMetadata column;
    private final RDBTableMetadata table;
    private final List<Object> ids;
    private final Object[] matches;
    private final boolean fetchRows;
    private final BatchUpdateSqlBuilder builder;
    private final int limit;
    private final Map<Object, Object> before = new LinkedHashMap<>();

    private <E> BatchUpdateSnapshot(DefaultRepository<E> repository, List<E> rows) {
        table = repository.getTable();
        var primary = table.getColumns().stream().filter(RDBColumnMetadata::isPrimaryKey).toList();
        if (primary.size() != 1) throw new IllegalArgumentException("Batch update requires one primary key");
        column = primary.get(0);
        builder = table.findFeatureNow(BatchUpdateSqlBuilder.ID);
        limit = builder.maxParameters();
        if (limit < 1) throw new IllegalArgumentException("Invalid batch parameter limit: " + limit);
        ids = rows.stream().map(row -> BatchUpdate.<E, Object>id(repository, row)).toList();
        var listener = table.findFeature(EventListener.ID).orElse(null);
        fetchRows = listener != null && listener.requiresBatchUpdateSnapshot(repository.mapping.getEntityType());
        // 监听器仍需区分未命中和同值更新，不能对不存在的目标发布修改事件。
        matches = listener == null && canUseInputKeys() ? null : new Object[ids.size()];
    }

    private boolean canUseInputKeys() {
        if (ids.size() == 1) return true;
        if (column.getDictionaryCodec() != null || column.getType() == null) return false;
        var type = column.getType().getSqlType();
        var codec = column.getValueCodec();
        if (type == JDBCType.INTEGER || type == JDBCType.BIGINT) {
            Class<?> expected = type == JDBCType.INTEGER ? Integer.class : Long.class;
            // 只信任同宽的标准整数编码，不能用 Java 类型推断自定义编码器的等值关系。
            return (codec == null || (codec.getClass() == NumberValueCodec.class
                && ((NumberValueCodec) codec).getJavaType() == expected))
                && ids.stream().allMatch(expected::isInstance);
        }
        // 默认的 VARCHAR 编码器透传 String，固定宽度或按语言排序的列不能据此省略匹配。
        return column.isExactString() && (type == JDBCType.VARCHAR || type == JDBCType.NVARCHAR)
            && (codec == null || codec == ClobValueCodec.INSTANCE) && ids.stream().allMatch(String.class::isInstance);
    }

    Object get(int index) {
        return matches == null ? ids.get(index) : matches[index];
    }

    List<Object> before(Set<Object> keys) {
        if (before.isEmpty() || !before.keySet().containsAll(keys)) return null;
        var rows = new ArrayList<Object>(keys.size());
        before.forEach((id, row) -> {
            if (keys.contains(id)) rows.add(row);
        });
        return rows;
    }

    static <E> BatchUpdateSnapshot sync(DefaultSyncRepository<E, ?> repository, List<E> page) {
        var snapshot = new BatchUpdateSnapshot(repository, page);
        if (snapshot.fetchRows) {
            for (var ids : snapshot.pages()) {
                var rows = repository.createQuery().accept(snapshot.snapshotTerm(ids)).fetch();
                snapshot.capture(repository, rows);
            }
        }
        for (var sql : snapshot.lookups()) {
            snapshot.table.findFeatureNow(SyncSqlExecutor.ID)
                .select(sql, ResultWrappers.lowerCase(ResultWrappers.mapList())).forEach(snapshot::match);
        }
        return snapshot;
    }

    static <E> Mono<BatchUpdateSnapshot> reactive(DefaultReactiveRepository<E, ?> repository, List<E> page) {
        var snapshot = new BatchUpdateSnapshot(repository, page);
        Mono<Void> load = snapshot.fetchRows
            ? Flux.fromIterable(snapshot.pages())
                .concatMap(ids -> repository.createQuery().accept(snapshot.snapshotTerm(ids)).fetch()
                    .collectList().doOnNext(rows -> snapshot.capture(repository, rows)), 1).then()
            : Mono.empty();
        return load.thenMany(Flux.defer(() -> Flux.fromIterable(snapshot.lookups())))
            .concatMap(sql -> snapshot.table.findFeatureNow(ReactiveSqlExecutor.ID)
                .select(sql, ResultWrappers.lowerCase(ResultWrappers.map())), 1)
            .doOnNext(snapshot::match)
            .then(Mono.just(snapshot));
    }

    private <E> void capture(DefaultRepository<E> repository, List<E> rows) {
        for (E row : rows) before.put(BatchUpdate.id(repository, row), row);
    }

    private Term snapshotTerm(List<?> keys) {
        return builder.snapshotTerm(column, keys);
    }

    private List<List<Object>> pages() {
        List<List<Object>> pages = new ArrayList<>();
        for (int start = 0; start < ids.size(); start += limit) {
            pages.add(ids.subList(start, Math.min(ids.size(), start + limit)));
        }
        return pages;
    }

    private List<SqlRequest> lookups() {
        if (matches == null) return List.of();
        // 所有输入在旧行中精确命中时，数据库主键的唯一性已保证映射。缺行或别名需由列本身比较。
        if (before.keySet().containsAll(ids)) {
            ids.toArray(matches);
            return List.of();
        }
        var requests = new ArrayList<SqlRequest>();
        int offset = 0;
        for (var page : pages()) {
            requests.add(builder.selectKeys(table, column, page, offset));
            offset += page.size();
        }
        return requests;
    }

    private void match(Map<String, Object> row) {
        matches[((Number) row.get("input_pos")).intValue()] = column.decode(row.get("db_key"));
    }
}
