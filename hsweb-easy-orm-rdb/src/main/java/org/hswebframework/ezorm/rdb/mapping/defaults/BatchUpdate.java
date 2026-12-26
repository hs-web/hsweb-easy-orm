package org.hswebframework.ezorm.rdb.mapping.defaults;

import org.hswebframework.ezorm.core.param.QueryParam;
import org.hswebframework.ezorm.rdb.events.ContextKey;
import org.hswebframework.ezorm.rdb.mapping.UpdateRow;
import org.hswebframework.ezorm.rdb.mapping.events.MappingContextKeys;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.operator.dml.update.BatchUpdateOperator;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateResultOperator;
import org.hswebframework.ezorm.rdb.utils.PropertyUtils;

import java.util.*;
import java.util.function.BiConsumer;
import java.util.function.Function;
import java.util.function.Supplier;

/**
 * 一个按主键更新的分组，共用普通 UPDATE 的条件、字段编码和映射事件。
 * 事件监听器可按旧行获取对应的可编辑赋值，不能假设数据库按请求顺序返回结果。
 */
final class BatchUpdate<E> extends DefaultUpdate<E, BatchUpdate<E>> {
    // 限制订阅和事件的逻辑批次。物理 SQL 在事件准备完成后按方言限制拆分。
    static final int MAX_ROWS = 200;

    private final BatchUpdateOperator batch;
    private final String keyProperty;
    private final List<E> inputs;
    private boolean prepared;
    private final Map<Object, Map<String, Object>> rows = new LinkedHashMap<>();

    private BatchUpdate(DefaultRepository<E> repository, RDBColumnMetadata key, List<E> inputs) {
        this(repository, new BatchUpdateOperator(repository.getTable(), key), inputs);
    }

    private BatchUpdate(DefaultRepository<E> repository, BatchUpdateOperator batch, List<E> inputs) {
        super(repository.getTable(), batch,
              repository.mapping, repository.getDefaultContextKeyValue(MappingContextKeys.instance(inputs)));
        contextKeyValues.add(ContextKey.<Function<Object, Map<String, Object>>>of(
            MappingContextKeys.BATCH_UPDATE_VALUES).value(this::valuesFor));
        this.batch = batch;
        this.inputs = inputs;
        this.keyProperty = mapping.getPropertyByColumnName(batch.getKey().getName()).orElseThrow();
    }

    @SuppressWarnings("unchecked")
    static <E, K> K id(DefaultRepository<E> repository, E entity) {
        String property = repository.mapping.getPropertyByColumnName(repository.getIdColumn()).orElseThrow();
        Object id = repository.getProperty(entity, property);
        if (id == null) throw new IllegalArgumentException("Missing primary key for update: " + property);
        return (K) id;
    }

    static <E> List<BatchUpdate<E>> groups(DefaultRepository<E> repository, List<E> page,
                                           BiConsumer<E, UpdateRow<E>> assignments) {
        var table = repository.getTable();
        var primary = table.getColumns().stream().filter(RDBColumnMetadata::isPrimaryKey).toList();
        if (primary.size() != 1) throw new IllegalArgumentException("Batch update requires one primary key");
        var key = primary.get(0);
        var batches = new ArrayList<BatchUpdate<E>>();
        var groups = new LinkedHashMap<Set<String>, BatchUpdate<E>>();
        var seen = new HashSet<>();
        for (E entity : page) {
            Object id = id(repository, entity);
            // 重复主键开启下一轮，禁止跨轮重排或合并写入。
            if (!seen.add(id)) {
                groups.clear();
                seen.clear();
                seen.add(id);
            }
            Map<String, Object> row = new LinkedHashMap<>();
            repository.mapping.getColumnPropertyMapping().forEach((column, property) -> {
                var metadata = table.getColumn(column).orElse(null);
                if (metadata == null || !metadata.isUpdatable() || metadata.isPrimaryKey()) return;
                Object value = repository.getProperty(entity, property);
                if (value != null) row.put(metadata.getName(), value);
            });
            if (assignments != null) assignments.accept(entity, new UpdateRow<>(repository.mapping, row::put));
            if (row.isEmpty()) throw new IllegalArgumentException("No columns are updated");
            var batch = groups.computeIfAbsent(row.keySet(), ignored -> {
                var group = new BatchUpdate<>(repository, key, new ArrayList<>());
                batches.add(group);
                return group;
            });
            batch.inputs.add(entity);
            batch.rows.put(id, row);
        }
        return batches;
    }

    // 读旧值和写入使用相同条件。快照后拒绝继续追加条件，防止事件范围漂移。
    private void prepareWhere() {
        if (prepared) return;
        batch.restrictTo(rows.keySet(), terms);
        terms = List.of();
        prepared = true;
    }

    @Override
    public <P extends QueryParam> P toQueryParam(Supplier<P> template) {
        prepareWhere();
        return super.toQueryParam(template);
    }

    /** 获取事件当前行的更新值。先前监听器添加的公共列适用于全部行。 */
    private Map<String, Object> valuesFor(Object row) {
        Object id = PropertyUtils.getProperty(row, keyProperty, mapping).orElseThrow();
        var values = Objects.requireNonNull(rows.get(id), "Unknown update key");
        tempInstance.forEach(values::putIfAbsent);
        return values;
    }

    UpdateResultOperator executeBatch() {
        return doExecute(() -> {
            rows.forEach((id, row) -> {
                tempInstance.forEach(row::putIfAbsent);
                batch.addRow(id, row);
            });
            prepareWhere();
            return batch.execute();
        });
    }
}
