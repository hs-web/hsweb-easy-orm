package org.hswebframework.ezorm.rdb.mapping.defaults;

import org.hswebframework.ezorm.rdb.events.ContextKey;
import org.hswebframework.ezorm.rdb.mapping.events.MappingContextKeys;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateResultOperator;
import org.hswebframework.ezorm.rdb.operator.dml.update.ValuesById;
import org.hswebframework.ezorm.rdb.utils.PropertyUtils;

import java.util.*;
import java.util.function.Function;

/**
 * 一个按主键更新的分组，共用普通 UPDATE 的条件、字段编码和映射事件。
 * 事件监听器可按旧行获取对应的可编辑赋值，不能假设数据库按请求顺序返回结果。
 */
final class BatchUpdate<E> extends DefaultUpdate<E, BatchUpdate<E>> {
    private static final int MAX_ROWS = 200;
    // 每行一个 IN 参数，每个赋值两个 CASE 参数。为方言和附加条件预留空间。
    private static final int PARAMETER_BUDGET = 1800;

    private final RDBColumnMetadata key;
    private final String keyProperty;
    private final Map<Object, Map<String, Object>> rows = new LinkedHashMap<>();

    private BatchUpdate(DefaultRepository<E> repository, RDBColumnMetadata key, List<E> inputs) {
        super(repository.getTable(), repository.operator.dml().update(repository.getTable()),
              repository.mapping, repository.getDefaultContextKeyValue(MappingContextKeys.instance(inputs)));
        contextKeyValues.add(ContextKey.<Function<Object, Map<String, Object>>>of(
            MappingContextKeys.BATCH_UPDATE_VALUES).value(this::valuesFor));
        this.key = key;
        this.keyProperty = mapping.getPropertyByColumnName(key.getName()).orElseThrow();
    }

    static <K, E> List<BatchUpdate<E>> groups(DefaultRepository<E> repository, Map<K, E> patches) {
        if (patches.isEmpty()) return Collections.emptyList();
        var table = repository.getTable();
        var primary = table.getColumns().stream().filter(RDBColumnMetadata::isPrimaryKey).toList();
        if (primary.size() != 1) throw new IllegalArgumentException("Batch update requires one primary key");
        var key = primary.get(0);
        Map<Set<String>, List<Map.Entry<K, E>>> groups = new LinkedHashMap<>();
        Map<Object, Map<String, Object>> values = new LinkedHashMap<>();
        for (var entry : patches.entrySet()) {
            K id = Objects.requireNonNull(entry.getKey(), "id");
            E entity = Objects.requireNonNull(entry.getValue(), "patch");
            Map<String, Object> row = new LinkedHashMap<>();
            repository.mapping.getColumnPropertyMapping().forEach((column, property) -> {
                var metadata = table.getColumn(column).orElse(null);
                if (metadata == null || !metadata.isUpdatable() || metadata.isPrimaryKey()) return;
                Object value = repository.getProperty(entity, property);
                if (value != null) row.put(metadata.getName(), value);
            });
            if (row.isEmpty()) throw new IllegalArgumentException("No columns are updated");
            values.put(id, row);
            groups.computeIfAbsent(row.keySet(), ignore -> new ArrayList<>()).add(entry);
        }
        List<BatchUpdate<E>> result = new ArrayList<>();
        groups.forEach((columns, entries) -> {
            int size = Math.min(MAX_ROWS, Math.max(1, PARAMETER_BUDGET / (2 * columns.size() + 1)));
            for (int i = 0; i < entries.size(); i += size) {
                var page = entries.subList(i, Math.min(i + size, entries.size()));
                var batch = new BatchUpdate<>(repository, key, page.stream().map(Map.Entry::getValue).toList());
                page.forEach(entry -> batch.rows.put(entry.getKey(), values.get(entry.getKey())));
                batch.in(key.getName(), new ArrayList<>(batch.rows.keySet()));
                result.add(batch);
            }
        });
        return result;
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
            Map<String, Map<Object, Object>> byColumn = new LinkedHashMap<>();
            rows.forEach((id, row) -> {
                tempInstance.forEach(row::putIfAbsent);
                row.forEach((column, value) -> {
                    if (value != null && !key.getName().equals(column)) {
                        byColumn.computeIfAbsent(column, ignore -> new LinkedHashMap<>()).put(id, value);
                    }
                });
            });
            byColumn.forEach((column, values) -> operator.set(column, new ValuesById(key, values)));
            return operator.where(dsl -> terms.forEach(dsl::accept)).execute();
        });
    }
}
