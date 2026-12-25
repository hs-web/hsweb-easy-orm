package org.hswebframework.ezorm.rdb.operator.dml.update;

import lombok.Getter;
import lombok.RequiredArgsConstructor;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.BatchUpdateSqlBuilder;

import java.util.LinkedHashMap;
import java.util.Map;

/** 在事件准备完成后收集可更新列，沿用普通更新的条件和执行器。 */
@Getter
@RequiredArgsConstructor
public class BatchUpdateOperator extends BuildParameterUpdateOperator {

    private final RDBTableMetadata table;
    private final RDBColumnMetadata key;
    private final Map<RDBColumnMetadata, Map<Object, Object>> columns = new LinkedHashMap<>();

    public void addRow(Object id, Map<String, Object> values) {
        values.forEach((name, value) -> {
            if (value == null) return;
            var column = table.getColumn(name).orElse(null);
            if (column == null || column.isPrimaryKey() || !column.isUpdatable()) return;
            columns.computeIfAbsent(column, ignored -> new LinkedHashMap<>()).put(id, value);
        });
    }

    @Override
    public SqlRequest getSql() {
        if (columns.isEmpty()) throw new UnsupportedOperationException("No columns are updated");
        return table.findFeatureNow(BatchUpdateSqlBuilder.ID).build(this);
    }

    @Override
    public UpdateResultOperator execute() {
        return DefaultUpdateResultOperator.of(table, this::getSql);
    }
}
