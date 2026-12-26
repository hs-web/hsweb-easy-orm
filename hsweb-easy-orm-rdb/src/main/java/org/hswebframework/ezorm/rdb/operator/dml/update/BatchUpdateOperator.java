package org.hswebframework.ezorm.rdb.operator.dml.update;

import lombok.Getter;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.core.param.TermType;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import lombok.RequiredArgsConstructor;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.BatchUpdateSqlBuilder;

import java.util.*;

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
            UpdateAssignments.checkBatchValue(value);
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

    /** 保留独立的主键范围，拆批时不得改写调用方提供的过滤条件。 */
    public void restrictTo(Collection<?> ids, List<Term> conditions) {
        var filters = new ArrayList<>(getParameter().getWhere());
        filters.addAll(conditions);
        var keys = Term.of(key.getName(), TermType.in, List.copyOf(ids));
        if (filters.isEmpty()) {
            getParameter().setWhere(List.of(keys));
        } else {
            Term group = new Term();
            group.setTerms(filters);
            getParameter().setWhere(List.of(keys, group));
        }
    }

    private BatchUpdateOperator slice(List<?> ids) {
        var part = new BatchUpdateOperator(table, key);
        var where = new ArrayList<>(getParameter().getWhere());
        where.set(0, Term.of(key.getName(), TermType.in, ids));
        part.getParameter().setWhere(where);
        part.getParameter().getColumns().addAll(getParameter().getColumns());
        columns.forEach((column, values) -> {
            Map<Object, Object> selected = new LinkedHashMap<>();
            for (Object id : ids) {
                if (values.containsKey(id)) selected.put(id, values.get(id));
            }
            if (!selected.isEmpty()) part.columns.put(column, selected);
        });
        return part;
    }

    private void collectSql(List<SqlRequest> requests, int limit) {
        var request = getSql();
        if (request.getParameters().length <= limit) {
            requests.add(request);
            return;
        }
        var where = getParameter().getWhere();
        if (where.isEmpty() || !TermType.in.equals(where.get(0).getTermType())
            || !key.getName().equals(where.get(0).getColumn())
            || !(where.get(0).getValue() instanceof List<?> ids) || ids.size() < 2) {
            throw new IllegalArgumentException("Batch update exceeds parameter limit: " + limit);
        }
        int middle = ids.size() / 2;
        slice(ids.subList(0, middle)).collectSql(requests, limit);
        slice(ids.subList(middle, ids.size())).collectSql(requests, limit);
    }

    @Override
    public UpdateResultOperator execute() {
        // Prepare 完成后按最终 SQL 实际绑定参数拆分。每个逻辑批次只触发一次映射事件。
        List<SqlRequest> requests = new ArrayList<>();
        collectSql(requests, table.findFeatureNow(BatchUpdateSqlBuilder.ID).maxParameters());
        if (requests.size() == 1) return DefaultUpdateResultOperator.of(table, () -> requests.get(0));
        return new UpdateResultOperator() {
            @Override
            public Integer sync() {
                int count = 0;
                for (var request : requests) {
                    count = Math.addExact(count, DefaultUpdateResultOperator.of(table, () -> request).sync());
                }
                return count;
            }

            @Override
            public Mono<Integer> reactive() {
                return Flux.fromIterable(requests)
                    .concatMap(request -> DefaultUpdateResultOperator.of(table, () -> request).reactive(), 1)
                    .reduce(0, Math::addExact);
            }
        };
    }
}
