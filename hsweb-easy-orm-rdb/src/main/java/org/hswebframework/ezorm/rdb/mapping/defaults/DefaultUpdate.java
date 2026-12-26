package org.hswebframework.ezorm.rdb.mapping.defaults;

import org.apache.commons.collections4.map.TransformedMap;
import org.hswebframework.ezorm.core.*;
import org.hswebframework.ezorm.core.param.Param;
import org.hswebframework.ezorm.core.param.QueryParam;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.core.param.UpdateParam;
import org.hswebframework.ezorm.rdb.events.ContextKeyValue;
import org.hswebframework.ezorm.rdb.events.EventListener;
import org.hswebframework.ezorm.rdb.executor.NullValue;
import org.hswebframework.ezorm.rdb.mapping.DSLUpdate;
import org.hswebframework.ezorm.rdb.mapping.EntityColumnMapping;
import org.hswebframework.ezorm.rdb.mapping.events.EventResultOperator;
import org.hswebframework.ezorm.rdb.mapping.events.MappingContextKeys;
import org.hswebframework.ezorm.rdb.mapping.events.MappingEventTypes;
import org.hswebframework.ezorm.rdb.metadata.JdbcDataType;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.dml.update.BuildParameterUpdateOperator;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateAssignments;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateOperator;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateResultOperator;
import org.hswebframework.ezorm.rdb.utils.PropertyUtils;

import java.sql.JDBCType;
import java.util.*;
import java.util.function.BiConsumer;
import java.util.function.Function;
import java.util.function.Supplier;
import java.util.function.UnaryOperator;

import static org.hswebframework.ezorm.rdb.events.ContextKeys.source;
import static org.hswebframework.ezorm.rdb.events.ContextKeys.tableMetadata;
import static org.hswebframework.ezorm.rdb.mapping.events.MappingContextKeys.*;

@SuppressWarnings("all")
public class DefaultUpdate<E, ME extends DSLUpdate<?, ?>> implements DSLUpdate<E, ME> {

    protected List<Term> terms = new ArrayList<>();
    protected Set<String> includes = new HashSet<>();
    protected Set<String> excludes = new HashSet<>();
    protected Accepter<ME, Object> accepter = this::and;

    protected RDBTableMetadata table;

    protected UpdateOperator operator;

    protected EntityColumnMapping mapping;

    // 仅保存仓储提供的固定映射信息。事件源、操作器和赋值在本次执行时绑定。
    protected Set<ContextKeyValue<?>> contextKeyValues = new HashSet<>();

    protected Map<String, Object> tempInstance = new LinkedHashMap<>();
    protected boolean hasExpressions;
    protected Map<String, Object> originalValues;
    protected E instance;
    // 仅在混用实体和逐列赋值时记录，避免执行时用实体旧值覆盖后续赋值。
    protected Set<String> explicitColumns;

    public DefaultUpdate(RDBTableMetadata table,
                         UpdateOperator operator,
                         EntityColumnMapping mapping,
                         ContextKeyValue<?>... keyValues) {
        this.table = table;
        this.operator = operator;
        this.mapping = mapping;
        Collections.addAll(contextKeyValues, keyValues);
    }

    public QueryParam toQueryParam() {
        return toQueryParam(QueryParam::new);
    }

    @Override
    public ME group() {
        QueryParam param = toQueryParam();
        param.group();
        terms = param.getTerms();
        return (ME) this;
    }

    @Override
    public <T extends QueryParam> T toQueryParam(Supplier<T> template) {
        T param = template.get();
        // 与 executeNative 绑定条件的顺序一致。底层监听器可在 DSL 条件之外继续限制实际写入范围。
        if (operator instanceof BuildParameterUpdateOperator update && !update.getParameter().getWhere().isEmpty()) {
            var filters = new ArrayList<Term>();
            update.getParameter().getWhere().forEach(term -> filters.add(term.clone()));
            terms.forEach(term -> filters.add(term.clone()));
            param.setTerms(filters);
        } else {
            param.setTerms(terms);
        }
        param.setPaging(false);
        return param;
    }

    protected boolean hasUpdateListener() {
        return table.findFeature(EventListener.ID).isPresent();
    }

    protected UpdateResultOperator doExecute() {
        return hasUpdateListener() ? executeWithEvents(this::executeNative) : executeNative(null);
    }

    protected UpdateResultOperator executeNative(Map<String, Object> editable) {
        Map<String, Object> values = editable == null ? tempInstance : editable;
        if (instance != null) {
            // 实体刷新和事件回填都只替换值，不改变已声明列的位置。
            applyColumns(instance, true, (column, value) -> {
                if (values == tempInstance || Objects.equals(values.get(column), tempInstance.get(column))) {
                    values.put(column, value);
                }
            });
        }
        if (editable != null || instance != null) {
            // 操作器重复 set 会把该列移到末尾。按原顺序一起绑定普通列与只读表达式。
            tempInstance.forEach((column, value) -> {
                if (excludes.contains(column) || value == null) return;
                Object prepared = values == tempInstance || value instanceof UpdateAssignments.Expression
                    ? value : values.get(column);
                operator.set(column, prepared == null ? value : prepared);
            });
            if (values != tempInstance) {
                values.forEach((column, value) -> {
                    if (value != null && !tempInstance.containsKey(column) && !excludes.contains(column)) {
                        operator.set(column, value);
                    }
                });
            }
        }
        for (String excluded : excludes) {
            if (tempInstance.containsKey(excluded)) operator.set(excluded, null);
        }
        return operator.where(dsl -> terms.forEach(dsl::accept)).execute();
    }

    /** Use the same lifecycle and event context for native and alternative update mutations. */
    protected UpdateResultOperator doExecute(Supplier<UpdateResultOperator> mutation) {
        return hasUpdateListener() ? executeWithEvents(ignored -> mutation.get()) : mutation.get();
    }

    private UpdateResultOperator executeWithEvents(Function<Map<String, Object>, UpdateResultOperator> mutation) {
        var keys = new ArrayList<ContextKeyValue<?>>(contextKeyValues.size() + 7);
        for (var key : contextKeyValues) keys.add(key);
        keys.add(source(this));
        keys.add(update(operator));
        keys.add(tableMetadata(table));
        if (instance != null) keys.add(MappingContextKeys.instance(instance));
        if (originalValues != null) keys.add(submittedValues.value(originalValues));

        Map<String, Object> editable;
        if (!hasExpressions && excludes.isEmpty()) {
            editable = instance == null ? tempInstance : new LinkedHashMap<>(tempInstance);
        } else {
            Map<String, UnaryOperator<Object>> rules = new LinkedHashMap<>();
            editable = new LinkedHashMap<>();
            for (var entry : tempInstance.entrySet()) {
                if (excludes.contains(entry.getKey())) continue;
                if (entry.getValue() instanceof UpdateAssignments.Expression expression) {
                    rules.put(entry.getKey(), expression);
                } else {
                    editable.put(entry.getKey(), entry.getValue());
                }
            }
            for (String column : excludes) rules.put(column, UnaryOperator.identity());
            if (!rules.isEmpty()) {
                keys.add(ContextKeyValue.of(UPDATE_EXPRESSIONS, Collections.unmodifiableMap(rules)));
            }
            if (originalValues == null) keys.add(submittedValues.value(Collections.unmodifiableMap(tempInstance)));
        }
        // 监听器按属性名或列名回填时，始终覆盖同一项。
        keys.add(updateColumnInstance(TransformedMap.transformingMap(editable, this::columnName, null)));
        return EventResultOperator.create(() -> mutation.apply(editable), UpdateResultOperator.class, table,
            MappingEventTypes.update_before, MappingEventTypes.update_after, keys.toArray(new ContextKeyValue<?>[0]));
    }

    private String columnName(String property) {
        return mapping.getColumnByName(property)
            .or(() -> mapping.getColumnByProperty(property))
            .map(RDBColumnMetadata::getName)
            .orElse(property);
    }

    private void applyColumns(E instance, boolean refresh, BiConsumer<String, Object> setter) {
        mapping.getColumnPropertyMapping().forEach((column, property) -> {
            if (!includes.isEmpty() && !includes.contains(column) && !includes.contains(property)) return;
            if (excludes.contains(column)) return;
            if (refresh && (explicitColumns != null && explicitColumns.contains(column)
                || tempInstance.get(column) instanceof UpdateAssignments.Expression)) return;
            PropertyUtils.getProperty(instance, property, mapping).ifPresent(value -> setter.accept(column, value));
        });
    }

    protected void omitColumns(String... columns) {
        Set<String> omitted = new HashSet<>();
        for (String column : columns) {
            omitted.add(column);
            mapping.getColumnByName(column).ifPresent(metadata -> {
                omitted.add(metadata.getName());
                String property = mapping.getColumnPropertyMapping().get(metadata.getName());
                if (property != null) {
                    omitted.add(property);
                }
            });
        }
        excludes.addAll(omitted);
        omitted.forEach(tempInstance::remove);
        operator.removeColumns(omitted.toArray(new String[0]));
    }


    @Override
    public ME includes(String... properties) {
        includes.addAll(Arrays.asList(properties));
        return (ME) this;
    }

    @Override
    public ME excludes(String... properties) {
        for (String property : properties) excludes.add(columnName(property));
        return (ME) this;
    }

    @Override
    public ME set(E entity) {
        this.instance = null;
        this.explicitColumns = null;
        applyColumns(entity, false, this::set);
        this.instance = entity;
        return (ME) this;
    }

    @Override
    public ME set(String column, Object value) {
        if (value != null) {
            column = columnName(column);
            if (instance != null) {
                if (explicitColumns == null) explicitColumns = new HashSet<>();
                explicitColumns.add(column);
            }
            operator.set(column, value);
            // 对齐 UpdateOperator 的最后一次显式赋值顺序。
            tempInstance.remove(column);
            tempInstance.put(column, value);
            hasExpressions |= value instanceof UpdateAssignments.Expression;
        }
        return (ME) this;
    }

    @Override
    public ME setNull(String column) {
        NullValue nullValue = table
            .getColumn(columnName(column))
            .map(columnMetadata -> NullValue.of(columnMetadata.getType()))
            .orElseGet(() -> NullValue.of(JdbcDataType.of(JDBCType.VARCHAR, String.class)));
        set(column, nullValue);
        return (ME) this;
    }

    @Override
    public NestConditional<ME> nest() {
        Term term = new Term();
        term.setType(Term.Type.and);
        terms.add(term);
        return new SimpleNestConditional<>((ME) this, term);
    }

    @Override
    public NestConditional<ME> orNest() {
        Term term = new Term();
        term.setType(Term.Type.or);
        terms.add(term);
        return new SimpleNestConditional<>((ME) this, term);
    }

    @Override
    public ME and() {
        this.accepter = this::and;
        return (ME) this;
    }

    @Override
    public ME or() {
        this.accepter = this::or;
        return (ME) this;
    }

    @Override
    public ME and(String column, String termType, Object value) {
        if (value != null) {
            Term term = new Term();
            term.setTermType(termType);
            term.setColumn(column);
            term.setValue(value);
            term.setType(Term.Type.and);
            terms.add(term);
        }
        return (ME) this;
    }

    @Override
    public ME or(String column, String termType, Object value) {
        if (value != null) {
            Term term = new Term();
            term.setTermType(termType);
            term.setColumn(column);
            term.setValue(value);
            term.setType(Term.Type.or);
            terms.add(term);
        }
        return (ME) this;
    }

    @Override
    public Accepter<ME, Object> getAccepter() {
        return accepter;
    }

    @Override
    public ME accept(Term term) {
        terms.add(term);
        return (ME) this;
    }

    @Override
    public ME accept(Param param) {
        if (param instanceof UpdateParam) {
            includes.addAll(param.getIncludes());
            excludes(param.getExcludes().toArray(new String[0]));
            set((E) ((UpdateParam<?>) param).getData());
        }
        return DSLUpdate.super.accept(param);
    }
}
