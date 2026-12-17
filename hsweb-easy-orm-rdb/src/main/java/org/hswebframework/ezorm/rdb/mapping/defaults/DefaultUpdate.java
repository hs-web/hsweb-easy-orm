package org.hswebframework.ezorm.rdb.mapping.defaults;

import org.hswebframework.ezorm.core.*;
import org.hswebframework.ezorm.core.param.Param;
import org.hswebframework.ezorm.core.param.QueryParam;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.core.param.UpdateParam;
import org.hswebframework.ezorm.rdb.events.ContextKeyValue;
import org.hswebframework.ezorm.rdb.executor.NullValue;
import org.hswebframework.ezorm.rdb.mapping.DSLUpdate;
import org.hswebframework.ezorm.rdb.mapping.EntityColumnMapping;
import org.hswebframework.ezorm.rdb.mapping.events.EventResultOperator;
import org.hswebframework.ezorm.rdb.mapping.events.MappingContextKeys;
import org.hswebframework.ezorm.rdb.mapping.events.MappingEventTypes;
import org.hswebframework.ezorm.rdb.metadata.JdbcDataType;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateAssignments;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateOperator;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateResultOperator;
import org.hswebframework.ezorm.rdb.utils.PropertyUtils;

import java.sql.JDBCType;
import java.util.*;
import java.util.function.Function;
import java.util.function.Supplier;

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

    protected Set<ContextKeyValue<?>> contextKeyValues = new HashSet<>();

    protected Map<String, Object> tempInstance = new HashMap<>();
    protected boolean hasExpressions;
    protected E instance;

    public DefaultUpdate(RDBTableMetadata table,
                         UpdateOperator operator,
                         EntityColumnMapping mapping,
                         ContextKeyValue<?>... keyValues) {
        this.table = table;
        this.operator = operator;
        this.mapping = mapping;
        contextKeyValues.add(source(this));
        contextKeyValues.add(update(operator));
        contextKeyValues.add(tableMetadata(table));
        contextKeyValues.addAll(Arrays.asList(keyValues));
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
        param.setTerms(terms);
        param.setPaging(false);
        return param;
    }

    protected UpdateResultOperator doExecute() {
        return executeWithEvents(editable -> {
            if (instance != null) applyColumns(instance, editable, true);
            editable.forEach((key, value) -> {
                String column = columnName(key);
                if (value != null && !excludes.contains(column)
                    && !(tempInstance.get(column) instanceof UpdateAssignments.Expression)) {
                    operator.set(column, value);
                }
            });
            // prepare 中也允许通过 DSL 排除列。
            for (String excluded : excludes) {
                if (tempInstance.containsKey(excluded)) operator.set(excluded, null);
            }
            return operator.where(dsl -> terms.forEach(dsl::accept)).execute();
        });
    }

    /** Use the same lifecycle and event context for native and alternative update mutations. */
    protected UpdateResultOperator doExecute(Supplier<UpdateResultOperator> mutation) {
        return executeWithEvents(ignored -> mutation.get());
    }

    private UpdateResultOperator executeWithEvents(Function<Map<String, Object>, UpdateResultOperator> mutation) {
        // 保留原始提交值。仅当可编辑值与提交值不同时，才为事件拆分有效赋值。
        Map<String, Object> editable;
        Collection<ContextKeyValue<?>> keys = contextKeyValues;
        if (!hasExpressions && excludes.isEmpty()) {
            editable = tempInstance;
        } else {
            keys = new ArrayList<>(contextKeyValues);
            editable = new LinkedHashMap<>();
            Map<String, UpdateAssignments.Expression> expressions = new LinkedHashMap<>();
            for (var entry : tempInstance.entrySet()) {
                if (excludes.contains(entry.getKey())) continue;
                if (entry.getValue() instanceof UpdateAssignments.Expression expression) {
                    expressions.put(entry.getKey(), expression);
                } else {
                    editable.put(entry.getKey(), entry.getValue());
                }
            }
            if (!expressions.isEmpty()) {
                keys.add(ContextKeyValue.of(UPDATE_EXPRESSIONS, Collections.unmodifiableMap(expressions)));
            }
            // 虚拟列拦截器已保留省略前的提交快照。
            if (keys.stream().noneMatch(key -> submittedValues.getKey().equals(key.getKey()))) {
                keys.add(submittedValues.value(Collections.unmodifiableMap(tempInstance)));
            }
        }
        var context = keys.toArray(new ContextKeyValue<?>[keys.size() + 1]);
        context[keys.size()] = updateColumnInstance(editable);
        return EventResultOperator.create(() -> mutation.apply(editable), UpdateResultOperator.class, table,
            MappingEventTypes.update_before, MappingEventTypes.update_after, context);
    }

    private String columnName(String property) {
        return mapping.getColumnByName(property)
            .or(() -> mapping.getColumnByProperty(property))
            .map(RDBColumnMetadata::getName)
            .orElse(property);
    }

    private void applyColumns(E instance, Map<String, Object> target, boolean refresh) {
        mapping.getColumnPropertyMapping().forEach((column, property) -> {
            if (!includes.isEmpty() && !includes.contains(column) && !includes.contains(property)) return;
            if (excludes.contains(column)) return;
            if (refresh && tempInstance.get(column) instanceof UpdateAssignments.Expression) return;
            PropertyUtils.getProperty(instance, property, mapping).ifPresent(value -> {
                if (refresh) target.put(column, value);
                else set(column, value);
            });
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
        contextKeyValues.add(MappingContextKeys.instance(entity));
        applyColumns(entity, tempInstance, false);
        this.instance = entity;
        return (ME) this;
    }

    @Override
    public ME set(String column, Object value) {
        if (value != null) {
            column = columnName(column);
            operator.set(column, value);
            tempInstance.put(column, value);
            hasExpressions |= value instanceof UpdateAssignments.Expression;
        }
        return (ME) this;
    }

    @Override
    public ME setNull(String column) {
        NullValue nullValue = table
            .getColumn(column)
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
