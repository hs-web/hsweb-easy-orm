package org.hswebframework.ezorm.rdb.mapping.events;

import org.hswebframework.ezorm.core.param.QueryParam;
import org.hswebframework.ezorm.rdb.events.ContextKey;
import org.hswebframework.ezorm.rdb.events.ContextKeyValue;
import org.hswebframework.ezorm.rdb.executor.wrapper.ColumnWrapperContext;
import org.hswebframework.ezorm.rdb.mapping.EntityColumnMapping;
import org.hswebframework.ezorm.rdb.mapping.ReactiveQueryResultContext;
import org.hswebframework.ezorm.rdb.operator.DMLOperator;
import org.hswebframework.ezorm.rdb.operator.dml.QueryOperator;
import org.hswebframework.ezorm.rdb.operator.dml.delete.DeleteOperator;
import org.hswebframework.ezorm.rdb.operator.dml.insert.InsertOperator;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateOperator;
import org.hswebframework.ezorm.rdb.operator.dml.upsert.UpsertOperator;

import java.util.Map;

@SuppressWarnings("all")
public interface MappingContextKeys {

    ContextKey<?> result = ContextKey.of("result");
    ContextKey repository = ContextKey.of("repository");

    ContextKey<?> instance = ContextKey.of("instance");

    ContextKey<Map<String,Object>> updateColumnInstance = ContextKey.of("updateColumnInstance");

    /** 批量更新时通过旧行获取对应赋值，类型为 {@code Function<Object, Map<String, Object>>}。 */
    String BATCH_UPDATE_VALUES = "batchUpdateValues";

    /** 批量更新的旧实体，类型为 {@code Supplier<List<Object>>}。条件改变时返回 null，按实际条件重新查询。 */
    String BATCH_UPDATE_SNAPSHOT = "batchUpdateSnapshot";

    /** 只读列的事件值计算规则，按物理列名索引。排除列保留旧值，原子列按旧值计算。 */
    String UPDATE_EXPRESSIONS = "updateExpressions";

    /** Immutable submitted update values, before virtual-column omission or lifecycle mutation. */
    ContextKey<Map<String,Object>> submittedValues = ContextKey.of("submittedValues");

    ContextKey<?> context = ContextKey.of("context");
    ContextKey<String> type = ContextKey.of("type");
    ContextKey<String> executorType = ContextKey.of("executorType");

    ContextKey<Boolean> reactive = ContextKey.of("reactive");

    ContextKey<ReactiveResultHolder> reactiveResultHolder = ContextKey.of("reactive-holder");

    /** Subscription-local query preparation and result-transformation state. */
    ContextKey<ReactiveQueryResultContext> reactiveQueryResultContext = ContextKey.of("reactive-query-result-context");


    ContextKey<DMLOperator> dml = ContextKey.of("dml");
    ContextKey<EntityColumnMapping> columnMapping = ContextKey.of("columnMapping");

    ContextKey<QueryOperator> query = ContextKey.of("query");
    ContextKey<QueryParam> queryOaram = ContextKey.of("queryParam");
    ContextKey<UpdateOperator> update = ContextKey.of("update");
    ContextKey<DeleteOperator> delete = ContextKey.of("delete");
    ContextKey<InsertOperator> insert = ContextKey.of("insert");
    ContextKey<UpsertOperator> upsert = ContextKey.of("upsert");

    ContextKey<Throwable> error = ContextKey.of("error");


    static ContextKeyValue<String> type(String val) {
        return ContextKeyValue.of(type, val);
    }

    static ContextKeyValue<String> executorType(String val) {
        return ContextKeyValue.of(executorType, val);
    }

    static <T> ContextKeyValue<DMLOperator> dml(DMLOperator operator) {
        return ContextKeyValue.of(dml, operator);
    }

    static <T> ContextKeyValue<QueryOperator> query(QueryOperator operator) {
        return ContextKeyValue.of(query, operator);
    }

    static <T> ContextKeyValue<DeleteOperator> delete(DeleteOperator operator) {
        return ContextKeyValue.of(delete, operator);
    }

    static <T> ContextKeyValue<UpdateOperator> update(UpdateOperator operator) {
        return ContextKeyValue.of(update, operator);
    }

    static <T> ContextKeyValue<InsertOperator> insert(InsertOperator operator) {
        return ContextKeyValue.of(insert, operator);
    }

    static <T> ContextKeyValue<UpsertOperator> upsert(UpsertOperator operator) {
        return ContextKeyValue.of(upsert, operator);
    }
    static <T> ContextKeyValue<Throwable> error(Throwable throwable) {
        return ContextKeyValue.of(error, throwable);
    }

    static <T> ContextKeyValue<Boolean> reactive(Boolean isReactive) {
        return ContextKeyValue.of(reactive, isReactive);
    }

    static <T> ContextKeyValue<ReactiveResultHolder> reactiveResult(ReactiveResultHolder holder) {
        return ContextKeyValue.of(reactiveResultHolder, holder);
    }

    static <T> ContextKeyValue<ColumnWrapperContext<T>> columnWrapperContext(ColumnWrapperContext<T> val) {
        return ContextKeyValue.of(context, val);
    }

    static <T> ContextKeyValue<T> instance(T val) {
        return ContextKeyValue.of(instance, val);
    }

    static <T> ContextKeyValue<EntityColumnMapping> columnMapping(EntityColumnMapping val) {
        return ContextKeyValue.of(columnMapping, val);
    }

    static <T> ContextKeyValue<Map<String,Object>> updateColumnInstance(Map<String,Object> val) {

        return ContextKeyValue.of(updateColumnInstance, val);
    }

    static <T> ContextKeyValue<T> result(T val) {
        return ContextKeyValue.of(result, val);
    }


}
