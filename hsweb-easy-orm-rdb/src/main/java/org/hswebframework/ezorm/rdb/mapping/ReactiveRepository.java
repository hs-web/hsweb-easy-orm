package org.hswebframework.ezorm.rdb.mapping;

import org.hswebframework.ezorm.core.param.QueryParam;
import org.hswebframework.ezorm.rdb.executor.TransactionIsolation;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.mapping.defaults.SaveResult;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.dml.QueryOperator;
import org.hswebframework.ezorm.rdb.operator.dml.query.LockingRead;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateOperatorParameter;
import org.reactivestreams.Publisher;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.math.BigDecimal;
import java.util.Collection;
import java.util.List;
import java.util.Map;

/**
 * 响应式仓库接口
 *
 * @param <T> 实体类型
 * @param <K> 主键类型
 * @author zhouhao
 * @since 4.0.0
 */
public interface ReactiveRepository<T, K> {

    /** 获取当前仓储绑定的表。延迟到执行时访问，以兼容动态映射和代理。 */
    default RDBTableMetadata getTableMetadata() {
        throw new UnsupportedOperationException("Repository does not expose table metadata");
    }

    /**
     * 从当前仓储所绑定的数据库读取 Unix 毫秒。每次订阅重新取时，包括同一事务内等待行锁之后。
     */
    default Mono<Long> databaseTimeMillis() {
        return Mono.defer(() -> {
            RDBTableMetadata table = getTableMetadata();
            String sql = table.getDialect().currentTimeMillisSql();
            return table.findFeatureNow(ReactiveSqlExecutor.ID)
                        .select(sql)
                        .single()
                        .map(row -> {
                            if (row.size() != 1 || !(row.values().iterator().next() instanceof Number value)) {
                                throw new IllegalStateException("Expected a single numeric database timestamp");
                            }
                            if (value instanceof Long millis) return millis;
                            if (value instanceof BigDecimal decimal) return decimal.longValueExact();
                            return new BigDecimal(value.toString()).longValueExact();
                        });
        });
    }

    /**
     * 已按资源串行写入时，检查当前事务能否用普通查询看到前一写入者的提交。
     * 返回 true 时必须使用锁定读。旧快照不能通过锁定读刷新时拒绝继续。
     */
    default Mono<Boolean> requiresLockingRead() {
        RDBTableMetadata table = getTableMetadata();
        return table.findFeatureNow(ReactiveSqlExecutor.ID).transactionIsolation()
            .defaultIfEmpty(TransactionIsolation.UNKNOWN)
            .map(LockingRead.of(table)::requiresLockingRead);
    }

    /**
     * Whether complete entity results may be shared between subscribers in an identity-only cache.
     * Repositories applying subscriber authorization, context-dependent enrichment, or dependencies
     * not covered by the caller's cache invalidation must return false.
     * This does not control database caching or a caller's explicitly scoped caches.
     *
     * @return true for context-independent entity results
     * @since 4.2.3
     */
    default boolean isResultCacheable() {
        return true;
    }

    /**
     * 创建实体类实例
     *
     * @return 实体类实例
     */
    Mono<T> newInstance();

    /**
     * 创建实体类实例
     *
     * @return 实体类实例
     */
    default T newInstanceNow() {
        return newInstance()
            .toFuture()
            .getNow(null);
    }

    /**
     * 根据异步ID查询
     *
     * @param key key
     * @return 异步查询结果
     */
    Mono<T> findById(Mono<K> key);

    /**
     * 根据异步ID查询
     *
     * @param key key
     * @return 异步查询结果
     */
    Flux<T> findById(Flux<K> key);

    /**
     * 根据ID查询
     *
     * @param key key
     * @return 异步查询结果
     */
    default Mono<T> findById(K key) {
        return findById(Mono.just(key));
    }

    /**
     * 根据多个ID查询
     *
     * @param key key
     * @return 异步查询结果
     */
    default Flux<T> findById(Collection<K> key) {
        return findById(Flux.fromIterable(key));
    }

    /**
     * 根据异步ID删除数据
     *
     * @param key ID流
     * @return 被删除数量
     */
    Mono<Integer> deleteById(Publisher<K> key);

    /**
     * 根据ID删除数据
     *
     * @param key ID
     * @return 被删除数量
     */
    default Mono<Integer> deleteById(K key) {
        return deleteById(Mono.just(key));
    }

    /**
     * 根据多个ID删除数据
     *
     * @param key ID集合
     * @return 被删除数量
     */
    default Mono<Integer> deleteById(Collection<K> key) {
        return deleteById(Flux.fromIterable(key));
    }

    /**
     * 使用数据流保存数据,如果数据不存在则新增,存在则修改
     *
     * @param data 数据流
     * @return 异步保存结果
     */
    Mono<SaveResult> save(Publisher<T> data);

    /**
     * 保存单个数据,如果数据不存在则新增,存在则修改
     *
     * @param data 数据
     * @return 异步保存结果
     */
    default Mono<SaveResult> save(T data) {
        return save(Mono.just(data));
    }

    /**
     * 保存多个数据,如果数据不存在则新增,存在则修改
     *
     * @param data 数据
     * @return 异步保存结果
     */
    default Mono<SaveResult> save(Collection<T> data) {
        return save(Flux.fromIterable(data));
    }

    /**
     * 根据ID修改数据
     *
     * @param id   ID
     * @param data 数据
     * @return 异步保存结果
     */
    default Mono<Integer> updateById(K id, T data) {
        return updateById(id, Mono.just(data));
    }

    /**
     * 根据ID修改数据
     *
     * @param id   ID
     * @param data 异步数据
     * @return 异步保存结果
     */
    Mono<Integer> updateById(K id, Mono<T> data);

    /**
     * 根据数据流新增数据
     *
     * @param data 数据流
     * @return 异步保存结果
     * @see org.hswebframework.ezorm.rdb.exception.DuplicateKeyException
     */
    Mono<Integer> insert(Publisher<T> data);

    /**
     * 新增数据
     *
     * @param data 数据
     * @return 异步新增结果
     */
    default Mono<Integer> insert(T data) {
        return insert(Mono.just(data));
    }

    /**
     * 新增多个数据
     *
     * @param data 多个数据
     * @return 异步新增结果
     */
    default Mono<Integer> insert(Collection<T> data) {
        return insert(Flux.fromIterable(data));
    }

    /**
     * 批量新增
     *
     * @param data 多个数据
     * @return 异步新增结果
     */
    default Mono<Integer> insertBatch(Collection<T> data) {
        return insertBatch(Mono.just(data));
    }

    /**
     * 执行多个批量新增
     *
     * @param data 多个批量数据流
     * @return 异步新增结果
     */
    Mono<Integer> insertBatch(Publisher<? extends Collection<T>> data);

    /**
     * DSL方式动态查询
     *
     * @return 动态查询器
     */
    ReactiveQuery<T> createQuery();

    /**
     * 在调用方事务中按候选条件、排序和上限批量更新，返回实际写入的行。
     * 每次订阅独立应用查询范围，若有分页则限于首页且不超过 limit。仓储装饰器按写权限过滤。
     * 单表操作，identity 必须包含完整主键。不触发逐行实体更新事件。
     */
    default Mono<List<Map<String, Object>>> updateReturning(QueryParam candidates, UpdateOperatorParameter mutation,
                                                            List<String> identity, List<String> returning, int limit) {
        return Mono.error(new UnsupportedOperationException("Conditional update returning unavailable"));
    }

    /**
     * DSL动态更新
     *
     * @return 更新器
     */
    ReactiveUpdate<T> createUpdate();

    /**
     * DSL动态删除
     *
     * @return 删除器
     */
    ReactiveDelete createDelete();

    /**
     * 获取原始查询操作
     *
     * @return 原始查询操作
     */
    QueryOperator nativeQuery();
}
