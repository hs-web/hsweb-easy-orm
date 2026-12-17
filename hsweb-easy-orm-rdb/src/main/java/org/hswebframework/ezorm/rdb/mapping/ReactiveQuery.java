package org.hswebframework.ezorm.rdb.mapping;

import org.hswebframework.ezorm.rdb.operator.dml.QueryOperator;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateOperatorParameter;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.util.List;
import java.util.Map;
import java.util.function.Function;

/**
 * 响应式动态查询接口
 *
 * @param <T> 实体类类型
 * @author zhouhao
 */
public interface ReactiveQuery<T> extends DSLQuery<ReactiveQuery<T>> {

    /**
     * 执行查询并获取返回数据流,如果未查询到结果将返回{@link Flux#empty()}
     *
     * @return 查询结果流
     */
    Flux<T> fetch();

    /**
     * 按本次订阅的查询条件执行单结果聚合。异步过滤完成后，回调可构造参数化子查询或执行聚合。
     * 与计数一样，不沿用实体投影、排序、分页或结果增强。请在回调内完成组合，不要复用操作器。
     */
    default <R> Mono<R> aggregate(Function<QueryOperator, Mono<R>> action) {
        return Mono.error(new UnsupportedOperationException("Aggregate queries unavailable"));
    }

    /**
     * 在调用方事务中，先应用查询范围，再按排序和上限更新候选行，返回实际更新的行。
     * 单表操作，identity 必须包含完整主键。沿用条件批量更新能力，不触发逐行实体更新事件。
     */
    default Mono<List<Map<String, Object>>> updateReturning(UpdateOperatorParameter mutation, List<String> identity,
                                                            List<String> returning, int limit) {
        return Mono.error(new UnsupportedOperationException("Conditional update returning unavailable"));
    }

    /**
     * 执行count查询,并返回count查询结果.
     *
     * @return count结果
     */
    Mono<Integer> count();

    /** 对符合条件的行执行锁定计数，不支持时禁止静默降级为快照读。 */
    default Mono<Long> countForUpdate() {
        return Mono.error(new UnsupportedOperationException("Locking aggregate unavailable"));
    }

    /**
     * 执行count查询,并返回count查询结果.
     *
     * @return count结果
     */
    default Mono<Long> countLong(){
        return count().map(Integer::longValue);
    }

    /**
     * 执行查询并返回单个数据
     *
     * @return 如果未查询到结果将返回{@link Mono#empty()}
     */
    Mono<T> fetchOne();

    /**
     * 复制当前查询对象,在需要多次设置查询条件时,可以使用此方法复制一个新的查询对象
     *
     * @return 新的查询对象
     * @since 4.1.3
     */
    default ReactiveQuery<T> copy() {
        return this;
    }
}
