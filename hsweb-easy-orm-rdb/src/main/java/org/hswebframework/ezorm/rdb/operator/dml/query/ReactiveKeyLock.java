package org.hswebframework.ezorm.rdb.operator.dml.query;

import org.hswebframework.ezorm.core.FeatureId;
import org.hswebframework.ezorm.core.meta.Feature;
import org.hswebframework.ezorm.rdb.metadata.RDBFeatureType;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import reactor.core.publisher.Mono;

import java.util.List;

/**
 * 数据库原生的事务级排他键锁。调用方负责在同一事务连接上获取锁和执行业务，
 * 锁保留到事务结束。表用于查找执行器，不限定锁的命名空间。
 */
@FunctionalInterface
public interface ReactiveKeyLock extends Feature {

    FeatureId<ReactiveKeyLock> ID = FeatureId.of("reactiveKeyLock");

    @Override
    default String getId() {
        return ID.getId();
    }

    @Override
    default String getName() {
        return "事务键锁";
    }

    @Override
    default RDBFeatureType getType() {
        return RDBFeatureType.query;
    }

    /**
     * @param ids 非空、去重且按有符号升序排列的完整键
     * @return 全部获取后返回加锁数量，失败时调用方须回滚事务
     */
    Mono<Integer> acquire(RDBTableMetadata table, List<Long> ids);
}
