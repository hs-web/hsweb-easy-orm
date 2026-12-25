package org.hswebframework.ezorm.rdb.operator.dml.query;

import org.hswebframework.ezorm.core.FeatureId;
import org.hswebframework.ezorm.core.meta.Feature;
import org.hswebframework.ezorm.rdb.mapping.ReactiveRepository;
import org.hswebframework.ezorm.rdb.metadata.RDBFeatureType;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.util.Arrays;
import java.util.List;
import java.util.function.Function;

/**
 * 数据库原生的事务级排他键锁。调用方负责在同一事务连接上获取锁和执行业务，
 * 锁保留到事务结束。表用于查找执行器，不限定锁的命名空间。
 */
@FunctionalInterface
public interface ReactiveKeyLock extends Feature {

    FeatureId<ReactiveKeyLock> ID = FeatureId.of("reactiveKeyLock");

    /**
     * 在当前事务内获取全部键。原生实现使用完整键，否则按低 16 位锁定专用表的整数主键 id。
     * 锁表须预置 0 至 65535 的所有行。获取不完整或失败时，调用方须回滚事务。
     */
    static Mono<Void> acquire(ReactiveRepository<?, Integer> slots, long... keys) {
        return Mono.defer(() -> {
            var table = slots.getTableMetadata();
            var feature = table.findFeature(ID);
            return feature.isPresent()
                ? feature.get().acquireNative(table, keys)
                : acquireSorted(keys, 0xffffL, ids -> lockRows(slots, ids));
        });
    }

    /**
     * 使用当前原生实现，不要求锁表或目标表已存在。表元数据只用于查找同一事务的执行器。
     * 获取失败时调用方必须回滚，不能切换到行锁。
     */
    default Mono<Void> acquireNative(RDBTableMetadata table, long... keys) {
        return Mono.defer(() -> acquireSorted(keys, -1L, ids -> acquire(table, ids)));
    }

    private static Mono<Void> acquireSorted(long[] keys, long mask, Function<List<Long>, Mono<Integer>> lock) {
        if (keys.length == 0) {
            return Mono.error(new IllegalArgumentException("Lock keys must not be empty"));
        }
        // 按最终的物理键排序去重。
        var ids = Arrays.stream(keys).map(key -> key & mask).distinct().sorted().boxed().toList();
        return lock.apply(ids)
                   .filter(count -> count == ids.size())
                   .switchIfEmpty(Mono.error(() -> new IllegalStateException("Incomplete key lock acquisition")))
                   .then();
    }

    private static Mono<Integer> lockRows(ReactiveRepository<?, Integer> slots, List<Long> ids) {
        return Flux.fromIterable(ids)
                   .map(Long::intValue)
                   .buffer(500)
                   .concatMap(batch -> slots.createQuery()
                                            .select("id")
                                            .in("id", batch)
                                            .orderBy(SortOrder.asc("id"))
                                            .forUpdate()
                                            .fetch())
                   .count()
                   .map(Math::toIntExact);
    }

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
