package org.hswebframework.ezorm.rdb.operator.dml.query;

import org.hswebframework.ezorm.core.FeatureId;
import org.hswebframework.ezorm.core.meta.Feature;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.mapping.ReactiveRepository;
import org.hswebframework.ezorm.rdb.metadata.RDBFeatureType;
import reactor.core.publisher.Mono;

import java.math.BigDecimal;

/** 数据库当前 Unix 毫秒。同一事务内再次读取时不能沿用事务开始时间。 */
@FunctionalInterface
public interface ReactiveDatabaseTime extends Feature {

    FeatureId<ReactiveDatabaseTime> ID = FeatureId.of("reactiveDatabaseTime");

    /** 按订阅解析仓储绑定，等待行锁时应在取得锁后订阅。 */
    static Mono<Long> currentTimeMillis(ReactiveRepository<?, ?> repository) {
        return Mono.defer(() -> {
            var table = repository.getTableMetadata();
            return table.findFeatureNow(ID).read(table.findFeatureNow(ReactiveSqlExecutor.ID)).single();
        });
    }

    /** 用返回一行一列整数的查询注册时钟，不推断日期的时区。 */
    static ReactiveDatabaseTime sql(String sql) {
        return executor -> executor.select(sql).single().map(row -> {
            if (row.size() != 1 || !(row.values().iterator().next() instanceof Number value)) {
                throw new IllegalStateException("Expected a single numeric database timestamp");
            }
            if (value instanceof Long millis) return millis;
            if (value instanceof BigDecimal decimal) return decimal.longValueExact();
            return new BigDecimal(value.toString()).longValueExact();
        });
    }

    Mono<Long> read(ReactiveSqlExecutor executor);

    @Override
    default String getId() {
        return ID.getId();
    }

    @Override
    default String getName() {
        return "数据库时间";
    }

    @Override
    default RDBFeatureType getType() {
        return RDBFeatureType.query;
    }
}
