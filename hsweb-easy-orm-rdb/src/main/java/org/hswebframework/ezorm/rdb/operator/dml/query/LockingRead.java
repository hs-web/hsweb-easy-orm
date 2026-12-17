package org.hswebframework.ezorm.rdb.operator.dml.query;

import org.hswebframework.ezorm.core.FeatureId;
import org.hswebframework.ezorm.core.meta.Feature;
import org.hswebframework.ezorm.rdb.executor.TransactionIsolation;
import org.hswebframework.ezorm.rdb.metadata.RDBFeatureType;
import org.hswebframework.ezorm.rdb.metadata.TableOrViewMetadata;

/** 当前事务的读取能力。具体加锁语法由查询构造器处理。 */
public interface LockingRead extends Feature {

    FeatureId<LockingRead> ID = FeatureId.of("lockingRead");

    LockingRead DEFAULT = new LockingRead() {};

    static LockingRead of(TableOrViewMetadata table) {
        return table.findFeatureOrElse(ID, () -> DEFAULT);
    }

    @Override
    default String getId() {
        return ID.getId();
    }

    @Override
    default String getName() {
        return "锁定读取";
    }

    @Override
    default RDBFeatureType getType() {
        return RDBFeatureType.query;
    }

    /** 串行写入后读取前一写入者的提交。无法保证当前读时拒绝复用旧快照。 */
    default boolean requiresLockingRead(TransactionIsolation isolation) {
        if (isolation == TransactionIsolation.READ_COMMITTED) {
            return false;
        }
        throw new UnsupportedOperationException("Cannot guarantee current reads at " + isolation);
    }

    /** 是否支持对聚合查询加锁，与能否读取最新已提交数据单独判断。 */
    default boolean supportsLockingAggregate() {
        return false;
    }
}
