package org.hswebframework.ezorm.rdb.supports.mysql;

import org.hswebframework.ezorm.rdb.executor.TransactionIsolation;
import org.hswebframework.ezorm.rdb.operator.dml.query.LockingRead;

/** InnoDB 锁定读读取当前版本，不沿用事务的一致性快照。 */
public final class MysqlLockingRead implements LockingRead {

    @Override
    public boolean requiresLockingRead(TransactionIsolation isolation) {
        return isolation == TransactionIsolation.REPEATABLE_READ
            || isolation == TransactionIsolation.SERIALIZABLE
            || LockingRead.super.requiresLockingRead(isolation);
    }

    @Override
    public boolean supportsLockingAggregate() {
        return true;
    }
}
