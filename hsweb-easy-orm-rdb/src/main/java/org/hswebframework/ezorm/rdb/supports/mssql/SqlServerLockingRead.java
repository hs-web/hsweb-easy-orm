package org.hswebframework.ezorm.rdb.supports.mssql;

import org.hswebframework.ezorm.rdb.executor.TransactionIsolation;
import org.hswebframework.ezorm.rdb.operator.dml.query.LockingRead;

/** SQL Server 常规磁盘表在可重复读和可串行化下通过锁保持读取一致性。 */
public final class SqlServerLockingRead implements LockingRead {

    @Override
    public boolean requiresLockingRead(TransactionIsolation isolation) {
        if (isolation == TransactionIsolation.REPEATABLE_READ || isolation == TransactionIsolation.SERIALIZABLE) {
            return false;
        }
        return LockingRead.super.requiresLockingRead(isolation);
    }

    @Override
    public boolean supportsLockingAggregate() {
        return true;
    }
}
