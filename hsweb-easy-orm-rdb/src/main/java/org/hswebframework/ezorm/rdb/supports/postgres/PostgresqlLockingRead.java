package org.hswebframework.ezorm.rdb.supports.postgres;

import org.hswebframework.ezorm.rdb.executor.TransactionIsolation;
import org.hswebframework.ezorm.rdb.operator.dml.query.LockingRead;

/** PostgreSQL 与 openGauss 行存将读未提交按读已提交执行。 */
public final class PostgresqlLockingRead implements LockingRead {

    @Override
    public boolean requiresLockingRead(TransactionIsolation isolation) {
        if (isolation == TransactionIsolation.READ_UNCOMMITTED) {
            return false;
        }
        return LockingRead.super.requiresLockingRead(isolation);
    }
}
