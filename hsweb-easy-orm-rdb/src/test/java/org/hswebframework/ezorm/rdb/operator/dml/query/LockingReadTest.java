package org.hswebframework.ezorm.rdb.operator.dml.query;

import org.hswebframework.ezorm.rdb.executor.TransactionIsolation;
import org.hswebframework.ezorm.rdb.metadata.RDBDatabaseMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlSchemaMetadata;
import org.junit.Test;

import java.util.List;

import static org.junit.Assert.*;

public class LockingReadTest {

    @Test
    public void mysqlUsesCurrentReadsOnlyForSupportedSnapshots() {
        var mysql = LockingRead.of(new MysqlSchemaMetadata("test").newTable("tasks"));
        assertTrue(mysql.supportsLockingAggregate());
        assertFalse(mysql.requiresLockingRead(TransactionIsolation.READ_COMMITTED));
        assertTrue(mysql.requiresLockingRead(TransactionIsolation.REPEATABLE_READ));
        assertTrue(mysql.requiresLockingRead(TransactionIsolation.SERIALIZABLE));
        for (var level : List.of(TransactionIsolation.READ_UNCOMMITTED,
                                 TransactionIsolation.NONE, TransactionIsolation.UNKNOWN)) {
            assertThrows(UnsupportedOperationException.class, () -> mysql.requiresLockingRead(level));
        }
    }

    @Test
    public void nearestFeatureWinsAndDialectAloneDoesNotEnableLocks() {
        var database = new RDBDatabaseMetadata(Dialect.MYSQL);
        var schema = new RDBSchemaMetadata("custom");
        database.addSchema(schema);
        var table = schema.newTable("tasks");

        var fallback = LockingRead.of(table);
        assertFalse(fallback.supportsLockingAggregate());
        assertFalse(fallback.requiresLockingRead(TransactionIsolation.READ_COMMITTED));
        assertThrows(UnsupportedOperationException.class,
                     () -> fallback.requiresLockingRead(TransactionIsolation.REPEATABLE_READ));

        var aggregateOnly = new LockingRead() {
            @Override
            public boolean supportsLockingAggregate() {
                return true;
            }
        };
        database.addFeature(aggregateOnly);
        assertSame(aggregateOnly, LockingRead.of(table));
        assertThrows(UnsupportedOperationException.class,
                     () -> LockingRead.of(table).requiresLockingRead(TransactionIsolation.REPEATABLE_READ));
        schema.addFeature(LockingRead.DEFAULT);
        assertSame(LockingRead.DEFAULT, LockingRead.of(table));
        table.addFeature(aggregateOnly);
        assertSame(aggregateOnly, LockingRead.of(table));
    }
}
