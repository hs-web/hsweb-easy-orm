package org.hswebframework.ezorm.rdb.executor.reactive.r2dbc;

import io.r2dbc.spi.IsolationLevel;
import org.hswebframework.ezorm.rdb.executor.TransactionIsolation;
import org.junit.Test;

import static org.hswebframework.ezorm.rdb.executor.reactive.r2dbc.R2dbcReactiveSqlExecutor.toTransactionIsolation;
import static org.junit.Assert.assertEquals;

public class R2dbcTransactionIsolationTest {

    @Test
    public void mapsOnlyKnownDriverLevels() {
        assertEquals(TransactionIsolation.READ_COMMITTED, toTransactionIsolation(IsolationLevel.READ_COMMITTED));
        assertEquals(TransactionIsolation.READ_UNCOMMITTED, toTransactionIsolation(IsolationLevel.READ_UNCOMMITTED));
        assertEquals(TransactionIsolation.REPEATABLE_READ, toTransactionIsolation(IsolationLevel.REPEATABLE_READ));
        assertEquals(TransactionIsolation.SERIALIZABLE, toTransactionIsolation(IsolationLevel.SERIALIZABLE));
        assertEquals(TransactionIsolation.UNKNOWN, toTransactionIsolation(IsolationLevel.valueOf("SNAPSHOT")));
    }
}
