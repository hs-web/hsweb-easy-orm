package org.hswebframework.ezorm.rdb.supports.postgres;

import io.r2dbc.spi.Connection;
import org.hswebframework.ezorm.rdb.R2dbcConnectionProvider;
import org.hswebframework.ezorm.rdb.TestReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.SqlRequests;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.operator.dml.query.ReactiveKeyLock;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussSchemaMetadata;
import org.junit.Test;
import reactor.core.publisher.Mono;

import java.util.Arrays;
import java.util.List;

import static org.junit.Assert.*;

public class PostgresqlKeyLockTest {

    @Test
    public void onlyAdvertiseNativeLocksWhereSupported() {
        assertTrue(new MysqlSchemaMetadata("test").findFeature(ReactiveKeyLock.ID).isEmpty());
        assertTrue(new OpengaussSchemaMetadata("test").findFeature(ReactiveKeyLock.ID).isEmpty());
    }

    @Test
    public void holdFullWidthKeysUntilCommitOrRollback() {
        var provider = new PostgresqlR2dbcConnectionProvider();
        var other = new TestReactiveSqlExecutor(provider);
        var owner = provider.getConnection().block();
        try {
            var table = new PostgresqlSchemaMetadata("public").newTable("locks");
            table.addFeature(new TestReactiveSqlExecutor(new R2dbcConnectionProvider() {
                @Override
                public Mono<Connection> getConnection() {
                    return Mono.just(owner);
                }

                @Override
                public Mono<Void> releaseConnection(Connection connection) {
                    return Mono.empty();
                }
            }));
            var lock = table.findFeatureNow(ReactiveKeyLock.ID);
            var ids = List.of(Long.MIN_VALUE, -1L, 0L, 1L << 40, Long.MAX_VALUE);
            Mono.from(owner.beginTransaction()).block();
            assertEquals(ids.size(), lock.acquire(table, ids).block().intValue());
            for (long id : ids) {
                assertFalse(tryLock(other, id));
            }
            assertTrue(tryLock(other, 65536L));
            Mono.from(owner.commitTransaction()).block();
            assertTrue(tryLock(other, 0L));

            Mono.from(owner.beginTransaction()).block();
            assertEquals(1, lock.acquire(table, List.of(-1L)).block().intValue());
            assertEquals(1, lock.acquire(table, Arrays.asList(-1L, null)).block().intValue());
            assertFalse(tryLock(other, -1L));
            Mono.from(owner.rollbackTransaction()).block();
            assertTrue(tryLock(other, -1L));
        } finally {
            Mono.from(owner.close()).block();
        }
    }

    private boolean tryLock(TestReactiveSqlExecutor sql, long id) {
        return sql.select(SqlRequests.of("select pg_try_advisory_xact_lock(?) as acquired", id),
                          ResultWrappers.column("acquired", Boolean.class::cast))
                  .single().block();
    }
}
