package org.hswebframework.ezorm.rdb.supports.postgres;

import io.r2dbc.spi.R2dbcException;
import org.hswebframework.ezorm.rdb.R2dbcConnectionProvider;
import org.hswebframework.ezorm.rdb.TestReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.SqlRequests;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.operator.dml.query.ReactiveKeyLock;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussR2dbcConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussSchemaMetadata;
import org.junit.Test;
import reactor.core.publisher.Mono;

import java.time.Duration;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.TimeUnit;

import static org.junit.Assert.*;

public class PostgresqlKeyLockTest {

    @Test
    public void holdFullWidthKeysUntilCommitOrRollback() {
        check(new PostgresqlSchemaMetadata("public"), new PostgresqlR2dbcConnectionProvider());
    }

    @Test
    public void openGaussUsesTheSameTransactionLocks() {
        check(new OpengaussSchemaMetadata("public"), new OpengaussR2dbcConnectionProvider());
    }

    @Test
    public void limitOnlyTheContendedBatchAndRestoreTheOuterTimeout() throws Exception {
        var provider = new PostgresqlR2dbcConnectionProvider();
        var owner = provider.getConnection().block();
        var waiter = provider.getConnection().block();
        try {
            var holder = new TestReactiveSqlExecutor(R2dbcConnectionProvider.borrowed(owner));
            var sql = new TestReactiveSqlExecutor(R2dbcConnectionProvider.borrowed(waiter));
            var table = new PostgresqlSchemaMetadata("public").newTable("locks");
            table.addFeature(sql);
            var lock = table.findFeatureNow(ReactiveKeyLock.ID);
            var keys = List.of(41L, 42L);
            Mono.from(owner.beginTransaction()).block();
            assertTrue(tryLock(holder, 42L));

            Mono.from(waiter.beginTransaction()).block();
            sql.execute(SqlRequests.of("set local lock_timeout = '250ms'")).block();
            var timeout = assertThrows(R2dbcException.class,
                                       () -> lock.acquire(table, keys).block(Duration.ofSeconds(2)));
            assertEquals("55P03", timeout.getSqlState());
            Mono.from(waiter.rollbackTransaction()).block();

            // 持锁方不释放，取消后回滚仍应能完成，并释放提前获得的第一把锁。
            Mono.from(waiter.beginTransaction()).block();
            sql.execute(SqlRequests.of("set local lock_timeout = 0")).block();
            var pending = lock.acquire(table, keys).toFuture();
            awaitBlocked(holder);
            assertTrue(pending.cancel(true));
            Mono.from(waiter.rollbackTransaction()).block(Duration.ofSeconds(9));
            assertTrue(tryLock(holder, 41L));

            Mono.from(waiter.beginTransaction()).block();
            sql.execute(SqlRequests.of("set local lock_timeout = '3200ms'")).block();
            var retry = lock.acquire(table, keys).toFuture();
            awaitBlocked(holder);
            Mono.from(owner.commitTransaction()).block();
            assertEquals(2, retry.get(5, TimeUnit.SECONDS).intValue());
            assertEquals("3200ms", sql.select(SqlRequests.of("select current_setting('lock_timeout') as value"),
                                               ResultWrappers.column("value", String.class::cast)).single().block());
            assertFalse(tryLock(holder, 42L));
            Mono.from(waiter.commitTransaction()).block();
            assertTrue(tryLock(holder, 42L));
        } finally {
            Mono.from(owner.close()).block();
            Mono.from(waiter.close()).block();
        }
    }

    private void awaitBlocked(TestReactiveSqlExecutor holder) {
        holder.select(SqlRequests.of("select exists(select 1 from pg_locks where locktype = 'advisory' "
                          + "and not granted and pg_backend_pid() = any(pg_blocking_pids(pid))) as waiting"),
                      ResultWrappers.column("waiting", Boolean.class::cast))
              .single().filter(Boolean::booleanValue)
              .repeatWhenEmpty(attempts -> attempts.delayElements(Duration.ofMillis(20)))
              .block(Duration.ofSeconds(2));
    }

    private void check(RDBSchemaMetadata schema, R2dbcConnectionProvider provider) {
        var other = new TestReactiveSqlExecutor(provider);
        var owner = provider.getConnection().block();
        try {
            var table = schema.newTable("locks");
            table.addFeature(new TestReactiveSqlExecutor(R2dbcConnectionProvider.borrowed(owner)));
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
