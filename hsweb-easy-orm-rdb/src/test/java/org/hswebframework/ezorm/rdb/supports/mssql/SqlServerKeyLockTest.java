package org.hswebframework.ezorm.rdb.supports.mssql;

import io.r2dbc.pool.ConnectionPool;
import io.r2dbc.pool.ConnectionPoolConfiguration;
import io.r2dbc.spi.Connection;
import org.hswebframework.ezorm.rdb.R2dbcConnectionProvider;
import org.hswebframework.ezorm.rdb.TestReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.SqlRequests;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.dml.query.ReactiveKeyLock;
import org.junit.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.time.Duration;
import java.util.List;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.stream.LongStream;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

public class SqlServerKeyLockTest {

    @Test
    public void holdFullWidthKeysUntilCommitOrRollback() {
        var provider = new MSSQLR2dbcConnectionProvider();
        var first = provider.getConnection().block();
        var pool = new ConnectionPool(ConnectionPoolConfiguration.builder(provider.connectionFactory)
                                                                 .initialSize(1).maxSize(1).build());
        var second = pool.create().block();
        try {
            var owner = table(first);
            int session = idleSession(second);
            var lock = owner.findFeatureNow(ReactiveKeyLock.ID);
            // 超过逐键绑定的参数上限，包含有符号边界以及低位相同的键。
            var ids = LongStream.concat(LongStream.range(-1100, 1100), LongStream.of(Long.MIN_VALUE, Long.MAX_VALUE))
                                .sorted().boxed().toList();
            Mono.from(first.beginTransaction()).block();
            assertEquals(ids.size(), lock.acquire(owner, ids).block().intValue());
            var sql = owner.findFeatureNow(ReactiveSqlExecutor.ID);
            assertEquals(ids.size(), sql.select(SqlRequests.of(
                "select count(*) as held from sys.dm_tran_locks where request_session_id = @@spid and resource_type = 'APPLICATION'"),
                ResultWrappers.column("held", Number.class::cast)).single().block().intValue());

            // 默认会话无限等待。持锁方不释放，取消后必须能从单连接池借回同一个空闲会话。
            Mono.from(second.beginTransaction()).block();
            var entered = new AtomicBoolean();
            long start = System.nanoTime();
            var waiting = Mono.usingWhen(Mono.just(second),
                                         con -> lock.acquire(table(con), List.of(-65536L, 0L)),
                                         Connection::close)
                              .doOnNext(count -> entered.set(true))
                              .toFuture();
            awaitBlocked(sql, session);
            assertTrue(waiting.cancel(true));
            second = pool.create().block(Duration.ofSeconds(10));
            assertEquals(session, idleSession(second));
            assertFalse(entered.get());
            long elapsed = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start);
            System.out.printf("SQL Server: cancelled, session=%d reused after %d ms%n", session, elapsed);
            assertTrue(elapsed >= 4000);

            var waiter = table(second);
            Mono.from(second.setLockWaitTimeout(Duration.ZERO)).block();
            Mono.from(second.beginTransaction()).block();
            // 与 0 同槽的 -65536 仍可获取，随后遇到已持有的键，必须停止。
            assertEquals(1, lock.acquire(waiter, List.of(-65536L, 0L, 65536L))
                                .block(Duration.ofSeconds(2)).intValue());
            Mono.from(second.rollbackTransaction()).block();
            assertEquals(1, lock.acquire(owner, List.of(-65536L)).block(Duration.ofSeconds(5)).intValue());
            Mono.from(first.commitTransaction()).block();

            Mono.from(second.beginTransaction()).block();
            assertEquals(2, lock.acquire(waiter, List.of(-65536L, Long.MAX_VALUE)).block().intValue());
            Mono.from(second.rollbackTransaction()).block();
        } finally {
            Mono.from(first.close()).block();
            Mono.from(second.close()).block();
            pool.dispose();
        }
    }

    @Test
    public void shareWaitTimeoutAcrossContendedKeys() throws Exception {
        var provider = new MSSQLR2dbcConnectionProvider();
        var first = provider.getConnection().block();
        var second = provider.getConnection().block();
        var waiter = provider.getConnection().block();
        try {
            var owner = table(first);
            var lock = owner.findFeatureNow(ReactiveKeyLock.ID);
            Mono.from(first.beginTransaction()).block();
            Mono.from(second.beginTransaction()).block();
            assertEquals(1, lock.acquire(owner, List.of(7L)).block().intValue());
            assertEquals(1, lock.acquire(table(second), List.of(8L)).block().intValue());

            int session = idleSession(waiter);
            Mono.from(waiter.setLockWaitTimeout(Duration.ofSeconds(3))).block();
            Mono.from(waiter.beginTransaction()).block();
            long start = System.nanoTime();
            var pending = lock.acquire(table(waiter), List.of(7L, 8L)).toFuture();
            awaitBlocked(owner.findFeatureNow(ReactiveSqlExecutor.ID), session);
            // 第一把锁已等待约 1.8 秒，第二把只能再等约 1.2 秒，不能重新计满 3 秒。
            Mono.delay(Duration.ofMillis(1800)).then(Mono.from(first.commitTransaction())).block();
            assertEquals(1, pending.get(2400, TimeUnit.MILLISECONDS).intValue());
            long elapsed = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start);
            System.out.printf("SQL Server: two contended keys, elapsed=%d ms%n", elapsed);
            assertTrue(elapsed >= 2600);
            Mono.from(waiter.rollbackTransaction()).block();
            Mono.from(second.rollbackTransaction()).block();
        } finally {
            Mono.from(first.close()).block();
            Mono.from(second.close()).block();
            Mono.from(waiter.close()).block();
        }
    }

    private int idleSession(Connection connection) {
        return table(connection).findFeatureNow(ReactiveSqlExecutor.ID)
                                .select(SqlRequests.of("select @@spid as id where @@trancount = 0 and @@lock_timeout = -1"),
                                        ResultWrappers.column("id", Number.class::cast))
                                .single().block().intValue();
    }

    private void awaitBlocked(ReactiveSqlExecutor sql, int session) {
        sql.select(SqlRequests.of("select count(*) as blocked from sys.dm_tran_locks "
                       + "where request_session_id = ? and resource_type = 'APPLICATION' and request_status = 'WAIT'", session),
                   ResultWrappers.column("blocked", Number.class::cast))
           .single().filter(n -> n.intValue() > 0)
           .repeatWhenEmpty(attempts -> attempts.delayElements(Duration.ofMillis(20)))
           .block(Duration.ofSeconds(10));
    }

    @Test
    public void concurrentBatchesReuseTheTransactionConnection() {
        var provider = new MSSQLR2dbcConnectionProvider();
        var keys = LongStream.range(10000, 10016).boxed().toList();
        // 两个连接竞争同一组资源，核对逐键和整批申请持有的键数。
        for (int batch : new int[]{1, 16, 16, 1}) {
            long start = System.nanoTime();
            Flux.range(0, 2)
                .flatMap(i -> Flux.usingWhen(provider.getConnection(), connection -> {
                    var table = table(connection);
                    var lock = table.findFeatureNow(ReactiveKeyLock.ID);
                    return Flux.range(0, 16).concatMap(round -> Mono.from(connection.beginTransaction())
                        .thenMany(Flux.fromIterable(keys).buffer(batch).concatMap(ids -> lock.acquire(table, ids)))
                        .reduce(0, Integer::sum)
                        .doOnNext(n -> assertEquals(keys.size(), n.intValue()))
                        .then(Mono.defer(() -> Mono.from(connection.commitTransaction()))));
                }, provider::releaseConnection))
                .then().block(Duration.ofSeconds(60));
            System.out.printf("SQL Server: 32 transactions, 16 keys, batch=%d, elapsed=%d ms%n",
                              batch, (System.nanoTime() - start) / 1_000_000);
        }
    }

    private RDBTableMetadata table(Connection connection) {
        var table = new SqlServerSchemaMetadata("dbo").newTable("locks");
        table.addFeature(new TestReactiveSqlExecutor("@arg", R2dbcConnectionProvider.borrowed(connection)));
        return table;
    }
}
