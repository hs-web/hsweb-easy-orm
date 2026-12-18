package org.hswebframework.ezorm.rdb.supports.mssql;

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
        var second = provider.getConnection().block();
        try {
            var owner = table(first);
            var waiter = table(second);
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

            // 驱动取消订阅后仍需排空当前响应。由连接限制等待，持锁方保持事务不结束。
            Mono.from(second.setLockWaitTimeout(Duration.ofSeconds(3))).block();
            Mono.from(second.beginTransaction()).block();
            var entered = new AtomicBoolean();
            var waiting = lock.acquire(waiter, List.of(-65536L, 0L))
                              .doOnNext(count -> entered.set(true))
                              .toFuture();
            sql.select(SqlRequests.of("select count(*) as blocked from sys.dm_tran_locks "
                           + "where resource_database_id = db_id() and resource_type = 'APPLICATION' and request_status = 'WAIT'"),
                       ResultWrappers.column("blocked", Number.class::cast))
               .single().filter(n -> n.intValue() > 0)
               .repeatWhenEmpty(attempts -> attempts.delayElements(Duration.ofMillis(20)))
               .block(Duration.ofSeconds(10));
            assertTrue(waiting.cancel(true));
            Mono.from(second.rollbackTransaction()).block(Duration.ofSeconds(10));

            assertFalse(entered.get());
            Mono.from(second.setLockWaitTimeout(Duration.ZERO)).block();
            Mono.from(second.beginTransaction()).block();
            // 与 0 同槽的 -65536 仍可获取，随后遇到已持有的键，必须停止。
            assertEquals(1, lock.acquire(waiter, List.of(-65536L, 0L, 65536L))
                                .block(Duration.ofSeconds(5)).intValue());
            Mono.from(second.rollbackTransaction()).block();
            assertEquals(1, lock.acquire(owner, List.of(-65536L)).block(Duration.ofSeconds(5)).intValue());
            Mono.from(first.commitTransaction()).block();

            Mono.from(second.beginTransaction()).block();
            assertEquals(2, lock.acquire(waiter, List.of(-65536L, Long.MAX_VALUE)).block().intValue());
            Mono.from(second.rollbackTransaction()).block();
        } finally {
            Mono.from(first.close()).block();
            Mono.from(second.close()).block();
        }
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
