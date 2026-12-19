package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.hswebframework.ezorm.rdb.TestJdbcReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.DefaultBatchSqlRequest;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.SqlRequests;
import org.hswebframework.ezorm.rdb.supports.h2.H2SchemaMetadata;
import org.junit.Test;
import org.reactivestreams.Publisher;
import reactor.core.publisher.Mono;

import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertSame;

public class DefaultUpdateResultOperatorTest {

    @Test
    public void buildsAndDispatchesOneRequestPerSubscription() {
        var table = new H2SchemaMetadata("PUBLIC").newTable("sample");
        var builds = new AtomicInteger();
        Mono<Integer> operation = DefaultUpdateResultOperator.of(table, () ->
            SqlRequests.prepare("update sample set n=?", builds.incrementAndGet())
        ).reactive();
        assertEquals(0, builds.get());

        table.addFeature(new TestJdbcReactiveSqlExecutor(null) {
            @Override
            public Mono<Integer> update(SqlRequest request) {
                return Mono.just((Integer) request.getParameters()[0]);
            }
        });
        assertEquals(Integer.valueOf(1), operation.block());
        assertEquals(Integer.valueOf(2), operation.block());
    }

    @Test
    public void defaultOverloadForwardsTheWholeBatchToPublisherExecutors() {
        var table = new H2SchemaMetadata("PUBLIC").newTable("sample");
        var batch = DefaultBatchSqlRequest.of("update sample set n=1")
                                         .addBatch(SqlRequests.of("update sample set n=2"));
        table.addFeature(new TestJdbcReactiveSqlExecutor(null) {
            @Override
            public Mono<Integer> update(Publisher<SqlRequest> requests) {
                return Mono.from(requests).map(request -> {
                    assertSame(batch, request);
                    return 2;
                });
            }
        });
        assertEquals(Integer.valueOf(2), DefaultUpdateResultOperator.of(table, () -> batch).reactive().block());
    }
}
