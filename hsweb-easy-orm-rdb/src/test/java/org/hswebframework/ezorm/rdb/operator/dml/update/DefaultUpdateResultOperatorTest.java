package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.hswebframework.ezorm.rdb.TestJdbcReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.DefaultBatchSqlRequest;
import org.hswebframework.ezorm.rdb.executor.EmptySqlRequest;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.SqlRequests;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.UpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.supports.h2.H2SchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlSchemaMetadata;
import org.junit.Test;
import org.reactivestreams.Publisher;
import reactor.core.publisher.Mono;

import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.Assert.*;

public class DefaultUpdateResultOperatorTest {

    private final RDBTableMetadata table = new PostgresqlSchemaMetadata("public").newTable("sample");
    private final SqlRequest update = SqlRequests.prepare("update sample set n=? where id=?", 2, 1);

    @Test
    public void singleUpdateIsBuiltOncePerSubscriptionAndSupportsExistingExecutors() {
        AtomicInteger builds = new AtomicInteger();
        Mono<Integer> operation = DefaultUpdateResultOperator.of(table, () -> {
            builds.incrementAndGet();
            return update;
        }).reactive();
        assertEquals(0, builds.get());
        table.addFeature(new RecordingExecutor());
        assertEquals(Integer.valueOf(1), operation.block());
        assertEquals(1, builds.get());

        table.addFeature(new LegacyExecutor());
        assertEquals(Integer.valueOf(2), operation.block());
        assertEquals(2, builds.get());
    }

    @Test
    public void preservesBatchCustomBuilderAndOtherDialectPaths() {
        table.addFeature(new RecordingExecutor());
        assertUsesOriginalPath(DefaultBatchSqlRequest.of(update.getSql(), update.getParameters()).addBatch(update));
        assertUsesOriginalPath(SqlRequests.prepare("update sample set n=1; update sample set n=2"));
        assertUsesOriginalPath(EmptySqlRequest.INSTANCE);
        table.setSchema(new H2SchemaMetadata("PUBLIC"));
        assertUsesOriginalPath(update);
        table.setSchema(new OpengaussSchemaMetadata("public"));
        assertUsesOriginalPath(update);
        table.setSchema(new PostgresqlSchemaMetadata("public"));
        table.addFeature((UpdateSqlBuilder) parameter -> update);
        assertUsesOriginalPath(update);
    }

    private void assertUsesOriginalPath(SqlRequest request) {
        assertEquals(Integer.valueOf(2), DefaultUpdateResultOperator.of(table, () -> request).reactive().block());
    }

    private static class LegacyExecutor extends TestJdbcReactiveSqlExecutor {
        LegacyExecutor() {
            super(null);
        }

        @Override
        public Mono<Integer> update(Publisher<SqlRequest> requests) {
            return Mono.from(requests).map(request -> 2);
        }
    }

    private static class RecordingExecutor extends LegacyExecutor {
        @Override
        public boolean supportsSingleUpdate() {
            return true;
        }

        @Override
        public Mono<Integer> updateSingle(SqlRequest request) {
            return Mono.just(1);
        }
    }
}
