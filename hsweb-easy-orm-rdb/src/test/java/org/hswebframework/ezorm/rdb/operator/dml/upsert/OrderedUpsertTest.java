package org.hswebframework.ezorm.rdb.operator.dml.upsert;

import org.hswebframework.ezorm.rdb.TestReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.TestSyncSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.metadata.RDBDatabaseMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.DefaultDatabaseOperator;
import org.hswebframework.ezorm.rdb.supports.h2.H2ConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.h2.H2R2dbcConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.h2.H2SchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlBatchUpsertOperator;
import org.junit.Test;

import java.util.Arrays;
import java.util.UUID;

import static org.junit.Assert.*;

public class OrderedUpsertTest {
    @Test
    public void syncAndReactiveKeepNewestAllowCorrectionsAndHandleStoredNull() {
        for (boolean reactive : Arrays.asList(false, true)) {
            var metadata = new RDBDatabaseMetadata(Dialect.H2);
            var schema = new H2SchemaMetadata("PUBLIC");
            metadata.addSchema(schema);
            metadata.setCurrentSchema(schema);
            metadata.addFeature(new TestSyncSqlExecutor(new H2ConnectionProvider()));
            metadata.addFeature(new TestReactiveSqlExecutor(new H2R2dbcConnectionProvider()));
            var database = DefaultDatabaseOperator.of(metadata);
            String table = "ordered_" + UUID.randomUUID().toString().replace("-", "");
            var ddl = database.ddl().createOrAlter(table)
                .addColumn("id").primaryKey().varchar(32).commit()
                .addColumn("revision").integer().commit()
                .addColumn("sequence").integer().commit()
                .addColumn("payload").varchar(32).commit().commit();
            if (reactive) ddl.reactive().block(); else ddl.sync();
            var seed = database.dml().upsert(table).columns("id", "payload")
                .values("a", "seed").execute();
            if (reactive) seed.reactive().block(); else seed.sync();
            Object[][] values = {{2, 5, "first"}, {1, 99, "old"}, {2, 4, "old"},
                                 {2, 5, "correction"}, {3, 1, "newest"}};
            String[] expected = {"first", "first", "first", "correction", "newest"};
            for (int index = 0; index < values.length; index++) {
                var value = values[index];
                var result = database.dml().upsert(table).columns("id", "revision", "sequence", "payload")
                    .values("a", value[0], value[1], value[2])
                    .updateIfNewer("revision", "sequence").execute();
                if (reactive) result.reactive().block(); else result.sync();
                var query = database.dml().query(table);
                var row = reactive ? query.fetch(ResultWrappers.lowerCase(ResultWrappers.map())).reactive().blockFirst()
                    : query.fetch(ResultWrappers.lowerCase(ResultWrappers.singleMap())).sync();
                assertEquals(expected[index], row.get("payload"));
            }
        }
    }

    @Test
    public void unsupportedProviderFallsBackWithoutReinsertingRejectedRow() {
        var executor = new UpsertReplacementTest.Capture();
        var table = UpsertReplacementTest.table(executor);
        table.addFeature((SaveOrUpdateOperator) parameter -> { throw new AssertionError("unsupported provider"); });
        var result = DefaultUpsertOperator.of(table).columns("id", "revision", "payload")
            .values("a", 1L, "old").updateIfNewer("revision").execute().sync();
        assertEquals(0, result.getTotal());
        assertEquals(2, executor.requests.size());
        assertTrue(executor.requests.get(0).getSql().contains("<="));
        assertTrue(executor.requests.get(1).getSql().startsWith("select"));
    }

    @Test
    public void postgresCombinesScopeWithAtomicLexicographicPredicate() {
        var executor = new UpsertReplacementTest.Capture();
        var table = UpsertReplacementTest.table(executor);
        table.addFeature(new PostgresqlBatchUpsertOperator(table));
        DefaultUpsertOperator.of(table).columns("id", "revision", "payload")
            .values("a", 2L, "new").where(scope -> scope.is("payload", "old"))
            .updateIfNewer("revision").execute().sync();
        assertEquals(1, executor.requests.size());
        String sql = executor.requests.get(0).getSql();
        assertTrue(sql, sql.contains("on conflict"));
        assertTrue(sql, sql.contains("is null or"));
        assertTrue(sql, sql.contains("<= excluded."));
        assertTrue(sql, sql.contains(") and ("));
    }

    @Test
    public void invalidOrderCannotSilentlyLoseItsPredicate() {
        var table = UpsertReplacementTest.table(new UpsertReplacementTest.Capture());
        for (String[] order : Arrays.asList(new String[]{"id"}, new String[]{"revision", "revision"}, new String[]{"payload"})) {
            try {
                DefaultUpsertOperator.of(table).columns("id", "revision").values("a", 1L)
                    .updateIfNewer(order).execute();
                fail("invalid order must fail");
            } catch (IllegalArgumentException expected) { }
        }
        try {
            DefaultUpsertOperator.of(table).columns("id", "revision").values("a", null)
                .updateIfNewer("revision").execute();
            fail("null incoming order must fail");
        } catch (IllegalArgumentException expected) { }
        try {
            DefaultUpsertOperator.of(table).columns("id", "revision").values("a", 1L)
                .ignoreUpdate("revision").updateIfNewer("revision").execute();
            fail("ignored order column must fail");
        } catch (IllegalArgumentException expected) { }
    }
}
