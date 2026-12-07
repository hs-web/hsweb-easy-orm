package org.hswebframework.ezorm.rdb.operator.dml.upsert;

import org.hswebframework.ezorm.rdb.TestReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.TestSyncSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.metadata.RDBDatabaseMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.DefaultDatabaseOperator;
import org.hswebframework.ezorm.rdb.supports.h2.H2ConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.h2.H2R2dbcConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.h2.H2SchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlBatchUpsertOperator;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mssql.SqlServerSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.kingbase.mysql.KingbaseMysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussSchemaMetadata;
import org.junit.Test;

import java.util.Arrays;
import java.util.List;
import java.util.UUID;
import java.sql.JDBCType;

import static org.junit.Assert.*;

public class OrderedUpsertTest {
    @Test
    public void nativeDialectsKeepThePredicateOnTheUpdateBranchAndReplaceNulls() {
        for (var schema : List.of(new OracleSchemaMetadata("PUBLIC"), new SqlServerSchemaMetadata("dbo"),
                                  new OpengaussSchemaMetadata("public"))) {
            var executor = new UpsertReplacementTest.Capture();
            var table = table(schema, executor);
            DefaultUpsertOperator.of(table).columns("id", "payload", "revision", "sequence")
                .values("a", null, 2, 5).values("b", "created", 1, 1)
                .updateIfNewer("revision", "sequence").updateNulls(true).execute().sync();
            assertEquals(1, executor.requests.size());
            String sql = executor.requests.get(0).getSql().toLowerCase();
            assertFalse(sql, sql.contains("coalesce(") || sql.contains("nvl("));
            assertTrue(sql, sql.contains("is null or"));
            assertTrue(sql, sql.contains("<="));
            if (schema instanceof OpengaussSchemaMetadata) {
                assertTrue(sql, sql.contains("on duplicate key update"));
                assertTrue(sql, sql.contains("where"));
                assertTrue(sql, sql.contains("excluded."));
            } else {
                int matched = sql.indexOf("when matched");
                int notMatched = sql.indexOf("when not matched");
                assertTrue(sql, matched > sql.indexOf(" on (") && notMatched > matched);
                assertFalse(sql, sql.substring(0, matched).contains("<="));
                assertTrue(sql, sql.substring(matched, notMatched).contains("<="));
                assertTrue(sql, sql.substring(matched, notMatched).contains("t2."));
                assertEquals(sql, schema instanceof OracleSchemaMetadata,
                    sql.substring(matched, notMatched).contains("where"));
            }
            executor.requests.clear();
            DefaultUpsertOperator.of(table).columns("id", "payload", "revision", "sequence")
                .values("a", "ignored", 9, 9).doNothingOnConflict(true)
                .updateIfNewer("revision", "sequence").execute().sync();
            String noOp = executor.requests.get(0).getSql().toLowerCase();
            assertFalse(noOp, noOp.contains("when matched"));
            if (schema instanceof OpengaussSchemaMetadata) assertTrue(noOp, noOp.contains("update nothing"));
        }
    }

    @Test
    public void mergeFallbackRetainsAdditionalConditionsAndCompositeIdentity() {
        for (var schema : List.of(new OracleSchemaMetadata("PUBLIC"), new SqlServerSchemaMetadata("dbo"))) {
            for (boolean composite : Arrays.asList(false, true)) {
                var executor = new UpsertReplacementTest.Capture();
                var table = table(schema, executor);
                var operator = DefaultUpsertOperator.of(table);
                if (composite) {
                    var tenant = UpsertReplacementTest.column("tenant", JDBCType.VARCHAR, String.class);
                    tenant.setPrimaryKey(true);
                    table.addColumn(tenant);
                    operator.columns("id", "tenant", "payload", "revision", "sequence")
                        .values("a", "tenant-a", "new", 2, 5);
                } else {
                    operator.columns("id", "payload", "revision", "sequence").values("a", "new", 2, 5)
                        .where(query -> query.is("payload", "before"));
                }
                operator.updateIfNewer("revision", "sequence").updateNulls(true).execute().sync();
                assertEquals(2, executor.requests.size());
                String sql = executor.requests.get(0).getSql().toLowerCase();
                assertTrue(sql, sql.startsWith("update"));
                assertTrue(sql, sql.contains("payload") && sql.contains("<="));
                if (composite) {
                    assertTrue(sql, sql.contains("tenant"));
                    assertTrue(Arrays.asList(executor.requests.get(1).getParameters()).contains("tenant-a"));
                } else {
                    assertTrue(Arrays.asList(executor.requests.get(0).getParameters()).contains("before"));
                }
            }
        }
    }

    @Test
    public void mysqlCompatibleDialectsKeepConditionalFallbackAndRejectExplicitNativeConflict() {
        for (var schema : List.of(new MysqlSchemaMetadata("ezorm"), new KingbaseMysqlSchemaMetadata("ezorm"))) {
            var executor = new UpsertReplacementTest.Capture();
            var table = table(schema, executor);
            DefaultUpsertOperator.of(table).columns("id", "revision", "sequence", "payload")
                .values("a", 2, 5, "new").updateIfNewer("revision", "sequence").execute().sync();
            assertEquals(2, executor.requests.size());
            assertTrue(executor.requests.get(0).getSql().startsWith("update"));
            assertThrows(UnsupportedOperationException.class, () -> DefaultUpsertOperator.of(table)
                .columns("id", "revision", "sequence", "payload").values("a", 2, 5, "new")
                .updateIfNewer("revision", "sequence").nativeConflict(true).execute().sync());
        }
    }

    @Test
    public void genericCompositeIdentityDoesNotUpdateAnotherPrimaryKeyColumn() {
        var executor = new UpsertReplacementTest.Capture();
        var table = UpsertReplacementTest.table(executor);
        var tenant = UpsertReplacementTest.column("tenant", JDBCType.VARCHAR, String.class);
        tenant.setPrimaryKey(true);
        table.addColumn(tenant);
        DefaultUpsertOperator.of(table).columns("id", "tenant", "payload")
            .values("a", "tenant-a", "new").updateNulls(true).execute().sync();
        String sql = executor.requests.get(0).getSql().toLowerCase();
        int where = sql.indexOf("where");
        assertFalse(sql, sql.substring(sql.indexOf("set"), where).contains("tenant"));
        assertTrue(sql, sql.substring(where).contains("tenant"));
        assertTrue(Arrays.asList(executor.requests.get(1).getParameters()).contains("tenant-a"));
    }

    @Test
    public void orderedFallbackWithoutAnIdentityFailsInsteadOfUnconditionallyInserting() {
        var schema = new H2SchemaMetadata("PUBLIC");
        var database = new RDBDatabaseMetadata(Dialect.H2);
        database.addSchema(schema);
        var table = schema.newTable("without_identity");
        table.addFeature(new UpsertReplacementTest.Capture());
        table.addColumn(UpsertReplacementTest.column("revision", JDBCType.INTEGER, Integer.class));
        assertThrows(UnsupportedOperationException.class, () -> DefaultUpsertOperator.of(table)
            .value("revision", 1).updateIfNewer("revision").execute().sync());
    }

    private static RDBTableMetadata table(RDBSchemaMetadata schema, UpsertReplacementTest.Capture executor) {
        var database = new RDBDatabaseMetadata(schema.getDialect());
        database.addSchema(schema);
        database.setCurrentSchema(schema);
        var table = schema.newTable("ordered_snapshot");
        table.addFeature(executor);
        var id = UpsertReplacementTest.column("id", JDBCType.VARCHAR, String.class);
        id.setPrimaryKey(true);
        table.addColumn(id);
        table.addColumn(UpsertReplacementTest.column("payload", JDBCType.VARCHAR, String.class));
        table.addColumn(UpsertReplacementTest.column("revision", JDBCType.INTEGER, Integer.class));
        table.addColumn(UpsertReplacementTest.column("sequence", JDBCType.INTEGER, Integer.class));
        schema.addTable(table);
        return table;
    }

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
