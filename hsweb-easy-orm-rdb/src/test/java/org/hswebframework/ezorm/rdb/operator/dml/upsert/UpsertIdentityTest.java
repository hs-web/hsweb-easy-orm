package org.hswebframework.ezorm.rdb.operator.dml.upsert;

import org.hswebframework.ezorm.rdb.TestReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.TestSyncSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.SqlRequests;
import org.hswebframework.ezorm.rdb.executor.SyncSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.metadata.*;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.DefaultDatabaseOperator;
import org.hswebframework.ezorm.rdb.supports.h2.*;
import org.hswebframework.ezorm.rdb.supports.mssql.SqlServerSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleSchemaMetadata;
import org.junit.Test;

import java.sql.JDBCType;
import java.util.*;
import java.util.stream.Collectors;

import static org.junit.Assert.*;

public class UpsertIdentityTest {
    @Test
    public void compositeKeysKeepBothRowsAndUpdateOnlyTheCompleteIdentity() {
        for (boolean ordered : List.of(false, true)) {
            for (boolean reactive : List.of(false, true)) {
                var metadata = new RDBDatabaseMetadata(Dialect.H2);
                var schema = new H2SchemaMetadata("PUBLIC");
                metadata.addSchema(schema);
                metadata.setCurrentSchema(schema);
                metadata.addFeature(new TestSyncSqlExecutor(new H2ConnectionProvider()));
                metadata.addFeature(new TestReactiveSqlExecutor(new H2R2dbcConnectionProvider()));
                var database = DefaultDatabaseOperator.of(metadata);
                String table = "identity_" + UUID.randomUUID().toString().replace("-", "");
                var ddl = SqlRequests.of("create table " + table
                    + " (id varchar(32), tenant varchar(32), payload varchar(64), primary key(id,tenant))");
                if (reactive) metadata.findFeatureNow(ReactiveSqlExecutor.ID).execute(ddl).block();
                else metadata.findFeatureNow(SyncSqlExecutor.ID).execute(ddl);
                var declared = schema.newTable(table);
                for (String name : List.of("id", "tenant", "payload")) {
                    var column = UpsertReplacementTest.column(name, JDBCType.VARCHAR, String.class);
                    column.setPrimaryKey(!"payload".equals(name));
                    declared.addColumn(column);
                }
                schema.addTable(declared);
                var seed = database.dml().upsert(table).columns("id", "tenant", "payload")
                    .values("a", "first", "before").values("a", "second", "untouched")
                    .values("b", "first", "other").execute();
                var inserted = reactive ? seed.reactive().block() : seed.sync();
                assertEquals(3, inserted.getAdded());
                assertEquals(0, inserted.getUpdated());
                String next = ordered ? "z-after" : "after";
                var change = database.dml().upsert(table).columns("id", "tenant", "payload")
                    .values("a", "first", next).updateNulls(true);
                if (ordered) change.updateIfNewer("payload").where(where -> where.is("payload", "before"));
                var update = change.execute();
                var saved = reactive ? update.reactive().block() : update.sync();
                assertEquals(0, saved.getAdded());
                assertEquals(1, saved.getUpdated());
                if (ordered) {
                    var stale = database.dml().upsert(table).columns("id", "tenant", "payload")
                        .values("a", "first", "older").where(where -> where.is("payload", next))
                        .updateIfNewer("payload").execute();
                    var rejected = reactive ? stale.reactive().block() : stale.sync();
                    assertEquals(0, rejected.getTotal());
                }
                var query = database.dml().query(table);
                var rows = reactive ? query.fetch(ResultWrappers.lowerCase(ResultWrappers.map())).reactive().collectList().block()
                    : query.fetch(ResultWrappers.lowerCase(ResultWrappers.mapList())).sync();
                assertEquals(3, rows.size());
                assertEquals(Map.of("a@first", next, "a@second", "untouched", "b@first", "other"), rows.stream()
                    .collect(Collectors.toMap(row -> row.get("id") + "@" + row.get("tenant"), row -> row.get("payload"))));
            }
        }
    }

    @Test
    public void mergeProvidersRetainWhereAndMatchEveryPrimaryKey() {
        for (var schema : List.of(new OracleSchemaMetadata("PUBLIC"), new SqlServerSchemaMetadata("dbo"))) {
            for (boolean composite : List.of(false, true)) {
                var executor = new UpsertReplacementTest.Capture();
                var table = table(schema, executor, composite);
                var operator = DefaultUpsertOperator.of(table);
                if (composite) operator.columns("id", "tenant", "payload").values("a", "first", "after");
                else operator.columns("id", "payload").values("a", "after").where(query -> query.is("payload", "before"));
                var saved = operator.execute().sync();
                assertEquals(0, saved.getTotal());
                assertEquals(2, executor.requests.size());
                String sql = executor.requests.get(0).getSql().toLowerCase(Locale.ROOT);
                assertTrue(sql, sql.startsWith("update"));
                if (composite) {
                    int where = sql.indexOf("where");
                    assertFalse(sql, sql.substring(sql.indexOf("set"), where).contains("tenant"));
                    assertTrue(sql, sql.substring(where).contains("tenant"));
                    assertTrue(Arrays.asList(executor.requests.get(1).getParameters()).contains("first"));
                } else assertTrue(Arrays.asList(executor.requests.get(0).getParameters()).contains("before"));
            }
        }
    }

    @Test
    public void incompleteCompositeKeyCannotUpdateExistingRows() {
        var executor = new UpsertReplacementTest.Capture();
        var table = table(new H2SchemaMetadata("PUBLIC"), executor, true);
        DefaultUpsertOperator.of(table).columns("id", "payload").values("a", "new").execute().sync();
        assertEquals(1, executor.requests.size());
        assertTrue(executor.requests.get(0).getSql().startsWith("insert"));
    }

    private static RDBTableMetadata table(RDBSchemaMetadata schema, UpsertReplacementTest.Capture executor, boolean composite) {
        var database = new RDBDatabaseMetadata(schema.getDialect());
        database.addSchema(schema);
        database.setCurrentSchema(schema);
        var table = schema.newTable("identity_test");
        table.addFeature(executor);
        var id = UpsertReplacementTest.column("id", JDBCType.VARCHAR, String.class);
        id.setPrimaryKey(true);
        table.addColumn(id);
        if (composite) {
            var tenant = UpsertReplacementTest.column("tenant", JDBCType.VARCHAR, String.class);
            tenant.setPrimaryKey(true);
            table.addColumn(tenant);
        }
        table.addColumn(UpsertReplacementTest.column("payload", JDBCType.VARCHAR, String.class));
        schema.addTable(table);
        return table;
    }
}
