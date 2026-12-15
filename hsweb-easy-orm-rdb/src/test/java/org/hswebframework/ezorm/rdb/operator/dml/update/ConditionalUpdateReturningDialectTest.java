package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.TestJdbcReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrapper;
import org.hswebframework.ezorm.rdb.metadata.JdbcDataType;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBDatabaseMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;
import org.hswebframework.ezorm.rdb.supports.h2.H2ConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.kingbase.mysql.KingbaseMysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mssql.SqlServerSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussDialect;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlSchemaMetadata;
import org.junit.Test;
import org.reactivestreams.Publisher;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.sql.JDBCType;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import static org.junit.Assert.*;

public class ConditionalUpdateReturningDialectTest {
    @Test
    public void readsLongTextBeforeReturningRowsToTheCaller() throws Exception {
        var row = Map.<String, Object>of("ezc0", new javax.sql.rowset.serial.SerialClob("first".toCharArray()),
            "ezc1", io.r2dbc.spi.Clob.from(Flux.just("sec", "ond")));
        var decoded = DefaultReactiveConditionalUpdateReturning.returning(row, List.of("firstText", "secondText")).block();
        assertEquals(Map.of("firstText", "first", "secondText", "second"), decoded);
        var failed = io.r2dbc.spi.Clob.from(Flux.error(new IllegalStateException("read failed")));
        assertThrows(IllegalStateException.class, () ->
            DefaultReactiveConditionalUpdateReturning.returning(Map.of("ezc0", failed), List.of("value")).block());
    }

    @Test
    public void executesOracleFallbackInH2CompatibilityMode() throws Exception {
        checkTransaction(new OracleSchemaMetadata("PUBLIC"), Dialect.ORACLE, "Oracle");
    }

    @Test
    public void executesSqlServerFallbackInH2CompatibilityMode() throws Exception {
        checkTransaction(new SqlServerSchemaMetadata("PUBLIC"), Dialect.MSSQL, "MSSQLServer");
    }

    @Test
    public void executesMysqlCompositeKeyFallbackInH2MysqlMode() throws Exception {
        checkTransaction(new MysqlSchemaMetadata("PUBLIC"), Dialect.MYSQL, "MySQL");
    }

    @Test
    public void executesKingbaseMysqlFallbackInH2MysqlMode() throws Exception {
        checkTransaction(new KingbaseMysqlSchemaMetadata("PUBLIC"), Dialect.KINGBASE_MYSQL, "MySQL");
    }

    private void checkTransaction(RDBSchemaMetadata schema, Dialect dialect, String mode) throws Exception {
        var provider = new H2ConnectionProvider();
        try (var connection = provider.getConnection(); var statement = connection.createStatement()) {
            statement.execute("SET MODE " + mode);
            statement.execute("CREATE TABLE SAMPLE (FAMILY VARCHAR(8), ROW_ID VARCHAR(8), DISPLAY_NAME VARCHAR(8), PRIMARY KEY (FAMILY, ROW_ID))");
            statement.execute("INSERT INTO SAMPLE VALUES ('a','1','old'), ('b','1','old'), ('c','1','second')");
            connection.setAutoCommit(false);
            var db = new RDBDatabaseMetadata(dialect);
            db.addFeature(new TestJdbcReactiveSqlExecutor(provider));
            db.addSchema(schema);
            db.setCurrentSchema(schema);
            var table = schema.newTable("SAMPLE");
            column(table, "FAMILY", "family", true);
            column(table, "ROW_ID", "id", true);
            column(table, "DISPLAY_NAME", "displayName", false);
            var candidates = new QueryOperatorParameter();
            candidates.getWhere().add(Term.of("displayName", "eq", "old"));
            var alternate = Term.of("displayName", "eq", "second");
            alternate.setType(Term.Type.or);
            candidates.getWhere().add(alternate);
            var update = new UpdateColumn();
            update.setColumn("displayName");
            update.setValue("new");
            var mutation = new UpdateOperatorParameter();
            mutation.getColumns().add(update);
            var request = new ConditionalUpdateReturningRequest(table, candidates, mutation,
                List.of("family", "id"), List.of("family", "displayName"), 1);
            var operation = table.findFeatureNow(ReactiveConditionalUpdateReturning.ID).execute(request);
            for (String key : List.of("a", "b", "c")) {
                assertEquals(List.of(Map.of("family", key, "displayName", "new")), operation.block());
            }
            assertTrue(operation.block().isEmpty());
            connection.rollback();
            assertEquals("a", operation.block().get(0).get("family"));
            connection.rollback();
        }
    }

    @Test
    public void usesDialectPaginationAndReturnsOnlyTheWinningRows() {
        check(new MysqlSchemaMetadata("test"), Dialect.MYSQL, "limit", 3);
        check(new KingbaseMysqlSchemaMetadata("test"), Dialect.KINGBASE_MYSQL, "limit", 4);
        check(new OpengaussSchemaMetadata("public"), OpengaussDialect.global, "skip locked", 1);
        check(new OracleSchemaMetadata("test"), Dialect.ORACLE, "rownum", 3);
        check(new SqlServerSchemaMetadata("dbo"), Dialect.MSSQL, "fetch", 4);
        check(new PostgresqlSchemaMetadata("public"), Dialect.POSTGRES, "skip locked", 1);
    }

    private void check(RDBSchemaMetadata schema, Dialect dialect, String paging, int calls) {
        var db = new RDBDatabaseMetadata(dialect);
        var executor = new Statements(calls);
        db.addFeature(executor);
        db.addSchema(schema);
        db.setCurrentSchema(schema);
        var table = schema.newTable("sample");
        column(table, "id", "id", true);
        column(table, "display_name", "displayName", false);
        var query = new QueryOperatorParameter();
        query.getWhere().add(Term.of("displayName", "eq", "old"));
        var mutation = new UpdateOperatorParameter();
        var column = new UpdateColumn();
        column.setColumn("displayName");
        column.setValue("new");
        mutation.getColumns().add(column);
        var request = new ConditionalUpdateReturningRequest(table, query, mutation,
            List.of("id"), List.of("displayName"), 2);
        var feature = table.findFeatureNow(ReactiveConditionalUpdateReturning.ID);
        var rows = feature.execute(request).block();
        String selection = executor.statements.get(0).getSql().toLowerCase(Locale.ROOT);
        assertTrue(selection, selection.contains(paging));
        assertEquals(calls, executor.statements.size());
        assertFalse("A full result set must complete normally", executor.cancelled);
        if (calls == 3) {
            assertTrue(selection, selection.contains("for update"));
            assertEquals(List.of(Map.of("displayName", "first"), Map.of("displayName", "second")), rows);
            assertArrayEquals(new Object[]{"new", "old", "a", "b"}, executor.statements.get(1).getParameters());
            executor.statements.clear();
            executor.partial = true;
            assertThrows(IllegalStateException.class, () -> feature.execute(request).block());
            assertEquals("Do not read back or retry a partial write", 2, executor.statements.size());
        } else {
            assertEquals(List.of(Map.of("displayName", "new")), rows);
            if (calls == 4) {
                assertArrayEquals(new Object[]{"new", "old", "a"}, executor.statements.get(1).getParameters());
            }
        }
        column.setColumn("id");
        assertThrows(IllegalArgumentException.class, () -> feature.execute(request).block());
    }

    static void column(RDBTableMetadata table, String name, String alias, boolean key) {
        var column = new RDBColumnMetadata();
        column.setName(name);
        column.setAlias(alias);
        column.setPrimaryKey(key);
        column.setType(JdbcDataType.of(JDBCType.VARCHAR, String.class));
        table.addColumn(column);
    }

    private static final class Statements implements ReactiveSqlExecutor {
        final List<SqlRequest> statements = new ArrayList<>();
        final int calls;
        boolean cancelled;
        boolean partial;

        Statements(int calls) { this.calls = calls; }

        public Mono<Integer> update(Publisher<SqlRequest> requests) {
            return Mono.from(requests).map(request -> {
                statements.add(request);
                if (calls == 3 && !partial) return 2;
                return statements.size() == 2 ? 1 : 0;
            });
        }

        public Mono<Void> execute(Publisher<SqlRequest> requests) { throw new AssertionError(); }

        @SuppressWarnings("unchecked")
        public <T> Flux<T> select(Publisher<SqlRequest> requests, ResultWrapper<T, ?> wrapper) {
            return Mono.from(requests).flatMapMany(request -> {
                statements.add(request);
                if (calls != 1 && statements.size() == 1) {
                    return Flux.just((T) Map.of("EZC0", "a"), (T) Map.of("EZC0", "b"))
                               .doOnCancel(() -> cancelled = true);
                }
                if (calls == 3) {
                    return Flux.just((T) Map.of("ezc0", "second", "ezc1", "b"),
                                     (T) Map.of("ezc0", "first", "ezc1", "a"));
                }
                return Flux.just((T) Map.of("ezc0", "new"));
            });
        }
    }
}
