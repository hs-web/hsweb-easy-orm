package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.hswebframework.ezorm.core.ValueCodec;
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
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.DefaultUpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;
import org.hswebframework.ezorm.rdb.operator.dml.query.SortOrder;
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
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import static org.junit.Assert.*;

public class ConditionalUpdateReturningDialectTest {

    @Test
    public void expressionsResolveAliasesAndEncodeOncePerPhysicalColumn() {
        var schema = new MysqlSchemaMetadata("sample");
        var db = new RDBDatabaseMetadata(Dialect.MYSQL);
        db.addSchema(schema);
        db.setCurrentSchema(schema);
        var table = schema.newTable("SAMPLE");
        column(table, "DISPLAY_NAME", "displayName", false);
        var name = table.getColumnNow("displayName");
        name.setValueCodec(new ValueCodec<Object, Object>() {
            @Override public Object encode(Object value) { return "encoded/" + value; }
            @Override public Object decode(Object value) { return value; }
        });

        var update = new BuildParameterUpdateOperator();
        update.setIfNull("displayName", "a").set("DISPLAY_NAME", "other");
        var builder = DefaultUpdateSqlBuilder.of(table);
        var assignment = builder.assignments(update.getParameter()).toRequest();
        assertArrayEquals(new Object[]{"encoded/a"}, assignment.getParameters());
        assertEquals(1, assignment.getSql().chars().filter(c -> c == '=').count());
        assertTrue(assignment.getSql().contains("COALESCE"));

        var reversed = new BuildParameterUpdateOperator();
        reversed.set("DISPLAY_NAME", "a").setIfNull("displayName", "other");
        var plain = builder.assignments(reversed.getParameter()).toRequest();
        assertArrayEquals(new Object[]{"encoded/a"}, plain.getParameters());
        assertFalse(plain.getSql().contains("COALESCE"));
    }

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
    public void usesDialectPagination() {
        checkSelection(new MysqlSchemaMetadata("test"), Dialect.MYSQL, "limit", "for update");
        checkSelection(new KingbaseMysqlSchemaMetadata("test"), Dialect.KINGBASE_MYSQL, "limit");
        checkSelection(new OpengaussSchemaMetadata("public"), OpengaussDialect.global, "skip locked", "returning");
        checkSelection(new OracleSchemaMetadata("test"), Dialect.ORACLE, "rownum", "skip locked");
        checkSelection(new SqlServerSchemaMetadata("dbo"), Dialect.MSSQL, "fetch");
        checkSelection(new PostgresqlSchemaMetadata("public"), Dialect.POSTGRES, "skip locked", "returning");
    }

    private void checkSelection(RDBSchemaMetadata schema, Dialect dialect, String... fragments) {
        var sql = new Statements();
        var request = request(schema, dialect, sql, 2);
        var feature = request.table().findFeatureNow(ReactiveConditionalUpdateReturning.ID);
        sql.rows.add(List.of());
        assertTrue(feature.execute(request).block().isEmpty());
        assertEquals(1, sql.statements.size());
        String selection = sql.statements.get(0).getSql().toLowerCase(Locale.ROOT);
        for (String fragment : fragments) assertTrue(selection, selection.contains(fragment));
        request.mutation().getColumns().iterator().next().setColumn("id");
        assertThrows(IllegalArgumentException.class, () -> feature.execute(request).block());
    }

    @Test
    public void laterBatchFailureLeavesEarlierUpdatesInTheSameTransaction() throws Exception {
        var provider = new H2ConnectionProvider();
        try (var connection = provider.getConnection(); var statement = connection.createStatement()) {
            statement.execute("SET MODE MySQL");
            statement.execute("CREATE TABLE SAMPLE (ROW_ID VARCHAR(8) PRIMARY KEY, DISPLAY_NAME VARCHAR(8), " +
                              "CHECK (ROW_ID <> '11001' OR DISPLAY_NAME = 'old'))");
            statement.execute("INSERT INTO SAMPLE SELECT X, 'old' FROM SYSTEM_RANGE(10001,11001)");
            connection.setAutoCommit(false);
            var request = request(new MysqlSchemaMetadata("PUBLIC"), Dialect.MYSQL,
                                  new TestJdbcReactiveSqlExecutor(provider), 1001);
            var operation = request.table().findFeatureNow(ReactiveConditionalUpdateReturning.ID).execute(request);
            var failure = assertThrows(RuntimeException.class, operation::block);
            assertTrue(reactor.core.Exceptions.unwrap(failure) instanceof java.sql.SQLException);
            try (var rows = statement.executeQuery("SELECT COUNT(*) FROM SAMPLE WHERE DISPLAY_NAME = 'new'")) {
                assertTrue(rows.next());
                assertEquals(1000, rows.getInt(1));
            }
            connection.rollback();
            try (var rows = statement.executeQuery("SELECT COUNT(*) FROM SAMPLE WHERE DISPLAY_NAME = 'old'")) {
                assertTrue(rows.next());
                assertEquals(1001, rows.getInt(1));
            }
        }
    }

    @Test
    public void onlyReturnsWinnersAndFinishesReadingAFullPage() {
        var sql = new Statements();
        var request = request(new SqlServerSchemaMetadata("dbo"), Dialect.MSSQL, sql, 2);
        sql.rows.add(List.of(Map.of("EZC0", "a"), Map.of("EZC0", "b")));
        sql.counts.addAll(List.of(1, 0));
        sql.rows.add(List.of(Map.of("ezc0", "new")));
        var rows = request.table().findFeatureNow(ReactiveConditionalUpdateReturning.ID).execute(request).block();
        assertEquals(List.of(Map.of("displayName", "new")), rows);
        assertFalse(sql.cancelled);
        assertEquals(4, sql.statements.size());
        assertArrayEquals(new Object[]{"new", "old", "a"}, sql.statements.get(1).getParameters());
    }

    @Test
    public void partitionsActualKeysAndRejectsInconsistentResultsWithoutRetry() {
        var sql = new Statements();
        var request = request(new MysqlSchemaMetadata("test"), Dialect.MYSQL, sql, 4096);
        var operation = request.table().findFeatureNow(ReactiveConditionalUpdateReturning.ID).execute(request);
        var keys = List.of(Map.of("EZC0", "a"), Map.of("EZC0", "b"));
        var a = Map.of("ezc0", "first", "ezc1", "a");
        var b = Map.of("ezc0", "second", "ezc1", "b");
        sql.rows.add(keys);
        sql.counts.add(2);
        sql.rows.add(List.of(b, a));
        assertEquals(List.of(Map.of("displayName", "first"), Map.of("displayName", "second")), operation.block());
        assertEquals(3, sql.statements.size());
        assertArrayEquals(new Object[]{"new", "old", "a", "b"}, sql.statements.get(1).getParameters());

        sql.rows.add(keys);
        sql.counts.add(1);
        assertThrows(IllegalStateException.class, operation::block);
        assertEquals(5, sql.statements.size());
        for (var invalid : List.of(List.of(a), List.of(a, a), List.of(a, Map.of("ezc0", "other", "ezc1", "c")))) {
            sql.rows.add(keys);
            sql.counts.add(2);
            sql.rows.add(invalid);
            assertThrows(IllegalStateException.class, operation::block);
        }
    }

    private ConditionalUpdateReturningRequest request(RDBSchemaMetadata schema, Dialect dialect,
                                                       ReactiveSqlExecutor sql, int limit) {
        var db = new RDBDatabaseMetadata(dialect);
        db.addFeature(sql);
        db.addSchema(schema);
        db.setCurrentSchema(schema);
        var table = schema.newTable("SAMPLE");
        column(table, "ROW_ID", "id", true);
        column(table, "DISPLAY_NAME", "displayName", false);
        var query = new QueryOperatorParameter();
        query.getWhere().add(Term.of("displayName", "eq", "old"));
        query.getOrderBy().add(SortOrder.asc("ROW_ID"));
        var mutation = new UpdateOperatorParameter();
        var column = new UpdateColumn();
        column.setColumn("displayName");
        column.setValue("new");
        mutation.getColumns().add(column);
        return new ConditionalUpdateReturningRequest(table, query, mutation,
            List.of("id"), List.of("displayName"), limit);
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
        final ArrayDeque<List<Map<String, String>>> rows = new ArrayDeque<>();
        final ArrayDeque<Integer> counts = new ArrayDeque<>();
        boolean cancelled;

        public Mono<Integer> update(Publisher<SqlRequest> requests) {
            return Mono.from(requests).doOnNext(statements::add).map(ignored -> counts.remove());
        }

        public Mono<Void> execute(Publisher<SqlRequest> requests) { throw new AssertionError(); }

        @SuppressWarnings("unchecked")
        public <T> Flux<T> select(Publisher<SqlRequest> requests, ResultWrapper<T, ?> wrapper) {
            return Mono.from(requests).doOnNext(statements::add)
                       .flatMapMany(ignored -> Flux.fromIterable(rows.remove()))
                       .map(row -> (T) row)
                       .doOnCancel(() -> cancelled = true);
        }
    }
}
