package org.hswebframework.ezorm.rdb.operator.dml.upsert;

import com.alibaba.fastjson.JSON;
import org.hswebframework.ezorm.core.RuntimeDefaultValue;
import org.hswebframework.ezorm.rdb.TestReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.TestSyncSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.*;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrapper;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.mapping.defaults.SaveResult;
import org.hswebframework.ezorm.rdb.metadata.*;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.DefaultDatabaseOperator;
import org.hswebframework.ezorm.rdb.supports.h2.*;
import org.hswebframework.ezorm.rdb.supports.kingbase.mysql.KingbaseMysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mssql.SqlServerSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlSchemaMetadata;
import org.junit.Test;
import org.reactivestreams.Publisher;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.sql.JDBCType;
import java.util.*;

import static org.junit.Assert.*;

/** Uses only legacy APIs so the same test can also run against the pre-feature baseline. */
public class UpsertDefaultCompatibilityTest {
    @Test
    public void nativeUpsertDispatchesOneRequestPerSubscription() {
        for (var schema : List.of(new PostgresqlSchemaMetadata("public"), new OpengaussSchemaMetadata("public"),
                                  new MysqlSchemaMetadata("ezorm"), new KingbaseMysqlSchemaMetadata("ezorm"),
                                  new OracleSchemaMetadata("PUBLIC"), new SqlServerSchemaMetadata("dbo"))) {
            var database = new RDBDatabaseMetadata(schema.getDialect());
            database.addSchema(schema);
            database.setCurrentSchema(schema);
            var table = schema.newTable("native_upsert");
            var id = column("id", JDBCType.VARCHAR, String.class);
            id.setPrimaryKey(true);
            table.addColumn(id);
            table.addColumn(column("payload", JDBCType.VARCHAR, String.class));
            schema.addTable(table);
            var requests = new ArrayList<SqlRequest>();
            table.addFeature(new Reactive(new Trace(false)) {
                @Override
                public Mono<Integer> update(SqlRequest request) {
                    requests.add(request);
                    return Mono.just(2);
                }
            });
            var save = DefaultUpsertOperator.of(table).columns("id", "payload")
                .values("a", "one").values("b", "two").execute().reactive();
            assertTrue(requests.isEmpty());
            assertEquals(2, save.block().getTotal());
            assertEquals(2, save.block().getTotal());
            assertEquals(schema.getDialect().toString(), 2, requests.size());
            assertNotSame(requests.get(0), requests.get(1));
        }
    }

    @Test
    public void legacyRoutesResultsAndErrorsMatchBetweenSyncAndReactive() {
        for (String dialect : List.of("postgres", "opengauss", "oracle", "mssql", "mysql", "kingbase", "h2")) {
            for (String scenario : List.of("plain", "nulls", "where", "composite", "composite-nulls", "ignore",
                                           "nothing", "native", "typed-null", "generated-id", "no-key", "failure")) {
                String sync = snapshot(dialect, scenario, false);
                assertEquals(dialect + "/" + scenario, sync, snapshot(dialect, scenario, true));
                System.out.println("UPSERT_DEFAULT_COMPAT|" + dialect + "|" + scenario + "|" + sync);
            }
        }
    }

    private static String snapshot(String dialect, String scenario, boolean reactive) {
        RDBSchemaMetadata schema;
        switch (dialect) {
            case "postgres": schema = new PostgresqlSchemaMetadata("public"); break;
            case "opengauss": schema = new OpengaussSchemaMetadata("public"); break;
            case "oracle": schema = new OracleSchemaMetadata("PUBLIC"); break;
            case "mssql": schema = new SqlServerSchemaMetadata("dbo"); break;
            case "mysql": schema = new MysqlSchemaMetadata("ezorm"); break;
            case "kingbase": schema = new KingbaseMysqlSchemaMetadata("ezorm"); break;
            default: schema = new H2SchemaMetadata("PUBLIC");
        }
        var database = new RDBDatabaseMetadata(schema.getDialect());
        database.addSchema(schema);
        database.setCurrentSchema(schema);
        var trace = new Trace("failure".equals(scenario));
        database.addFeature(new Sync(trace));
        database.addFeature(new Reactive(trace));
        var table = schema.newTable("compat_table");
        if (!"no-key".equals(scenario)) {
            var id = column("id", JDBCType.VARCHAR, String.class);
            id.setPrimaryKey(true);
            if ("generated-id".equals(scenario)) id.setDefaultValue((RuntimeDefaultValue) () -> "generated");
            table.addColumn(id);
        }
        if (scenario.startsWith("composite")) {
            var tenant = column("tenant", JDBCType.VARCHAR, String.class);
            tenant.setPrimaryKey(true);
            table.addColumn(tenant);
        }
        table.addColumn(column("payload", JDBCType.VARCHAR, String.class));
        table.addColumn(column("revision", JDBCType.INTEGER, Integer.class));
        schema.addTable(table);
        var operator = DefaultUpsertOperator.of(table);
        if ("generated-id".equals(scenario) || "no-key".equals(scenario)) {
            operator.columns("payload", "revision").values("value", 1);
        } else if (scenario.startsWith("composite")) {
            operator.columns("id", "tenant", "payload", "revision").values("a", "tenant-a", "value", 1);
        } else {
            Object payload = "typed-null".equals(scenario) ? NullValue.of(table.getColumnNow("payload").getType()) : null;
            operator.columns("id", "payload", "revision").values("a", payload, 1);
        }
        if (scenario.contains("nulls")) operator.updateNulls(true);
        if ("where".equals(scenario)) operator.where(query -> query.is("payload", "before"));
        if ("ignore".equals(scenario)) operator.ignoreUpdate("payload");
        if ("nothing".equals(scenario)) operator.doNothingOnConflict(true);
        if ("native".equals(scenario)) operator.nativeConflict(true);
        var outcome = new LinkedHashMap<String, Object>();
        try {
            var result = operator.execute();
            SaveResult saved = reactive ? result.reactive().block() : result.sync();
            outcome.put("added", saved.getAdded());
            outcome.put("updated", saved.getUpdated());
        } catch (RuntimeException error) {
            outcome.put("error", error.getClass().getName() + ":" + error.getMessage());
        }
        outcome.put("sql", trace.requests);
        return JSON.toJSONString(outcome);
    }

    private static RDBColumnMetadata column(String name, JDBCType type, Class<?> javaType) {
        var column = new RDBColumnMetadata();
        column.setName(name);
        column.setAlias(name);
        column.setLength(64);
        column.setType(JdbcDataType.of(type, javaType));
        return column;
    }

    private static class Trace {
        final List<String> requests = new ArrayList<>();
        final boolean failure;
        Trace(boolean failure) { this.failure = failure; }
        void record(SqlRequest request) {
            String sql = request.getSql().replaceAll("\\s+", " ").trim();
            // PostgreSQL emits its unordered conflict-key set in either equivalent order.
            sql = java.util.regex.Pattern.compile("(on conflict\\s*\\()([^)]*)(\\))").matcher(sql)
                .replaceAll(match -> match.group(1) + Arrays.stream(match.group(2).split(","))
                    .map(String::trim).sorted().collect(java.util.stream.Collectors.joining(",")) + match.group(3));
            requests.add(sql + " | " + Arrays.deepToString(request.getParameters()));
        }
        int update(SqlRequest request) {
            record(request);
            if (failure) throw new IllegalStateException("fixture failure");
            // A missing target exercises UPDATE-then-INSERT and its added/updated classification.
            return request.getSql().trim().toLowerCase(Locale.ROOT).startsWith("update") ? 0 : 1;
        }
    }

    private static class Sync implements SyncSqlExecutor {
        final Trace trace;
        Sync(Trace trace) { this.trace = trace; }
        public int update(SqlRequest request) { return trace.update(request); }
        public void execute(SqlRequest request) { trace.record(request); }
        @SuppressWarnings("unchecked")
        public <T, R> R select(SqlRequest request, ResultWrapper<T, R> wrapper) {
            trace.record(request);
            return (R) Collections.emptyList();
        }
    }

    private static class Reactive implements ReactiveSqlExecutor {
        final Trace trace;
        Reactive(Trace trace) { this.trace = trace; }
        public Mono<Integer> update(Publisher<SqlRequest> request) {
            return Flux.from(request).map(trace::update).reduce(0, Integer::sum);
        }
        public Mono<Void> execute(Publisher<SqlRequest> request) { return Flux.from(request).doOnNext(trace::record).then(); }
        public <T> Flux<T> select(Publisher<SqlRequest> request, ResultWrapper<T, ?> wrapper) {
            return Flux.from(request).doOnNext(trace::record).thenMany(Flux.empty());
        }
    }

    @Test
    public void legacyNullOptionsKeepRealRowsAndSaveCounts() {
        for (boolean reactive : List.of(false, true)) {
            var metadata = new RDBDatabaseMetadata(Dialect.H2);
            var schema = new H2SchemaMetadata("PUBLIC");
            metadata.addSchema(schema);
            metadata.setCurrentSchema(schema);
            metadata.addFeature(new TestSyncSqlExecutor(new H2ConnectionProvider()));
            metadata.addFeature(new TestReactiveSqlExecutor(new H2R2dbcConnectionProvider()));
            var database = DefaultDatabaseOperator.of(metadata);
            String table = "compat_" + UUID.randomUUID().toString().replace("-", "");
            var ddl = database.ddl().createOrAlter(table).addColumn("id").primaryKey().varchar(32).commit()
                .addColumn("payload").varchar(64).commit().commit();
            if (reactive) ddl.reactive().block(); else ddl.sync();
            Object[][] inputs = {{"original", false}, {null, false}, {null, true}};
            String[] expected = {"original", "original", null};
            for (int i = 0; i < inputs.length; i++) {
                var save = database.dml().upsert(table).columns("id", "payload").values("a", inputs[i][0])
                    .updateNulls((Boolean) inputs[i][1]).execute();
                SaveResult result = reactive ? save.reactive().block() : save.sync();
                assertEquals(i == 0 ? 1 : 0, result.getAdded());
                assertEquals(i == 0 ? 0 : 1, result.getUpdated());
                var query = database.dml().query(table);
                var row = reactive ? query.fetch(ResultWrappers.lowerCase(ResultWrappers.map())).reactive().blockFirst()
                    : query.fetch(ResultWrappers.lowerCase(ResultWrappers.singleMap())).sync();
                assertEquals(expected[i], row.get("payload"));
            }
        }
    }
}
