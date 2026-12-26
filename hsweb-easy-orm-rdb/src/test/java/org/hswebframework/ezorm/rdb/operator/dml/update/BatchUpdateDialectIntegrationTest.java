package org.hswebframework.ezorm.rdb.operator.dml.update;

import lombok.Getter;
import lombok.Setter;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.core.param.TermType;
import org.hswebframework.ezorm.rdb.ConnectionProvider;
import org.hswebframework.ezorm.rdb.events.ContextKey;
import org.hswebframework.ezorm.rdb.events.EventContext;
import org.hswebframework.ezorm.rdb.events.EventType;
import org.hswebframework.ezorm.rdb.events.ContextKeys;
import org.hswebframework.ezorm.rdb.mapping.DSLUpdate;
import org.hswebframework.ezorm.rdb.events.EventListener;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.jdbc.JdbcSyncSqlExecutor;
import org.hswebframework.ezorm.rdb.mapping.EntityColumnMapping;
import org.hswebframework.ezorm.rdb.mapping.MappingFeatureType;
import org.hswebframework.ezorm.rdb.mapping.defaults.DefaultSyncRepository;
import org.hswebframework.ezorm.rdb.mapping.events.MappingContextKeys;
import org.hswebframework.ezorm.rdb.mapping.events.MappingEventTypes;
import org.hswebframework.ezorm.rdb.mapping.jpa.JpaEntityTableMetadataParser;
import org.hswebframework.ezorm.rdb.mapping.wrapper.EntityResultWrapper;
import org.hswebframework.ezorm.rdb.metadata.RDBDatabaseMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.DefaultDatabaseOperator;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.NativeSql;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.BatchUpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.DefaultBatchUpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.supports.h2.H2ConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.h2.H2SchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.kingbase.mysql.KingbaseMysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mssql.MSSQLConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.mssql.SqlServerSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mysql.Mysql57ConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.mysql.Mysql8ConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussDialect;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlSchemaMetadata;
import org.junit.Assume;
import org.junit.Test;
import org.testcontainers.containers.GenericContainer;
import org.testcontainers.containers.wait.strategy.Wait;
import org.testcontainers.utility.DockerImageName;

import javax.persistence.Column;
import javax.persistence.Id;
import javax.persistence.Table;
import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.SQLException;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.function.Function;
import java.util.function.Supplier;

import static org.junit.Assert.*;

public class BatchUpdateDialectIntegrationTest {

    @Test
    public void postgres() throws Exception {
        verify(new PostgresqlConnectionProvider(), new PostgresqlSchemaMetadata("public"), Dialect.POSTGRES, "FROM (VALUES");
    }

    @Test
    public void mysql57() throws Exception {
        verify(new Mysql57ConnectionProvider(), new MysqlSchemaMetadata("ezorm"), Dialect.MYSQL, "UNION ALL");
    }

    @Test
    public void mysql8() throws Exception {
        verify(new Mysql8ConnectionProvider(), new MysqlSchemaMetadata("ezorm"), Dialect.MYSQL, "UNION ALL");
    }

    @Test
    public void sqlServer() throws Exception {
        verify(new MSSQLConnectionProvider(), new SqlServerSchemaMetadata("dbo"), Dialect.MSSQL, "JOIN (VALUES");
    }

    @Test
    public void openGauss() throws Exception {
        verify(new OpengaussConnectionProvider(), new OpengaussSchemaMetadata("gaussdb"), OpengaussDialect.global, "FROM (VALUES");
    }

    @Test
    public void portableDialect() throws Exception {
        verify(new H2ConnectionProvider(), new H2SchemaMetadata("PUBLIC"), Dialect.H2, "CASE");
    }

    private void verify(ConnectionProvider provider, RDBSchemaMetadata schema,
                        Dialect dialect, String nativeSql) throws Exception {
        try (var connection = provider.getConnection()) {
            verify(connection, schema, dialect, nativeSql);
        }
    }

    @Test
    public void oracle() throws Exception {
        String image = System.getProperty("test.oracle.free.image");
        if (image == null) {
            var provider = new OracleConnectionProvider();
            var connection = provider.getConnection();
            try {
                verify(connection, new OracleSchemaMetadata("SYSTEM"), Dialect.ORACLE, "MERGE INTO");
            } finally {
                provider.releaseConnect(connection);
            }
            return;
        }
        String password = password();
        try (var container = new GenericContainer<>(DockerImageName.parse(image))
            .withEnv("ORACLE_PASSWORD", password)
            .withExposedPorts(1521)
            .waitingFor(Wait.forLogMessage(".*DATABASE IS READY TO USE!.*", 1))
            .withStartupTimeout(Duration.ofMinutes(3))) {
            container.start();
            String url = "jdbc:oracle:thin:@//" + container.getHost() + ":" + container.getMappedPort(1521) + "/FREEPDB1";
            try (var connection = DriverManager.getConnection(url, "SYSTEM", password)) {
                verify(connection, new OracleSchemaMetadata("SYSTEM"), Dialect.ORACLE, "MERGE INTO");
            }
        }
    }

    @Test
    public void kingbaseMysql() throws Exception {
        String image = System.getProperty("test.kingbase.image");
        Assume.assumeNotNull(image);
        String password = password();
        try (var container = new GenericContainer<>(DockerImageName.parse(image))
            .withEnv("DB_MODE", "mysql")
            .withEnv("DB_USER", "ezorm")
            .withEnv("DB_PASSWORD", password)
            .withEnv("NEED_START", "yes")
            .withExposedPorts(54321)
            .waitingFor(Wait.forSuccessfulCommand("sys_isready -q -h 127.0.0.1 -p 54321 -U ezorm -d test"))
            .withStartupTimeout(Duration.ofMinutes(2))) {
            container.start();
            String url = "jdbc:postgresql://" + container.getHost() + ":" + container.getMappedPort(54321) + "/test";
            try (var connection = DriverManager.getConnection(url, "ezorm", password);
                 var statement = connection.createStatement()) {
                try (var row = statement.executeQuery("SELECT version()")) {
                    assertTrue(row.next());
                    System.out.println(row.getString(1));
                    assertTrue(row.getString(1).contains("KingbaseES"));
                }
                try (var row = statement.executeQuery("SHOW database_mode")) {
                    assertTrue(row.next());
                    assertEquals("mysql", row.getString(1).toLowerCase(java.util.Locale.ROOT));
                }
                verify(connection, new KingbaseMysqlSchemaMetadata("public"), Dialect.KINGBASE_MYSQL, "AS t JOIN");
            }
        }
    }

    private static String password() {
        return "Db9" + UUID.randomUUID().toString().replace("-", "").substring(0, 16);
    }

    @Getter
    @Setter
    @Table(name = "ez_batch_events")
    public static class Row {
        @Id @Column(name = "id") private String rowId;
        @Column private String label;
        @Column private String note;
        @Column private Integer amount;

        static Row patch(String id, String value) {
            Row row = new Row();
            row.rowId = id;
            row.label = value;
            return row;
        }
    }

    @Getter
    @Setter
    @Table(name = "ez_batch_numeric")
    public static class NumericRow {
        @Id @Column private Integer id;
        @Column private Integer amount;
    }

    private void verify(Connection connection, RDBSchemaMetadata schema, Dialect dialect, String nativeSql) throws Exception {
        var database = new RDBDatabaseMetadata(dialect);
        database.addSchema(schema);
        database.setCurrentSchema(schema);
        var updates = new ArrayList<String>();
        var reads = new ArrayList<String>();
        database.addFeature(new JdbcSyncSqlExecutor() {
            @Override
            public Connection getConnection(SqlRequest request) {
                if (request.getSql().stripLeading().regionMatches(true, 0, "SELECT", 0, 6)) reads.add(request.getSql());
                else updates.add(request.getSql());
                return connection;
            }

            @Override
            public void releaseConnection(Connection ignored, SqlRequest request) {
                // 使用调用方事务，整个用例共享一个连接。
            }
        });
        var parser = new JpaEntityTableMetadataParser();
        parser.setDatabaseMetadata(database);
        var table = parser.parseTableMetadata(Row.class).orElseThrow();
        schema.addTable(table);
        var wrapper = new EntityResultWrapper<>(Row::new);
        wrapper.setMapping(table.<EntityColumnMapping>findFeatureNow(
            MappingFeatureType.columnPropertyMapping.createFeatureId(Row.class)));
        var repository = new DefaultSyncRepository<Row, String>(
            DefaultDatabaseOperator.of(database), table, Row.class, wrapper);

        var events = new ArrayList<String>();
        EventListener listener = (type, context) -> {
            if (type == MappingEventTypes.update_before) {
                events.add("before");
                var values = context.get(ContextKey.<Function<Object, Map<String, Object>>>of(
                    MappingContextKeys.BATCH_UPDATE_VALUES)).orElseThrow();
                var a = values.apply(Row.patch("a", null));
                switch (a.get("label").toString()) {
                    case "excluded" -> context.get(ContextKeys.<DSLUpdate<?, ?>>source()).orElseThrow().excludes("note");
                    case "sparse" -> a.put("note", "prepared");
                    case "restricted" -> context.get(MappingContextKeys.update).orElseThrow()
                        .where(Term.of("note", TermType.eq, "two"));
                    case "reject" -> throw new IllegalStateException("reject");
                }
            } else if (type == MappingEventTypes.update_after && context.get(MappingContextKeys.error).isEmpty()) {
                events.add("after");
            }
        };

        try (var sql = connection.createStatement()) {
            sql.execute("CREATE TABLE ez_batch_events (id varchar(32) primary key, label varchar(64), note varchar(32), amount integer)");
            boolean autoCommit = connection.getAutoCommit();
            try {
                connection.setAutoCommit(false);
                // 普通字符串主键必须服从目标列的排序规则。单个输入没有相互冲突的风险。
                assertEquals(0, repository.updateById(List.of(Row.patch("missing", "none"))));
                assertTrue(reads.isEmpty());
                if (dialect == Dialect.H2) {
                    // 声明精确比较的 VARCHAR 以及标准整数主键，可以直接写入。
                    var id = table.getColumn("id").orElseThrow();
                    id.setExactString(true);
                    assertEquals(0, repository.updateById(List.of(Row.patch("a", "x"), Row.patch("A", "y"))));
                    id.setExactString(false);
                    var numeric = parser.parseTableMetadata(NumericRow.class).orElseThrow();
                    schema.addTable(numeric);
                    var numbers = new EntityResultWrapper<>(NumericRow::new);
                    numbers.setMapping(numeric.<EntityColumnMapping>findFeatureNow(
                        MappingFeatureType.columnPropertyMapping.createFeatureId(NumericRow.class)));
                    var integers = new DefaultSyncRepository<NumericRow, Integer>(
                        DefaultDatabaseOperator.of(database), numeric, NumericRow.class, numbers);
                    sql.execute("CREATE TABLE ez_batch_numeric (id integer primary key, amount integer)");
                    sql.execute("INSERT INTO ez_batch_numeric VALUES (1, 0), (2, 0)");
                    var first = new NumericRow();
                    first.id = 1;
                    var second = new NumericRow();
                    second.id = 2;
                    assertEquals(3, integers.updateById(List.of(first, second, first),
                        (row, set) -> set.increment(NumericRow::getAmount, 1)));
                    assertTrue(reads.toString(), reads.isEmpty());
                    try (var counts = sql.executeQuery("SELECT amount FROM ez_batch_numeric ORDER BY id")) {
                        assertTrue(counts.next());
                        assertEquals(2, counts.getInt(1));
                        assertTrue(counts.next());
                        assertEquals(1, counts.getInt(1));
                    }
                    sql.execute("DROP TABLE ez_batch_numeric");
                }
                updates.clear();
                for (boolean snapshot : new boolean[]{false, true}) {
                    if (snapshot) table.addFeature(new SnapshotListener(events));
                    for (int size : new int[]{1_000, 10_000}) {
                        verifyBatches(connection, repository, updates, reads, nativeSql, size, snapshot);
                        assertEquals(snapshot ? size / 200 * 8 : 0, events.size());
                        if (snapshot && dialect == Dialect.MSSQL) {
                            assertTrue(reads.stream().allMatch(query ->
                                query.contains("IN (SELECT v.k FROM (VALUES") &&
                                    query.chars().filter(ch -> ch == '?').count() == 200));
                            if (size == 10_000) {
                                var ids = java.util.stream.IntStream.range(5000, 5200).mapToObj(i -> "row" + i).toList();
                                assertEquals(ids.size(), repository.createQuery().where().in("id", ids).fetch().size());
                                String ordinary = reads.get(reads.size() - 1);
                                assertFalse(ordinary.contains("VALUES"));
                                SqlServerSnapshotPlan.compare(connection, ids, ordinary, reads.get(0));
                            }
                        }
                        connection.rollback();
                        events.clear();
                        updates.clear();
                    }
                }
                table.addFeature((EventListener) (type, context) -> {
                    if (type == MappingEventTypes.update_before) events.add("before");
                    if (type == MappingEventTypes.update_after) events.add("after");
                });
                sql.execute("INSERT INTO ez_batch_events (id,label,note) VALUES ('a','old','one')");
                sql.execute("INSERT INTO ez_batch_events (id,label,note) VALUES ('b','old','two')");
                connection.commit();
                var pair = List.of(Row.patch("a", null), Row.patch("b", null));
                assertThrows(IllegalArgumentException.class, () -> repository.updateById(pair, (row, set) ->
                    set.setIfNull(Row::getAmount, new UpdateAssignments.Increment(1))));
                assertThrows(IllegalArgumentException.class, () ->
                    repository.updateById(pair, (row, set) -> set.setNull(Row::getRowId)));
                assertTrue(updates.isEmpty());
                assertEquals(2, repository.updateById(pair, (row, set) -> {
                    if ("a".equals(row.rowId)) {
                        set.increment(Row::getAmount, 1).setNull(Row::getNote);
                    } else {
                        set.set(Row::getAmount, 7).set(Row::getNote, "B");
                    }
                }));
                assertEquals(1, updates.size());
                assertTrue(updates.get(0).contains("CASE"));
                try (var rows = sql.executeQuery("SELECT amount, note FROM ez_batch_events ORDER BY id")) {
                    assertTrue(rows.next());
                    assertNull(rows.getObject(1));
                    assertNull(rows.getString(2));
                    assertTrue(rows.next());
                    assertEquals(7, rows.getInt(1));
                    assertEquals("B", rows.getString(2));
                }
                connection.rollback();
                updates.clear();
                sql.executeUpdate("UPDATE ez_batch_events SET amount = 9 WHERE id = 'a'");
                assertEquals(2, repository.updateById(pair, (row, set) -> set.setIfNull(Row::getAmount,
                    NativeSql.of("COALESCE(amount, ?) + ?", 3, 4))));
                assertTrue(updates.get(0), updates.get(0).contains(nativeSql));
                assertEquals(2, repository.updateById(pair, (row, set) -> set.set(Row::getAmount,
                    "a".equals(row.rowId) ? 6 : NativeSql.of("amount + ?", 2))));
                assertTrue(updates.get(1).contains("CASE"));
                try (var rows = sql.executeQuery("SELECT amount FROM ez_batch_events ORDER BY id")) {
                    assertTrue(rows.next());
                    assertEquals(6, rows.getInt(1));
                    assertTrue(rows.next());
                    assertEquals(9, rows.getInt(1));
                }
                connection.rollback();
                events.clear();
                updates.clear();
                // 由列自身的比较规则判定别名。相等时必须串行执行，不相等时不得误合并。
                boolean sameKey;
                try (var result = sql.executeQuery("SELECT id FROM ez_batch_events WHERE id = 'A'")) {
                    sameKey = result.next();
                }
                if (dialect == Dialect.MSSQL) {
                    var builder = table.findFeatureNow(BatchUpdateSqlBuilder.ID);
                    var key = table.getColumn("id").orElseThrow();
                    var term = builder.snapshotTerm(key, List.of("a", "a", "A", "missing", "b"));
                    var matches = repository.createQuery().accept(term).and("id", "a").fetch();
                    assertEquals(1, matches.size());
                    assertEquals("a", matches.get(0).rowId);
                    assertEquals(1, repository.createQuery().accept(builder.snapshotTerm(key, List.of("a"))).fetch().size());
                    assertFalse(reads.get(reads.size() - 1).contains("VALUES"));
                }
                if (sameKey) {
                    table.addFeature((EventListener) (type, context) -> {
                        if (type != MappingEventTypes.update_before) return;
                        var rows = context.get(ContextKey.<Function<Object, Map<String, Object>>>of(
                            MappingContextKeys.BATCH_UPDATE_VALUES)).orElseThrow();
                        assertNotNull(rows.apply(Row.patch("a", null)).get("label"));
                    });
                    assertEquals(1, repository.updateById(List.of(Row.patch("A", "alias"))));
                    assertEquals("alias", repository.findById("a").orElseThrow().label);
                }
                if (!sameKey) sql.executeUpdate("INSERT INTO ez_batch_events (id, label, amount) VALUES ('A','upper',1)");
                sql.executeUpdate("UPDATE ez_batch_events SET amount=1");
                assertEquals(2, repository.updateById(List.of(Row.patch("a", "one"), Row.patch("A", "two")),
                    (row, set) -> set.increment(Row::getAmount, 1)));
                var actual = repository.findById("a").orElseThrow();
                assertEquals(sameKey ? "two" : "one", actual.label);
                assertEquals(Integer.valueOf(sameKey ? 3 : 2), actual.amount);
                assertEquals("two", repository.findById("A").orElseThrow().label);
                connection.rollback();
                table.addFeature(listener);
                var excluded = Row.patch("a", "excluded");
                excluded.note = "ignored";
                assertEquals(2, repository.updateById(List.of(excluded, Row.patch("b", "B")),
                    (row, set) -> set.set(Row::getNote, NativeSql.of("?", "ignored"))));
                assertFalse(updates.get(updates.size() - 1).toLowerCase().contains("note"));
                assertRows(connection, "excluded", "one", "B");
                connection.rollback();
                events.clear();
                updates.clear();
                var a = Row.patch("a", "a's");
                var b = Row.patch("b", "new");
                a.note = "first";
                b.note = "two";
                var missing = Row.patch("gone", "absent");
                missing.note = "absent";
                assertEquals(2, repository.updateById(List.of(b, a, missing)));
                assertTrue(updates.get(0), updates.get(0).contains(nativeSql));
                assertFalse(updates.get(0).contains("a's"));
                assertRows(connection, "a's", "first", "new");
                assertEquals(2, repository.updateById(List.of(Row.patch("a", "sparse"), Row.patch("b", "B"))));
                assertRows(connection, "sparse", "prepared", "B");
                assertEquals(1, repository.updateById(List.of(Row.patch("a", "restricted"), Row.patch("b", "allowed"))));
                assertRows(connection, "sparse", "prepared", "allowed");
                assertTrue(updates.get(1).contains("CASE"));
                assertTrue(updates.get(2).contains("CASE"));
                assertEquals(List.of("before", "after", "before", "after", "before", "after"), events);

                assertThrows(IllegalStateException.class, () -> repository.updateById(List.of(Row.patch("a", "reject"))));
                assertEquals(3, updates.size());
                connection.rollback();
                assertRows(connection, "old", "one", "old");
                if (dialect == Dialect.H2) {
                    // 一次 Prepare 把两行的 CASE 从 6 个参数增至 8 个，物理拆分不重复发布事件。
                    table.addFeature(new DefaultBatchUpdateSqlBuilder() {
                        @Override
                        public int maxParameters() {
                            return 6;
                        }
                    });
                    events.clear();
                    updates.clear();
                    assertEquals(2, repository.updateById(List.of(Row.patch("a", "sparse"), Row.patch("b", "B"))));
                    assertEquals(2, updates.size());
                    assertEquals(List.of("before", "after"), events);
                    assertRows(connection, "sparse", "prepared", "B");
                    connection.rollback();

                    // 多参数 SQL 在 Prepare 后按真实参数量拆分，逻辑批次的事件不重复。
                    events.clear();
                    updates.clear();
                    assertEquals(2, repository.updateById(List.of(Row.patch("a", "A"), Row.patch("b", "B")),
                        (row, set) -> set.set(Row::getAmount, NativeSql.of("COALESCE(amount, ?) + ?", 1, 2))));
                    assertEquals(2, updates.size());
                    assertEquals(List.of("before", "after"), events);
                    connection.rollback();

                    table.getColumn("note").orElseThrow().setDefaultValue(
                        org.hswebframework.ezorm.core.DefaultValue.runtime("generated"));
                    var explicit = Row.patch("b", "B");
                    explicit.note = "explicit";
                    repository.save(List.of(Row.patch("a", "A"), explicit, Row.patch("new", "created")));
                    assertEquals("one", repository.findById("a").orElseThrow().note);
                    assertEquals("explicit", repository.findById("b").orElseThrow().note);
                    assertEquals("generated", repository.findById("new").orElseThrow().note);
                }
            } finally {
                connection.rollback();
                connection.setAutoCommit(autoCommit);
                sql.execute("DROP TABLE ez_batch_events");
            }
        }
    }

    private static final class SnapshotListener implements EventListener {
        private final List<String> events;

        private SnapshotListener(List<String> events) {
            this.events = events;
        }

        @Override
        public boolean requiresBatchUpdateSnapshot(Class<?> entityType) {
            return entityType == Row.class;
        }

        @Override
        public void onEvent(EventType type, EventContext context) {
            if (type == MappingEventTypes.update_before) {
                var snapshot = context.get(ContextKey.<Supplier<List<Object>>>of(
                    MappingContextKeys.BATCH_UPDATE_SNAPSHOT)).orElseThrow().get();
                assertEquals(200, snapshot.size());
                var values = context.get(ContextKey.<Function<Object, Map<String, Object>>>of(
                    MappingContextKeys.BATCH_UPDATE_VALUES)).orElseThrow();
                for (var row : snapshot) {
                    assertNotNull(((Row) row).rowId);
                    assertNotNull(values.apply(row));
                }
                events.add("before");
            }
            if (type == MappingEventTypes.update_after) events.add("after");
        }
    }

    private void verifyBatches(Connection connection, DefaultSyncRepository<Row, String> repository,
                               List<String> updates, List<String> reads, String nativeSql, int size, boolean snapshot) throws SQLException {
        var patches = new ArrayList<Row>(size);
        try (var seed = connection.prepareStatement("INSERT INTO ez_batch_events (id) VALUES (?)")) {
            for (int i = 0; i < size; i++) {
                String id = "row" + i;
                seed.setString(1, id);
                seed.addBatch();
                var patch = Row.patch(id, id);
                patch.note = "updated";
                patches.add(patch);
            }
            seed.executeBatch();
        }

        reads.clear();
        long start = System.nanoTime();
        assertEquals(size, repository.updateById(patches));
        long elapsed = System.nanoTime() - start;
        System.out.printf("%s rows=%d updates=%d elapsed=%.2fms reads=%d%n",
            dialectName(connection), size, updates.size(), elapsed / 1e6, reads.size());
        assertEquals(size / 200, reads.size());
        assertEquals(size / 200, updates.size());
        assertTrue(updates.stream().allMatch(sql -> sql.contains(nativeSql)));
        try (var sql = connection.createStatement();
             var rows = sql.executeQuery("SELECT count(*) FROM ez_batch_events WHERE label = id AND note = 'updated'")) {
            assertTrue(rows.next());
            assertEquals(size, rows.getInt(1));
        }

        updates.clear(); reads.clear();
        try (var sql = connection.createStatement()) {
            sql.executeUpdate("UPDATE ez_batch_events SET amount = 5, label = NULL WHERE id <> 'row0'");
            sql.executeUpdate("UPDATE ez_batch_events SET amount = 5, label = 'keep' WHERE id = 'row0'");
        }
        start = System.nanoTime();
        assertEquals(size, repository.updateById(patches, (row, set) -> set
            .increment(Row::getAmount, delta(row.rowId))
            .setIfNull(Row::getLabel, row.rowId)
            .setNull(Row::getNote)));
        elapsed = System.nanoTime() - start;
        System.out.printf("%s expressions rows=%d updates=%d elapsed=%.2fms reads=%d%n",
            dialectName(connection), size, updates.size(), elapsed / 1e6, reads.size());
        assertEquals(size / 200, reads.size());
        assertEquals(size / 200, updates.size());
        assertTrue(updates.stream().allMatch(sql -> sql.contains(nativeSql) && sql.contains("COALESCE")));
        try (var sql = connection.createStatement();
             var rows = sql.executeQuery("SELECT id, label, note, amount FROM ez_batch_events")) {
            int count = 0;
            while (rows.next()) {
                String id = rows.getString(1);
                assertEquals(id.equals("row0") ? "keep" : id, rows.getString(2));
                assertNull(rows.getString(3));
                assertEquals(5 + delta(id), rows.getInt(4));
                count++;
            }
            assertEquals(size, count);
        }

        for (boolean mixed : new boolean[]{false, true}) {
            // 两组从相同数据开始。空行命中 COALESCE 分支，校验每行两个参数的位置。
            try (var sql = connection.createStatement()) {
                sql.executeUpdate("UPDATE ez_batch_events SET amount = 5, label = NULL, note = NULL");
                sql.executeUpdate("UPDATE ez_batch_events SET amount = NULL WHERE id IN ('row0', 'row2')");
            }
            updates.clear(); reads.clear();
            start = System.nanoTime();
            assertEquals(size, repository.updateById(patches, (row, set) -> {
                int delta = delta(row.rowId);
                set.set(Row::getAmount, mixed && delta % 2 == 0
                    ? NativeSql.of("amount + ?", delta)
                    : NativeSql.of("COALESCE(amount, ?) + ?", 100 + delta, delta));
            }));
            elapsed = System.nanoTime() - start;
            System.out.printf("%s %s %s rows=%d updates=%d elapsed=%.2fms reads=%d%n",
                dialectName(connection), snapshot ? "snapshot" : "keys", mixed ? "mixed" : "uniform",
                size, updates.size(), elapsed / 1e6, reads.size());
            assertTrue(reads.stream().allMatch(sql -> sql.contains("input_pos") != snapshot));
            assertEquals(size / 200, reads.size());
            assertEquals(size / 200, updates.size());
            assertTrue(updates.stream().allMatch(sql ->
                sql.contains(mixed ? "CASE" : nativeSql) && sql.contains("COALESCE")));
            try (var sql = connection.createStatement();
                 var rows = sql.executeQuery("SELECT id, label, note, amount FROM ez_batch_events")) {
                int count = 0;
                while (rows.next()) {
                    String id = rows.getString(1);
                    assertEquals(id, rows.getString(2));
                    assertEquals("updated", rows.getString(3));
                    int original = id.equals("row0") || id.equals("row2") ? 100 + delta(id) : 5;
                    assertEquals(original + delta(id), rows.getInt(4));
                    count++;
                }
                assertEquals(size, count);
            }
        }
    }

    private static int delta(String id) {
        return Integer.parseInt(id.substring(3)) % 9 + 1;
    }

    private String dialectName(Connection connection) throws SQLException {
        var metadata = connection.getMetaData();
        return metadata.getDatabaseProductName() + " " + metadata.getDatabaseProductVersion().lines().findFirst().orElse("");
    }

    private void assertRows(Connection connection, String labelA, String noteA, String labelB) throws SQLException {
        try (var sql = connection.createStatement();
             var rows = sql.executeQuery("SELECT label, note FROM ez_batch_events ORDER BY id")) {
            assertTrue(rows.next());
            assertEquals(labelA, rows.getString(1));
            assertEquals(noteA, rows.getString(2));
            assertTrue(rows.next());
            assertEquals(labelB, rows.getString(1));
            assertEquals("two", rows.getString(2));
            assertFalse(rows.next());
        }
    }
}
