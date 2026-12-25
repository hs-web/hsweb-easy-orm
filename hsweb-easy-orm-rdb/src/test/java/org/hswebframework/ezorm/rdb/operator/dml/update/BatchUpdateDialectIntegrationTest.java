package org.hswebframework.ezorm.rdb.operator.dml.update;

import lombok.Getter;
import lombok.Setter;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.core.param.TermType;
import org.hswebframework.ezorm.rdb.events.ContextKey;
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
import org.hswebframework.ezorm.rdb.supports.kingbase.mysql.KingbaseMysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleSchemaMetadata;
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
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.function.Function;

import static org.junit.Assert.*;

public class BatchUpdateDialectIntegrationTest {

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
        @Id @Column private String id;
        @Column private String label;
        @Column private String note;

        static Row patch(String id, String value) {
            Row row = new Row();
            row.id = id;
            row.label = value;
            return row;
        }
    }

    private void verify(Connection connection, RDBSchemaMetadata schema, Dialect dialect, String nativeSql) throws Exception {
        var database = new RDBDatabaseMetadata(dialect);
        database.addSchema(schema);
        database.setCurrentSchema(schema);
        var updates = new ArrayList<String>();
        database.addFeature(new JdbcSyncSqlExecutor() {
            @Override
            public Connection getConnection(SqlRequest request) {
                updates.add(request.getSql());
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
            sql.execute("CREATE TABLE ez_batch_events (id varchar(32) primary key, label varchar(64), note varchar(32))");
            boolean autoCommit = connection.getAutoCommit();
            try {
                connection.setAutoCommit(false);
                table.addFeature((EventListener) (type, context) -> {
                    if (type == MappingEventTypes.update_before) events.add("before");
                    if (type == MappingEventTypes.update_after) events.add("after");
                });
                for (int size : new int[]{1_000, 10_000}) {
                    verifyBatches(connection, repository, updates, nativeSql, size);
                    assertEquals(size / 200 * 2, events.size());
                    connection.rollback();
                    events.clear();
                    updates.clear();
                }
                table.addFeature(listener);
                sql.execute("INSERT INTO ez_batch_events VALUES ('a','old','one')");
                sql.execute("INSERT INTO ez_batch_events VALUES ('b','old','two')");
                connection.commit();
                var a = Row.patch("a", "a's");
                var b = Row.patch("b", "new");
                a.note = "first";
                b.note = "two";
                var missing = Row.patch("gone", "absent");
                missing.note = "absent";
                assertEquals(2, repository.updateBatchById(Map.of("b", b, "a", a, "gone", missing)));
                assertTrue(updates.get(0), updates.get(0).contains(nativeSql));
                assertFalse(updates.get(0).contains("a's"));
                assertRows(connection, "a's", "first", "new");
                assertEquals(2, repository.updateBatchById(Map.of("a", Row.patch("a", "sparse"), "b", Row.patch("b", "B"))));
                assertRows(connection, "sparse", "prepared", "B");
                assertEquals(1, repository.updateBatchById(Map.of("a", Row.patch("a", "restricted"), "b", Row.patch("b", "allowed"))));
                assertRows(connection, "sparse", "prepared", "allowed");
                assertTrue(updates.get(1).contains("CASE"));
                assertTrue(updates.get(2).contains("CASE"));
                assertEquals(List.of("before", "after", "before", "after", "before", "after"), events);

                assertThrows(IllegalStateException.class, () -> repository.updateBatchById(Map.of("a", Row.patch("a", "reject"))));
                assertEquals(3, updates.size());
                connection.rollback();
                assertRows(connection, "old", "one", "old");
            } finally {
                connection.rollback();
                connection.setAutoCommit(autoCommit);
                sql.execute("DROP TABLE ez_batch_events");
            }
        }
    }

    private void verifyBatches(Connection connection, DefaultSyncRepository<Row, String> repository,
                               List<String> updates, String nativeSql, int size) throws SQLException {
        var patches = new LinkedHashMap<String, Row>();
        try (var seed = connection.prepareStatement("INSERT INTO ez_batch_events (id) VALUES (?)")) {
            for (int i = 0; i < size; i++) {
                String id = "row" + i;
                seed.setString(1, id);
                seed.addBatch();
                var patch = Row.patch(id, id);
                patch.note = "updated";
                patches.put(id, patch);
            }
            seed.executeBatch();
        }

        long start = System.nanoTime();
        assertEquals(size, repository.updateBatchById(patches));
        long elapsed = System.nanoTime() - start;
        System.out.printf("%s rows=%d updates=%d elapsed=%.2fms%n",
            connection.getMetaData().getDatabaseProductVersion(), size, updates.size(), elapsed / 1e6);
        assertEquals(size / 200, updates.size());
        assertTrue(updates.stream().allMatch(sql -> sql.contains(nativeSql)));
        try (var sql = connection.createStatement();
             var rows = sql.executeQuery("SELECT count(*) FROM ez_batch_events WHERE label = id AND note = 'updated'")) {
            assertTrue(rows.next());
            assertEquals(size, rows.getInt(1));
        }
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
