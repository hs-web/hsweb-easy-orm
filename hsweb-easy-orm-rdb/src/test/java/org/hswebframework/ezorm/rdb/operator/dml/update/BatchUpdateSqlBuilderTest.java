package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.core.param.TermType;
import org.hswebframework.ezorm.rdb.ConnectionProvider;
import org.hswebframework.ezorm.rdb.TestSyncSqlExecutor;
import org.hswebframework.ezorm.rdb.metadata.JdbcDataType;
import org.hswebframework.ezorm.rdb.metadata.RDBDatabaseMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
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
import org.hswebframework.ezorm.rdb.supports.oracle.OracleSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlSchemaMetadata;
import org.junit.Test;

import java.sql.JDBCType;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static org.hswebframework.ezorm.rdb.operator.dml.update.ConditionalUpdateReturningDialectTest.column;
import static org.junit.Assert.*;

public class BatchUpdateSqlBuilderTest {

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

    @Test
    public void nativeDialectSelectionAndFallback() {
        var oracle = update(new OracleSchemaMetadata("SYSTEM"), Dialect.ORACLE);
        String merge = oracle.getSql().getSql();
        assertTrue(merge.contains("FROM DUAL UNION ALL SELECT"));
        assertTrue(merge.contains("WHEN MATCHED THEN UPDATE"));
        assertFalse(merge.contains("INSERT"));
        oracle.getTable().getColumn("note").orElseThrow().setType(JdbcDataType.of(JDBCType.CLOB, String.class));
        assertTrue(oracle.getSql().getSql().contains("CASE"));

        var kingbase = update(new KingbaseMysqlSchemaMetadata("public"), Dialect.KINGBASE_MYSQL);
        assertTrue(kingbase.getSql().getSql().contains("AS t JOIN"));
        kingbase.where(Term.of("note", TermType.eq, "one"));
        assertTrue(kingbase.getSql().getSql().contains("CASE"));
    }

    private BatchUpdateOperator update(RDBSchemaMetadata schema, Dialect dialect) {
        var database = new RDBDatabaseMetadata(dialect);
        database.addSchema(schema);
        database.setCurrentSchema(schema);
        var table = schema.newTable("ez_batch_update");
        column(table, "row_id", "id", true);
        column(table, "note", "note", false);
        var batch = new BatchUpdateOperator(table, table.getColumn("row_id").orElseThrow());
        batch.addRow("a", Map.of("note", "one"));
        batch.addRow("b", Map.of("note", "two"));
        batch.where(Term.of("row_id", TermType.in, List.of("a", "b")));
        return batch;
    }

    @Test
    public void sqlServerParameterBudget() {
        var database = new RDBDatabaseMetadata(Dialect.MSSQL);
        var schema = new SqlServerSchemaMetadata("dbo");
        database.addSchema(schema);
        database.setCurrentSchema(schema);
        var table = schema.newTable("ez_batch_update");
        column(table, "row_id", "id", true);
        column(table, "item_name", "name", false);
        column(table, "note", "note", false);
        column(table, "path", "path", false);
        var update = new BatchUpdateOperator(table, table.getColumn("row_id").orElseThrow());
        var ids = new ArrayList<String>();
        for (int i = 0; i < 200; i++) {
            String id = "key-" + i;
            ids.add(id);
            update.addRow(id, Map.of("item_name", id, "note", "text", "path", id));
        }
        update.where(Term.of("row_id", TermType.in, ids));
        assertTrue(update.getSql().getSql().contains("JOIN (VALUES"));
        assertEquals(800, update.getSql().getParameters().length);
        update.where(Term.of("note", TermType.eq, "text"));
        assertTrue(update.getSql().getSql().contains("CASE"));
        assertEquals(1401, update.getSql().getParameters().length);
    }

    private void verify(ConnectionProvider provider, RDBSchemaMetadata schema, Dialect dialect, String syntax) throws Exception {
        var database = new RDBDatabaseMetadata(dialect);
        database.addFeature(new TestSyncSqlExecutor(provider));
        database.addSchema(schema);
        database.setCurrentSchema(schema);
        var table = schema.newTable("ez_batch_update");
        column(table, "row_id", "id", true);
        column(table, "item_name", "name", false);
        column(table, "note", "note", false);
        var key = table.getColumn("row_id").orElseThrow();
        try (var connection = provider.getConnection(); var sql = connection.createStatement()) {
            sql.execute("CREATE TABLE ez_batch_update (row_id varchar(10) primary key, item_name varchar(20), note varchar(20))");
            try {
                sql.execute("INSERT INTO ez_batch_update VALUES ('a','old','one'),('b','old','two'),('c','kept','three')");
                var update = new BatchUpdateOperator(table, key);
                update.addRow("a", Map.of("item_name", "a's", "note", "first", "row_id", "ignored"));
                update.addRow("b", Map.of("item_name", "new", "note", "second"));
                update.addRow("missing", Map.of("item_name", "absent", "note", "absent"));
                update.where(Term.of("row_id", TermType.in, List.of("a", "b", "missing")));
                var request = update.getSql();
                assertTrue(request.getSql(), request.getSql().contains(syntax));
                assertFalse(request.getSql().contains("a's"));
                assertEquals("CASE".equals(syntax) ? 15 : 9, request.getParameters().length);
                assertEquals(2, update.execute().sync().intValue());

                // Prepare 仅补一行时，其他行的 note 不能被清空。
                var sparse = new BatchUpdateOperator(table, key);
                sparse.addRow("a", Map.of("item_name", "a's", "note", "prepared"));
                sparse.addRow("b", Map.of("item_name", "B"));
                sparse.where(Term.of("row_id", TermType.in, List.of("a", "b")));
                assertTrue(sparse.getSql().getSql().contains("CASE"));
                sparse.execute().sync();

                // 原始 IN 之外的条件不能在切换成 JOIN 时丢失。
                var restricted = new BatchUpdateOperator(table, key);
                restricted.addRow("a", Map.of("note", "denied"));
                restricted.addRow("b", Map.of("note", "allowed"));
                restricted.where(Term.of("row_id", TermType.in, List.of("a", "b")));
                restricted.where(Term.of("note", TermType.eq, "second"));
                assertEquals(1, restricted.execute().sync().intValue());
                try (var rows = sql.executeQuery("SELECT item_name, note FROM ez_batch_update ORDER BY row_id")) {
                    for (String[] row : new String[][]{{"a's", "prepared"}, {"B", "allowed"}, {"kept", "three"}}) {
                        assertTrue(rows.next());
                        assertEquals(row[0], rows.getString(1));
                        assertEquals(row[1], rows.getString(2));
                    }
                    assertFalse(rows.next());
                }
            } finally {
                sql.execute("DROP TABLE ez_batch_update");
            }
        }
    }
}
