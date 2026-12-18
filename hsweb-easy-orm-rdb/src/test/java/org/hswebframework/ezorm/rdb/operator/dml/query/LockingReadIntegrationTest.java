package org.hswebframework.ezorm.rdb.operator.dml.query;

import org.hswebframework.ezorm.rdb.ConnectionProvider;
import org.hswebframework.ezorm.rdb.executor.TransactionIsolation;
import org.hswebframework.ezorm.rdb.metadata.RDBDatabaseMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.query.QuerySqlBuilder;
import org.hswebframework.ezorm.rdb.supports.mssql.MSSQLConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.mssql.SqlServerSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlSchemaMetadata;
import org.junit.Test;

import java.sql.Connection;
import java.sql.SQLException;
import java.sql.Statement;

import static org.junit.Assert.*;

public class LockingReadIntegrationTest {

    @Test
    public void postgres() throws SQLException {
        verifyReadUncommitted(new PostgresqlConnectionProvider(), new PostgresqlSchemaMetadata("public"));
    }

    @Test
    public void openGauss() throws SQLException {
        verifyReadUncommitted(new OpengaussConnectionProvider(), new OpengaussSchemaMetadata("gaussdb"));
    }

    private void verifyReadUncommitted(ConnectionProvider provider, RDBSchemaMetadata schema) throws SQLException {
        var reads = LockingRead.of(schema.newTable("ez_lock_visibility"));
        assertFalse(reads.requiresLockingRead(TransactionIsolation.READ_UNCOMMITTED));
        assertFalse(reads.supportsLockingAggregate());
        assertThrows(UnsupportedOperationException.class,
                     () -> reads.requiresLockingRead(TransactionIsolation.REPEATABLE_READ));

        try (var reader = provider.getConnection(); var writer = provider.getConnection();
             var query = reader.createStatement(); var update = writer.createStatement()) {
            update.execute("create table ez_lock_visibility (id int primary key)");
            reader.setTransactionIsolation(Connection.TRANSACTION_READ_UNCOMMITTED);
            reader.setAutoCommit(false);
            writer.setAutoCommit(false);
            update.executeUpdate("insert into ez_lock_visibility values (1)");
            String count = "select count(1) from ez_lock_visibility";
            assertEquals(0, scalar(query, count));
            writer.commit();
            assertEquals(1, scalar(query, count));
            reader.rollback();
        }
    }

    @Test
    public void sqlServerReadsCommittedRowsAndLocksCountedRows() throws SQLException {
        var provider = new MSSQLConnectionProvider();
        var schema = new SqlServerSchemaMetadata("dbo");
        new RDBDatabaseMetadata(Dialect.MSSQL).addSchema(schema);
        var table = schema.newTable("ez_lock_count");
        schema.addTable(table);
        var reads = LockingRead.of(table);
        assertFalse(reads.requiresLockingRead(TransactionIsolation.REPEATABLE_READ));
        assertFalse(reads.requiresLockingRead(TransactionIsolation.SERIALIZABLE));
        assertThrows(UnsupportedOperationException.class,
                     () -> reads.requiresLockingRead(TransactionIsolation.READ_UNCOMMITTED));
        assertTrue(reads.supportsLockingAggregate());

        try (var reader = provider.getConnection(); var writer = provider.getConnection();
             var query = reader.createStatement(); var update = writer.createStatement()) {
            update.execute("set lock_timeout 1500");
            update.execute("create table ez_lock_guard (id int primary key)");
            update.execute("insert into ez_lock_guard values (1)");
            update.execute("create table ez_lock_count (id int primary key, value_ int)");
            for (int isolation : new int[]{Connection.TRANSACTION_REPEATABLE_READ, Connection.TRANSACTION_SERIALIZABLE}) {
                update.executeUpdate("delete from ez_lock_count");
                reader.setTransactionIsolation(isolation);
                reader.setAutoCommit(false);
                // 先在另一张表读取，避免业务记录本身被先前的读锁保护。
                assertEquals(1, scalar(query, "select id from ez_lock_guard"));
                update.executeUpdate("insert into ez_lock_count values (1, 0)");
                assertEquals(1, scalar(query, "select id from ez_lock_guard with (updlock)"));
                assertEquals(1, scalar(query, "select count(1) from ez_lock_count"));
                reader.rollback();
                reader.setAutoCommit(true);
            }

            // 用读已提交排除可重复读自身持有的共享锁，单独验证 ORM 生成的锁定聚合。
            reader.setTransactionIsolation(Connection.TRANSACTION_READ_COMMITTED);
            reader.setAutoCommit(false);
            var count = new QueryOperatorParameter();
            count.setFrom(table.getName());
            count.setFromAlias("t");
            count.setForUpdate(true);
            count.getSelect().add(Selects.count1().as("_total").get());
            var sql = table.findFeatureNow(QuerySqlBuilder.ID).build(count).getSql();
            assertEquals(1, scalar(query, sql));
            String change = "update ez_lock_count set value_ = 1 where id = 1";
            var timeout = assertThrows(SQLException.class, () -> update.executeUpdate(change));
            assertEquals(1222, timeout.getErrorCode());
            reader.rollback();
            assertEquals(1, update.executeUpdate(change));
        }
    }

    private static int scalar(Statement statement, String sql) throws SQLException {
        try (var rows = statement.executeQuery(sql)) {
            assertTrue(rows.next());
            return rows.getInt(1);
        }
    }
}
