package org.hswebframework.ezorm.rdb.operator.dml.query;

import org.hswebframework.ezorm.rdb.ConnectionProvider;
import org.hswebframework.ezorm.rdb.TestJdbcReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.metadata.RDBDatabaseMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.supports.h2.H2ConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.h2.H2SchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mssql.MSSQLConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.mssql.SqlServerSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mysql.Mysql57ConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlSchemaMetadata;
import org.junit.Test;

import java.sql.Connection;

import static org.junit.Assert.*;

public class DatabaseTimeIntegrationTest {

    @Test
    public void dialectAloneDoesNotEnableTime() {
        var schema = new RDBSchemaMetadata("custom");
        new RDBDatabaseMetadata(Dialect.H2).addSchema(schema);
        assertThrows(UnsupportedOperationException.class, () -> schema.findFeatureNow(ReactiveDatabaseTime.ID));
    }

    @Test
    public void h2() throws Exception {
        verify(new H2ConnectionProvider(), new H2SchemaMetadata("PUBLIC"), "set time zone '+08:00'");
    }

    @Test
    public void mysql() throws Exception {
        verify(new Mysql57ConnectionProvider(), new MysqlSchemaMetadata("ezorm"), "set time_zone = '+08:00'");
    }

    @Test
    public void postgres() throws Exception {
        verify(new PostgresqlConnectionProvider(), new PostgresqlSchemaMetadata("public"), "set time zone 'Asia/Shanghai'");
    }

    @Test
    public void sqlServer() throws Exception {
        verify(new MSSQLConnectionProvider(), new SqlServerSchemaMetadata("dbo"), null);
    }

    private void verify(ConnectionProvider provider, RDBSchemaMetadata schema, String sessionZone) throws Exception {
        try (var connection = provider.getConnection(); var statement = connection.createStatement()) {
            if (sessionZone != null) statement.execute(sessionZone);
            connection.setAutoCommit(false);
            var executor = new TestJdbcReactiveSqlExecutor(new ConnectionProvider() {
                public Connection getConnection() { return connection; }
                public void releaseConnect(Connection ignored) { }
            });
            var clock = schema.findFeatureNow(ReactiveDatabaseTime.ID);
            long before = System.currentTimeMillis();
            long start = clock.read(executor).block();
            Thread.sleep(50);
            long end = clock.read(executor).block();
            assertTrue("Clock must advance inside one transaction", end > start);
            assertTrue(start >= before - 10000 && end <= System.currentTimeMillis() + 10000);
            connection.rollback();
        }
    }
}
