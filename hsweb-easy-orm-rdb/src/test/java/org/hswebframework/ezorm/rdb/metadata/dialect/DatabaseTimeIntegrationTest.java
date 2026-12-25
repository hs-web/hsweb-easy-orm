package org.hswebframework.ezorm.rdb.metadata.dialect;

import org.hswebframework.ezorm.rdb.ConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.mssql.MSSQLConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.mysql.Mysql57ConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlConnectionProvider;
import org.junit.Test;

import java.sql.Statement;

import static org.junit.Assert.*;

public class DatabaseTimeIntegrationTest {

    @Test
    public void mysql() throws Exception {
        verify(new Mysql57ConnectionProvider(), Dialect.MYSQL, "set time_zone = '+08:00'");
    }

    @Test
    public void postgres() throws Exception {
        verify(new PostgresqlConnectionProvider(), Dialect.POSTGRES, "set time zone 'Asia/Shanghai'");
    }

    @Test
    public void sqlServer() throws Exception {
        verify(new MSSQLConnectionProvider(), Dialect.MSSQL, null);
    }

    private void verify(ConnectionProvider provider, Dialect dialect, String sessionZone) throws Exception {
        try (var connection = provider.getConnection(); var statement = connection.createStatement()) {
            if (sessionZone != null) statement.execute(sessionZone);
            connection.setAutoCommit(false);
            long start = read(statement, dialect);
            Thread.sleep(50);
            assertTrue("Clock must advance inside one transaction", read(statement, dialect) > start);
            connection.rollback();
        }
    }

    private long read(Statement statement, Dialect dialect) throws Exception {
        long before = System.currentTimeMillis();
        try (var rows = statement.executeQuery(dialect.currentTimeMillisSql())) {
            assertTrue(rows.next());
            assertEquals(1, rows.getMetaData().getColumnCount());
            long now = rows.getBigDecimal(1).longValueExact();
            assertTrue(now >= before - 10000 && now <= System.currentTimeMillis() + 10000);
            assertFalse(rows.next());
            return now;
        }
    }
}
