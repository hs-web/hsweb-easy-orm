package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.ConnectionProvider;
import org.hswebframework.ezorm.rdb.TestJdbcReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.metadata.RDBDatabaseMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;
import org.hswebframework.ezorm.rdb.operator.dml.query.SortOrder;
import org.hswebframework.ezorm.rdb.supports.mysql.Mysql57ConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.mysql.Mysql8ConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussDialect;
import org.hswebframework.ezorm.rdb.supports.opengauss.OpengaussSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleSchemaMetadata;
import org.junit.Test;

import java.sql.Connection;
import java.sql.SQLException;
import java.util.List;
import java.util.Map;

import static org.hswebframework.ezorm.rdb.operator.dml.update.ConditionalUpdateReturningDialectTest.column;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

public class ConditionalUpdateReturningIntegrationTest {

    @Test
    public void mysql57() throws Exception {
        verify(new Mysql57ConnectionProvider(), new MysqlSchemaMetadata("ezorm"), Dialect.MYSQL);
    }

    @Test
    public void mysql8() throws Exception {
        verify(new Mysql8ConnectionProvider(), new MysqlSchemaMetadata("ezorm"), Dialect.MYSQL);
    }

    @Test
    public void oracle() throws Exception {
        verify(new OracleConnectionProvider(), new OracleSchemaMetadata("SYSTEM"), Dialect.ORACLE);
    }

    @Test
    public void openGauss() throws Exception {
        verify(new OpengaussConnectionProvider(), new OpengaussSchemaMetadata("gaussdb"), OpengaussDialect.global);
    }

    private void verify(ConnectionProvider provider, RDBSchemaMetadata schema, Dialect dialect) throws Exception {
        var connection = provider.getConnection();
        var other = provider.getConnection();
        try (var statement = connection.createStatement(); var competitor = other.createStatement()) {
            statement.execute("create table ez_update_rows (row_id varchar(10) primary key, priority_code varchar(10), first_code varchar(10))");
            statement.execute("insert into ez_update_rows values ('a','y',null)");
            statement.execute("insert into ez_update_rows values ('b','z','kept')");
            statement.execute("insert into ez_update_rows values ('c','x',null)");
            connection.setAutoCommit(false);
            other.setAutoCommit(false);

            var db = new RDBDatabaseMetadata(dialect);
            db.addFeature(new TestJdbcReactiveSqlExecutor(new ConnectionProvider() {
                public Connection getConnection() { return connection; }
                public void releaseConnect(Connection ignored) { }
            }));
            db.addSchema(schema);
            db.setCurrentSchema(schema);
            var table = schema.newTable("ez_update_rows");
            column(table, "row_id", "id", true);
            column(table, "priority_code", "priority", false);
            column(table, "first_code", "firstCode", false);
            var query = new QueryOperatorParameter();
            query.getOrderBy().add(SortOrder.desc("priority"));
            var update = new BuildParameterUpdateOperator();
            update.set("priority", "done").setIfNull("firstCode", "new");
            update.getParameter().getWhere().add(Term.of("priority", "in", List.of("x", "y", "z")));
            var request = new ConditionalUpdateReturningRequest(table, query, update.getParameter(),
                List.of("id"), List.of("id", "priority", "firstCode"), 2);
            var batch = table.findFeatureNow(ReactiveConditionalUpdateReturning.ID).execute(request);
            var a = Map.of("id", "a", "priority", "done", "firstCode", "new");
            var b = Map.of("id", "b", "priority", "done", "firstCode", "kept");
            var c = Map.of("id", "c", "priority", "done", "firstCode", "new");
            assertEquals(List.of(b, a), batch.block());
            assertEquals(List.of(c), batch.block());
            assertTrue(batch.block().isEmpty());
            connection.rollback();

            if (dialect == Dialect.MYSQL) {
                // 5.7 和 8 共用锁定读，持有的锁直到调用方结束事务才释放。
                assertEquals(List.of(b, a), batch.block());
                competitor.execute("set innodb_lock_wait_timeout = 1");
                SQLException timeout = assertThrows(SQLException.class, () ->
                    competitor.executeUpdate("update ez_update_rows set priority_code='busy' where row_id='b'"));
                assertEquals(1205, timeout.getErrorCode());
            } else {
                competitor.executeUpdate("update ez_update_rows set priority_code='busy' where row_id='b'");
                // Oracle 先取前两行再跳过锁；openGauss 在跳过锁后继续取满。
                assertEquals(dialect == Dialect.ORACLE ? List.of(a) : List.of(a, c), batch.block());
            }
            other.rollback();
            connection.rollback();
            query.getOrderBy().add(0, SortOrder.asc("priority").value("y"));
            assertEquals(List.of(a, b), batch.block());
        } finally {
            try {
                if (!other.getAutoCommit()) other.rollback();
                if (!connection.getAutoCommit()) connection.rollback();
                other.setAutoCommit(true);
                connection.setAutoCommit(true);
            } finally {
                provider.releaseConnect(other);
                provider.releaseConnect(connection);
            }
        }
    }
}
