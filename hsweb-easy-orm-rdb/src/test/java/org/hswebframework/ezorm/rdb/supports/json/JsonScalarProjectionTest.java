package org.hswebframework.ezorm.rdb.supports.json;

import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.PrepareSqlFragments;
import org.hswebframework.ezorm.rdb.supports.h2.H2Dialect;
import org.hswebframework.ezorm.rdb.supports.mssql.SqlServerDialect;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlDialect;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleDialect;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlDialect;
import org.junit.Test;

import java.util.List;

import static org.junit.Assert.*;

public class JsonScalarProjectionTest {
    @Test
    public void projectionAndJoinsKeepPathParametersInExpressionOrder() {
        for (Dialect dialect : List.of(new PostgresqlDialect(), new MysqlDialect(), new OracleDialect(), new SqlServerDialect())) {
            var query = PrepareSqlFragments.of().addSql("select coalesce(c.target_id,")
                .addFragments(dialect.buildJsonValue("c.binding", "source.configId"))
                .addSql(") from catalog c where c.id=?").addParameter("selected").toRequest();
            assertTrue(query.getSql().contains("c.binding"));
            assertFalse(query.getSql().contains("configId"));
            assertEquals("selected", query.getParameters()[query.getParameters().length - 1]);
            assertArrayEquals(dialect instanceof PostgresqlDialect
                    ? new Object[]{"source", "configId", "selected"}
                    : new Object[]{"$.source.configId", "selected"}, query.getParameters());
        }
    }

    @Test
    public void unsupportedDialectDoesNotGuessAnotherVendorsSyntax() {
        assertThrows(UnsupportedOperationException.class, () -> new H2Dialect().buildJsonValue("binding", "source.configId"));
    }
}
