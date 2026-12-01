package org.hswebframework.ezorm.rdb.supports.json;

import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlDialect;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlDialect;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleDialect;
import org.hswebframework.ezorm.rdb.supports.mssql.SqlServerDialect;
import org.junit.Test;

import static org.junit.Assert.assertEquals;

public class LikeLiteralPatternTest {
    @Test
    public void literalWildcardsAndEscapeCharactersRemainLiteral() {
        String value = "温度%_![a]";
        assertEquals("温度!%!_!![a]", new PostgresqlDialect().escapeLikePattern(value, '!'));
        assertEquals("温度!%!_!![a]", new MysqlDialect().escapeLikePattern(value, '!'));
        assertEquals("温度!%!_!![a]", new OracleDialect().escapeLikePattern(value, '!'));
        assertEquals("温度!%!_!!![a]", new SqlServerDialect().escapeLikePattern(value, '!'));
    }
}
