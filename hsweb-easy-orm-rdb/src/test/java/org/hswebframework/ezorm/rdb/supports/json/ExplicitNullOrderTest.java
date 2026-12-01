package org.hswebframework.ezorm.rdb.supports.json;

import org.hswebframework.ezorm.rdb.operator.builder.fragments.PrepareSqlFragments;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlDialect;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlDialect;
import org.junit.Test;

import static org.junit.Assert.*;

public class ExplicitNullOrderTest {
    @Test
    public void nativeAndPortableOrderingKeepParameterOrder() {
        var expression = PrepareSqlFragments.of().addSql("coalesce(created,?)").addParameter(10);
        var postgres = new PostgresqlDialect().buildOrderBy(expression, true, false).toRequest();
        assertEquals("coalesce(created,?) desc nulls last", postgres.getSql());
        assertArrayEquals(new Object[]{10}, postgres.getParameters());
        var portable = new MysqlDialect().buildOrderBy(expression, true, false).toRequest();
        assertTrue(portable.getSql().contains("case when"));
        assertArrayEquals(new Object[]{10, 10}, portable.getParameters());
    }
}
