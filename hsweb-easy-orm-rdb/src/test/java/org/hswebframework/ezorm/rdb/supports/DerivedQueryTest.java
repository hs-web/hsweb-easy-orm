package org.hswebframework.ezorm.rdb.supports;

import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.PrepareSqlFragments;
import org.junit.Test;

import static org.junit.Assert.*;

public class DerivedQueryTest {
    @Test
    public void optionalPreferenceFallsBackToOriginalQuery() {
        var query = PrepareSqlFragments.of("select ? as value", 10);
        for (Dialect dialect : new Dialect[]{Dialect.MYSQL, Dialect.ORACLE, Dialect.MSSQL, Dialect.H2}) {
            assertSame(query, dialect.buildDerivedQuery(query, true));
            assertSame(query, dialect.buildDerivedQuery(query, false));
        }
        assertSame(query, Dialect.POSTGRES.buildDerivedQuery(query, false));
    }

    @Test
    public void projectionBoundaryKeepsNestedQueryAndBindingOrder() {
        var query = PrepareSqlFragments.of("select ? as value union all select ? offset 1", 10, 20);
        var source = Dialect.POSTGRES.buildDerivedQuery(query, true);
        var request = PrepareSqlFragments.of("select ? from (", "before")
            .addFragments(source).addSql(") source_ where value=?").addParameter("after").toRequest();
        assertEquals("select ? from ( select * from ( select ? as value union all select ? offset 1 ) projected_ offset 0 ) source_ where value=?", request.getSql());
        assertArrayEquals(new Object[]{"before", 10, 20, "after"}, request.getParameters());
        assertEquals("select ? as value union all select ? offset 1", query.toRequest().getSql());
        assertArrayEquals(new Object[]{10, 20}, query.toRequest().getParameters());
    }
}
