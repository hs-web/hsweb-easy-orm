package org.hswebframework.ezorm.rdb.supports.json;

import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.core.param.TermType;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.TermFragmentBuilder;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mssql.SqlServerSchemaMetadata;

import java.sql.JDBCType;
import java.util.List;
import org.junit.Test;

import static org.junit.Assert.*;

public class LikeLiteralPatternTest {
    @Test
    public void literalWildcardsAndEscapeCharactersRemainLiteral() {
        for (RDBSchemaMetadata schema : List.of(new PostgresqlSchemaMetadata("test"), new MysqlSchemaMetadata("test"),
            new OracleSchemaMetadata("test"), new SqlServerSchemaMetadata("test"))) {
            var request = literal(schema, false, "温度%_![a]");
            assertTrue(request.getSql().endsWith("escape '!'"));
            assertArrayEquals(new Object[]{schema instanceof SqlServerSchemaMetadata ? "%温度!%!_!!![a]%" : "%温度!%!_!![a]%"}, request.getParameters());
        }
    }

    @Test
    public void nullAndNegatedPatternsKeepTheirMeaning() {
        assertArrayEquals(new Object[]{null}, literal(new PostgresqlSchemaMetadata("test"), false, null).getParameters());
        var request = literal(new SqlServerSchemaMetadata("test"), true, "a_b");
        assertTrue(request.getSql().contains("not like"));
        assertArrayEquals(new Object[]{"%a!_b%"}, request.getParameters());
    }

    private static SqlRequest literal(RDBSchemaMetadata schema, boolean not, Object value) {
        var column = new RDBColumnMetadata(); column.setName("text");
        column.setJdbcType(JDBCType.VARCHAR, String.class); schema.newTable("items").addColumn(column);
        var term = Term.of("text", not ? TermType.nlike : TermType.like, value);
        term.getOptions().addAll(List.of("literal", "startWith", "endWith"));
        return column.findFeatureNow(TermFragmentBuilder.createFeatureId(term.getTermType()))
            .createFragments("t.text", column, term).toRequest();
    }
}
