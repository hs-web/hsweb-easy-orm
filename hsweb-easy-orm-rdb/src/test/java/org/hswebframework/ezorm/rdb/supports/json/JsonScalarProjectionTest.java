package org.hswebframework.ezorm.rdb.supports.json;

import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.PrepareSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.function.FunctionFragmentBuilder;
import org.hswebframework.ezorm.rdb.supports.h2.H2SchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mssql.SqlServerSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlSchemaMetadata;
import org.junit.Test;

import java.util.List;
import java.util.Map;
import java.sql.JDBCType;

import static org.junit.Assert.*;

public class JsonScalarProjectionTest {
    @Test
    public void projectionAndJoinsKeepPathParametersInExpressionOrder() {
        for (RDBSchemaMetadata schema : List.of(new PostgresqlSchemaMetadata("test"), new MysqlSchemaMetadata("test"),
            new OracleSchemaMetadata("test"), new SqlServerSchemaMetadata("test"))) {
            var column = binding(schema);
            var query = PrepareSqlFragments.of().addSql("select coalesce(c.target_id,")
                .addFragments(column.findFeatureNow(FunctionFragmentBuilder.createFeatureId(JsonTermType.value))
                    .create("c.binding", column, Map.of("path", "source.configId")))
                .addSql(") from catalog c where c.id=?").addParameter("selected").toRequest();
            assertTrue(query.getSql().contains("c.binding"));
            assertFalse(query.getSql().contains("configId"));
            assertEquals("selected", query.getParameters()[query.getParameters().length - 1]);
            assertArrayEquals(schema instanceof PostgresqlSchemaMetadata
                    ? new Object[]{"source", "configId", "selected"}
                    : new Object[]{"$.source.configId", "selected"}, query.getParameters());
        }
    }

    @Test
    public void unsupportedDialectDoesNotGuessAnotherVendorsSyntax() {
        var column = binding(new H2SchemaMetadata("test"));
        assertThrows(UnsupportedOperationException.class,
            () -> column.findFeatureNow(FunctionFragmentBuilder.createFeatureId(JsonTermType.value)));
    }

    private static RDBColumnMetadata binding(RDBSchemaMetadata schema) {
        var column = new RDBColumnMetadata(); column.setName("binding");
        column.setJdbcType(JDBCType.LONGVARCHAR, String.class);
        schema.newTable("catalog").addColumn(column);
        return column;
    }
}
