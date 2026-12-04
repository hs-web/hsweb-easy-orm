package org.hswebframework.ezorm.rdb.supports.json;

import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.PrepareSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.function.SimpleFunctionFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.query.QuerySqlFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;
import org.hswebframework.ezorm.rdb.operator.dml.query.SortOrder;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlSchemaMetadata;

import java.sql.JDBCType;
import java.util.Map;
import org.junit.Test;

import static org.junit.Assert.*;

public class ExplicitNullOrderTest {
    @Test
    public void nativeAndPortableOrderingKeepParameterOrder() {
        for (String nulls : new String[]{"first", "last"}) {
            var postgres = ordered(new PostgresqlSchemaMetadata("test"), nulls);
            assertTrue(postgres.getSql().endsWith("desc nulls " + nulls));
            assertArrayEquals(new Object[]{10}, postgres.getParameters());
            var portable = ordered(new MysqlSchemaMetadata("test"), nulls);
            assertTrue(portable.getSql().contains("case when"));
            assertArrayEquals(new Object[]{10, 10}, portable.getParameters());
        }
    }

    private static SqlRequest ordered(RDBSchemaMetadata schema, String nulls) {
        var table = schema.newTable("items");
        var column = new RDBColumnMetadata(); column.setName("created");
        column.setJdbcType(JDBCType.INTEGER, Integer.class); table.addColumn(column);
        table.addFeature(new SimpleFunctionFragmentBuilder("coalesce", "default") {
            @Override
            public SqlFragments create(String fullName, RDBColumnMetadata metadata, Map<String, Object> opts) {
                return PrepareSqlFragments.of("coalesce(" + fullName + ",?)", 10);
            }
        });
        var query = new QueryOperatorParameter(); query.setFrom("items"); query.setFromAlias("t");
        query.getOrderBy().add(SortOrder.desc("created").function("coalesce").options(Map.of("nulls", nulls)));
        return table.<QuerySqlFragmentBuilder>findFeatureNow(QuerySqlFragmentBuilder.sortOrder).createFragments(query).toRequest();
    }
}
