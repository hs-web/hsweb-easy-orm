package org.hswebframework.ezorm.rdb.supports;

import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.metadata.RDBDatabaseMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.PrepareSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.query.DerivedQueryFragmentBuilder;
import org.hswebframework.ezorm.rdb.supports.h2.H2SchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mssql.SqlServerSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlSchemaMetadata;
import org.junit.Test;

import static org.junit.Assert.*;

public class DerivedQueryTest {
    @Test
    public void optionalPreferenceFallsBackToOriginalQuery() {
        var query = PrepareSqlFragments.of("select ? as value", 10);
        for (RDBSchemaMetadata schema : new RDBSchemaMetadata[]{new MysqlSchemaMetadata("test"),
            new OracleSchemaMetadata("test"), new SqlServerSchemaMetadata("test"), new H2SchemaMetadata("test")}) {
            var table = schema.newTable("items");
            assertFalse(table.findFeature(DerivedQueryFragmentBuilder.ID).isPresent());
            assertSame(query, table.findFeature(DerivedQueryFragmentBuilder.ID)
                .map(builder -> builder.createFragments(query)).orElse(query));
        }
    }

    @Test
    public void projectionBoundaryKeepsNestedQueryAndBindingOrder() {
        var query = PrepareSqlFragments.of("select ? as value union all select ? offset 1", 10, 20);
        var table = new PostgresqlSchemaMetadata("test").newTable("items");
        var source = table.findFeatureNow(DerivedQueryFragmentBuilder.ID).createFragments(query);
        var request = PrepareSqlFragments.of("select ? from (", "before")
            .addFragments(source).addSql(") source_ where value=?").addParameter("after").toRequest();
        assertEquals("select ? from ( select * from ( select ? as value union all select ? offset 1 ) projected_ offset 0 ) source_ where value=?", request.getSql());
        assertArrayEquals(new Object[]{"before", 10, 20, "after"}, request.getParameters());
        assertEquals("select ? as value union all select ? offset 1", query.toRequest().getSql());
        assertArrayEquals(new Object[]{10, 20}, query.toRequest().getParameters());
    }

    @Test
    public void featureCanBeRegisteredAndOverriddenWithoutChangingDialect() {
        var database = new RDBDatabaseMetadata(Dialect.POSTGRES);
        var schema = new RDBSchemaMetadata("test"); database.addSchema(schema);
        var table = schema.newTable("items");
        DerivedQueryFragmentBuilder databaseFeature = query -> query;
        DerivedQueryFragmentBuilder schemaFeature = query -> query;
        DerivedQueryFragmentBuilder tableFeature = query -> query;
        database.addFeature(databaseFeature);
        assertSame(databaseFeature, table.findFeatureNow(DerivedQueryFragmentBuilder.ID));
        schema.addFeature(schemaFeature);
        assertSame(schemaFeature, table.findFeatureNow(DerivedQueryFragmentBuilder.ID));
        table.addFeature(tableFeature);
        assertSame(tableFeature, table.findFeatureNow(DerivedQueryFragmentBuilder.ID));
        assertSame(Dialect.POSTGRES, table.getDialect());
    }
}
