package org.hswebframework.ezorm.rdb.operator.builder.fragments;

import org.hswebframework.ezorm.core.param.SqlTerm;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.metadata.*;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.metadata.key.ForeignKeyBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.query.QueryTermsFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.delete.DefaultDeleteSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.DefaultUpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.term.AbstractTermFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;
import org.hswebframework.ezorm.rdb.operator.dml.delete.DeleteOperatorParameter;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateColumn;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateOperatorParameter;
import org.junit.Test;

import java.sql.JDBCType;
import java.util.List;
import java.util.function.Supplier;
import static org.junit.Assert.*;

public class TermCompilationIsolationTest {
    @Test
    public void queryCompilationPreservesForeignKeyConditionsInBothFormats() {
        var parent = parent();
        for (boolean block : List.of(false, true)) {
            var term = foreignKeyTerm();
            var query = new QueryOperatorParameter(); query.setFrom("parent"); query.getWhere().add(term);
            var builder = QueryTermsFragmentBuilder.of(parent); builder.setUseBlock(block);
            assertRepeatable(() -> builder.createFragments(query).toRequest(), term);
            assertSame(term, query.getWhere().get(0));
        }
    }

    @Test
    public void simpleAndQualifiedCompilationPreserveForeignKeyConditions() {
        var parent = parent();
        for (var builder : List.of(SimpleTermsFragmentBuilder.instance(), SimpleTermsFragmentBuilder.qualified())) {
            boolean original = builder.isUseBlock();
            try {
                for (boolean block : List.of(false, true)) {
                    builder.setUseBlock(block);
                    var term = foreignKeyTerm();
                    assertRepeatable(() -> builder.createTermFragments(parent, List.of(term)).toRequest(), term);
                }
            } finally { builder.setUseBlock(original); }
        }
    }

    @Test
    public void updateAndDeleteKeepChildConditionsInsideTheForeignKey() {
        var parent = parent();
        for (boolean block : List.of(false, true)) {
            var deletion = new DeleteOperatorParameter(); var deleteTerm = foreignKeyTerm();
            deletion.getWhere().add(deleteTerm);
            var deleteBuilder = DefaultDeleteSqlBuilder.of(parent); deleteBuilder.setUseBlock(block);
            assertRepeatable(() -> deleteBuilder.build(deletion), deleteTerm);
            var update = new UpdateOperatorParameter(); var updateTerm = foreignKeyTerm();
            update.getWhere().add(updateTerm);
            var column = new UpdateColumn(); column.setColumn("state"); column.setValue("changed");
            update.getColumns().add(column);
            var updateBuilder = DefaultUpdateSqlBuilder.of(parent); updateBuilder.setUseBlock(block);
            var first = updateBuilder.build(update); var second = updateBuilder.build(update);
            assertArrayEquals(new Object[]{"changed", "A", "on"}, first.getParameters());
            assertArrayEquals(first.getParameters(), second.getParameters());
            assertEquals(first.getSql(), second.getSql()); assertEquals(1, updateTerm.getTerms().size());
        }
    }

    @Test
    public void omittedForeignKeyValueCannotLeaveAnUnconditionalExists() {
        var parent = parent();
        var query = new QueryOperatorParameter();
        query.setFrom("parent");
        query.getWhere().add(Term.of("children.name", "eq", null));
        var builder = QueryTermsFragmentBuilder.of(parent);
        assertTrue(builder.createFragments(query).isEmpty());
        var deletion = new DeleteOperatorParameter();
        deletion.getWhere().addAll(query.getWhere());
        var deleteBuilder = DefaultDeleteSqlBuilder.of(parent);
        assertThrows(UnsupportedOperationException.class, () -> deleteBuilder.build(deletion));

        var missing = Term.of("children.name", "isnull", null);
        query.getWhere().add(missing);
        deletion.getWhere().add(missing);
        assertTrue(builder.createFragments(query).toRequest().getSql().contains("is null"));
        assertTrue(deleteBuilder.build(deletion).getSql().contains("is null"));

        var update = new UpdateOperatorParameter();
        var column = new UpdateColumn();
        column.setColumn("state");
        column.setValue("changed");
        update.getColumns().add(column);
        update.getWhere().add(Term.of("state", "notnull", null));
        assertTrue(DefaultUpdateSqlBuilder.of(parent).build(update).getSql().contains("is not null"));
    }

    @Test
    public void localNormalizationDoesNotRewriteTheRequest() {
        var parent = parent();
        parent.addFeature(new AbstractTermFragmentBuilder("normalize", "normalize") {
            public SqlFragments createFragments(String name, RDBColumnMetadata column, Term term) {
                term.setValue("compiled"); term.getOptions().add("compiled"); term.getTerms().clear();
                return PrepareSqlFragments.of().addSql(name, "= ?").addParameter(term.getValue());
            }
        });
        var term = Term.of("id", "normalize", "original"); term.and("id", "nested");
        var query = new QueryOperatorParameter(); query.setFrom("parent"); query.getWhere().add(term);
        var builder = QueryTermsFragmentBuilder.of(parent);
        for (int i = 0; i < 2; i++) {
            assertArrayEquals(new Object[]{"compiled"}, builder.createFragments(query).toRequest().getParameters());
            assertEquals("original", term.getValue()); assertTrue(term.getOptions().isEmpty());
            assertEquals(1, term.getTerms().size());
        }
    }

    @Test
    public void nativeTermSubtypeAndParametersArePreserved() {
        var query = new QueryOperatorParameter(); query.setFrom("parent");
        var term = SqlTerm.of("1 = ?", 1); query.getWhere().add(term);
        var request = QueryTermsFragmentBuilder.of(parent()).createFragments(query).toRequest();
        assertTrue(request.getSql().contains("1 = ?"));
        assertArrayEquals(new Object[]{1}, request.getParameters());
        assertSame(term, query.getWhere().get(0));
    }

    private static void assertRepeatable(Supplier<SqlRequest> compile, Term term) {
        var children = term.getTerms();
        var first = compile.get(); var second = compile.get();
        assertArrayEquals(new Object[]{"A", "on"}, first.getParameters());
        assertArrayEquals(first.getParameters(), second.getParameters());
        assertEquals(first.getSql(), second.getSql());
        assertSame(children, term.getTerms()); assertEquals(1, children.size());
        assertEquals("on", children.get(0).getValue());
    }

    private static Term foreignKeyTerm() {
        var term = Term.of("children.name", "eq", "A"); term.and("state", "on"); return term;
    }

    private static RDBTableMetadata parent() {
        var database = new RDBDatabaseMetadata(Dialect.H2);
        var schema = new RDBSchemaMetadata("PUBLIC"); database.addSchema(schema); database.setCurrentSchema(schema);
        var parent = table(schema, "parent", "id", "state"); table(schema, "child", "parentId", "name", "state");
        parent.addForeignKey(ForeignKeyBuilder.builder().name("children").target("child").alias("children").build().addColumn("id", "parentId"));
        return parent;
    }

    private static RDBTableMetadata table(RDBSchemaMetadata schema, String name, String... columns) {
        var table = schema.newTable(name);
        for (String nameOfColumn : columns) {
            var column = table.newColumn(); column.setName(nameOfColumn);
            column.setType(JdbcDataType.of(JDBCType.VARCHAR, String.class)); table.addColumn(column);
        }
        schema.addTable(table); return table;
    }
}
