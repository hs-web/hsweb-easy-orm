package org.hswebframework.ezorm.rdb;

import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.MetadataHelper;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SimpleTermsFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.query.QueryTermsFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.term.AbstractTermFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;
import org.junit.Test;

import java.util.List;
import java.util.Map;

import static org.junit.Assert.*;

public class NullableTermTest {

    @Test
    public void noArgumentOperatorsCompileWithoutPlaceholderValues() {
        var table = MetadataHelper.createMockSchema().getTable("test").orElseThrow();
        var expected = Map.of("isnull", "is null", "notnull", "is not null", "empty", "= ''", "nempty", "!= ''");
        expected.forEach((operator, predicate) -> {
            var term = Term.of("name", operator, null);
            var query = new QueryOperatorParameter();
            query.setFrom("test");
            query.getWhere().add(term);
            var builder = QueryTermsFragmentBuilder.of(table);
            for (boolean block : List.of(false, true)) {
                builder.setUseBlock(block);
                var request = builder.createFragments(query).toRequest();
                assertTrue(request.getSql(), request.getSql().endsWith(predicate));
                assertEquals(0, request.getParameters().length);
            }
            var simple = SimpleTermsFragmentBuilder.instance().createTermFragments(table, List.of(term));
            assertTrue(simple.toRequest().getSql().endsWith(predicate));
            assertNull(term.getValue());
        });
    }

    @Test
    public void onlyOptedInBuildersReceiveNullAndSkippedParentsKeepTheirChildren() {
        var table = MetadataHelper.createMockSchema().getTable("test").orElseThrow();
        var legacy = new AbstractTermFragmentBuilder("legacy", "legacy") {
            @Override
            public SqlFragments createFragments(String name, RDBColumnMetadata column, Term term) {
                throw new AssertionError("Legacy operator must not receive null");
            }
        };
        assertFalse(legacy.supportsNullValue());
        table.addFeature(legacy);
        table.addFeature(new AbstractTermFragmentBuilder("present", "present") {
            @Override
            public boolean supportsNullValue() {
                return true;
            }

            @Override
            public SqlFragments createFragments(String name, RDBColumnMetadata column, Term term) {
                assertNull(term.getValue());
                return SqlFragments.of(name, "is not null");
            }
        });
        var query = new QueryOperatorParameter();
        query.setFrom("test");
        query.getWhere().add(Term.of("id", "eq", null));
        query.getWhere().add(Term.of("id", "legacy", null).and("name", "present", null));
        var builder = QueryTermsFragmentBuilder.of(table);
        for (boolean block : List.of(false, true)) {
            builder.setUseBlock(block);
            var request = builder.createFragments(query).toRequest();
            assertTrue(request.getSql(), request.getSql().contains("is not null"));
            assertFalse(request.getSql(), request.getSql().contains("="));
            assertEquals(0, request.getParameters().length);
        }
        var simple = SimpleTermsFragmentBuilder.instance().createTermFragments(table, query.getWhere());
        assertTrue(simple.toRequest().getSql().contains("is not null"));
    }
}
