package org.hswebframework.ezorm.rdb.operator.builder.fragments.term;

import org.hswebframework.ezorm.core.dsl.Query;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.key.ForeignKeyBuilder;
import org.hswebframework.ezorm.rdb.metadata.key.ForeignKeyMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.MetadataHelper;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.junit.Assert;
import org.junit.Before;
import org.junit.Test;

import java.util.Collections;

public class DefaultForeignKeyTermFragmentBuilderTest {


    public DefaultForeignKeyTermFragmentBuilder builder;

    public ForeignKeyMetadata foreignKeyMetadata;

    @Before
    public void init() {


        RDBSchemaMetadata metadata = MetadataHelper.createMockSchema();


        builder = new DefaultForeignKeyTermFragmentBuilder();

        metadata.getTableOrView("test")
                .ifPresent(test -> foreignKeyMetadata =
                        test.addForeignKey(ForeignKeyBuilder.builder()
                                .name("test")
                                .target("detail")
                                .terms(Collections.singletonList(new Term().and("id", "1234").or("id", "12345")))
                                .build()
//                                .addMiddle(ForeignKeyBuilder.builder()
//                                        .name("test2")
//                                        .target("test")
//                                        .source("detail")
//                                        .build().addColumn("comment","id"))
                                .addColumn("id","id")));
    }

    @Test
    public void test() {
        SqlFragments fragments = builder
                .createFragments("test", foreignKeyMetadata,
                        Query.of().where("detail.comment", 1)
                                .getParam().getTerms());

        SqlRequest request = fragments.toRequest();
        Assert.assertTrue(request.getSql().contains("exists( select 1 from \"PUBLIC\".detail detail where test.\"ID\" = detail.\"ID\""));
        Assert.assertTrue(request.getSql().contains("detail.\"ID\" = ?"));
        Assert.assertEquals(2, request.getParameters().length);

    }

    @Test
    public void omittedComparisonDoesNotActivateFixedForeignKeyFilters() {
        Assert.assertTrue(builder.createFragments("test", foreignKeyMetadata,
            Collections.singletonList(Term.of("detail.id", "eq", null))).isEmpty());
    }

    @Test
    public void ignoredFixedAndUserTermsCannotProduceABareJoin() {
        var source = MetadataHelper.createMockSchema().getTable("test").orElseThrow();
        var key = source.addForeignKey(ForeignKeyBuilder.builder()
            .target("detail")
            .terms(Collections.singletonList(Term.of("detail.id", "eq", null)))
            .build().addColumn("id", "id"));
        Assert.assertTrue(builder.createFragments("test", key,
            Collections.singletonList(Term.of("missing", "eq", "value"))).isEmpty());
    }

    @Test
    public void strictForeignKeyQueriesRejectUnknownChildConditions() {
        var query = new org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter();
        query.setContext(java.util.Map.of(org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter.STRICT_TERM_KEY, true));
        var terms = java.util.List.of(Term.of("missing", "eq", "value"));
        Assert.assertThrows(UnsupportedOperationException.class,
            () -> builder.createFragments("test", foreignKeyMetadata, terms, query));
        query.setContext(java.util.Map.of());
        Assert.assertFalse(builder.createFragments("test", foreignKeyMetadata, terms, query).isEmpty());
    }

}
