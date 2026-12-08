package org.hswebframework.ezorm.rdb.operator.dml;

import org.hswebframework.ezorm.core.dsl.Query;
import org.hswebframework.ezorm.rdb.operator.dml.query.BuildParameterQueryOperator;
import org.hswebframework.ezorm.rdb.operator.dml.query.Joins;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;
import org.junit.Assert;
import org.junit.Test;

import static org.hswebframework.ezorm.rdb.operator.dml.query.Selects.count;

public class BuildParameterQueryOperatorTest {

    @Test
    public void test() {
        BuildParameterQueryOperator query = new BuildParameterQueryOperator("u_user");

        query.select(count("id").as("total"))
                .join(Joins.left("detail").as("info"))
                .where(dsl -> dsl.like("name", "1234"))
                .paging(10, 0);

        QueryOperatorParameter parameter = query.getParameter();

        Assert.assertEquals(parameter.getFrom(), "u_user");
        Assert.assertFalse(parameter.getSelect().isEmpty());
        Assert.assertFalse(parameter.getJoins().isEmpty());
        Assert.assertFalse(parameter.getWhere().isEmpty());
        Assert.assertEquals(parameter.getPageIndex(), Integer.valueOf(10));
        Assert.assertEquals(parameter.getPageSize(), Integer.valueOf(0));
    }

    @Test
    public void testFromParameter() {
        BuildParameterQueryOperator query = new BuildParameterQueryOperator("u_user");

        query.setParam(Query.of()
                .select("id", "total")
                .where("name", "1234")
                .doPaging(10,0)
                .getParam());


        QueryOperatorParameter parameter = query.getParameter();

        Assert.assertEquals(parameter.getFrom(), "u_user");
        Assert.assertFalse(parameter.getSelect().isEmpty());
        Assert.assertFalse(parameter.getWhere().isEmpty());
        Assert.assertEquals(parameter.getPageIndex(), Integer.valueOf(10));
        Assert.assertEquals(parameter.getPageSize(), Integer.valueOf(0));
    }


    @Test
    public void logicalStrictModeSurvivesUnrelatedContextReplacement() {
        var param = new org.hswebframework.ezorm.core.param.QueryParam();
        param.setStrictTerm(true);
        java.util.Map<String, Object> context = java.util.Map.of("owner", "scope");
        param.setContext(context);
        var operator = new BuildParameterQueryOperator("test"); operator.setParam(param);
        Assert.assertTrue(param.isStrictTerm());
        Assert.assertTrue(operator.getParameter().isStrictTerm());
        Assert.assertSame(context, param.getContext());
        Assert.assertFalse(context.containsKey(QueryOperatorParameter.STRICT_TERM_KEY));
    }

    @Test
    public void explicitContextModeAndDefaultNullContextArePreserved() {
        var param = new org.hswebframework.ezorm.core.param.QueryParam();
        param.setStrictTerm(true);
        param.setContext(java.util.Map.of(QueryOperatorParameter.STRICT_TERM_KEY, false));
        var operator = new BuildParameterQueryOperator("test"); operator.setParam(param);
        Assert.assertFalse(param.isStrictTerm());
        Assert.assertFalse(operator.getParameter().isStrictTerm());
        var defaults = new BuildParameterQueryOperator("test");
        defaults.setParam(new org.hswebframework.ezorm.core.param.QueryParam());
        Assert.assertNull(defaults.getParameter().getContext());
    }

    @Test
    public void compilerContextIsIndependentAndKeepsOpaqueValues() {
        Object marker = new Object();
        var param = new org.hswebframework.ezorm.core.param.QueryParam();
        java.util.Map<String, Object> context = java.util.Map.of("owner", marker); param.setContext(context);
        var operator = new BuildParameterQueryOperator("test"); operator.setParam(param);
        operator.getParameter().getContext().put(QueryOperatorParameter.STRICT_TERM_KEY, true);
        Assert.assertTrue(operator.getParameter().isStrictTerm());
        Assert.assertFalse(param.isStrictTerm());
        Assert.assertSame(marker, operator.getParameter().getContext().get("owner"));
        Assert.assertEquals(java.util.Map.of("owner", marker), param.getContext());
    }

    @Test
    public void publicContextViewsRemainVisibleToTheQueryBuilder() {
        Object marker = new Object();
        java.util.Map<String, Object> context = java.util.Map.of("owner", marker);
        var param = new org.hswebframework.ezorm.core.param.QueryParam() {
            @Override public java.util.Map<String, Object> getContext() { return context; }
        };
        var operator = new BuildParameterQueryOperator("test"); operator.setParam(param);
        Assert.assertSame(marker, operator.getParameter().getContext().get("owner"));
        Assert.assertNotSame(context, operator.getParameter().getContext());
        Assert.assertSame(context, param.getContext());
    }

}