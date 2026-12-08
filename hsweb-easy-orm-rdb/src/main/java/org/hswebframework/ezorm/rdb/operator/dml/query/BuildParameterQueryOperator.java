package org.hswebframework.ezorm.rdb.operator.dml.query;

import lombok.Getter;
import lombok.SneakyThrows;
import org.hswebframework.ezorm.core.Conditional;
import org.hswebframework.ezorm.core.dsl.Query;
import org.hswebframework.ezorm.core.param.QueryParam;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrapper;
import org.hswebframework.ezorm.rdb.operator.dml.Join;
import org.hswebframework.ezorm.rdb.operator.dml.Operator;
import org.hswebframework.ezorm.rdb.operator.dml.QueryOperator;

import java.util.Arrays;
import java.util.Collection;
import java.util.Map;
import java.util.Set;
import java.util.LinkedHashSet;
import java.util.function.Consumer;

import static org.hswebframework.ezorm.rdb.operator.dml.query.SortOrder.asc;
import static org.hswebframework.ezorm.rdb.operator.dml.query.SortOrder.desc;
@Getter
public class BuildParameterQueryOperator extends QueryOperator {

    protected QueryOperatorParameter parameter;

    public BuildParameterQueryOperator(QueryOperatorParameter parameter) {
        this.parameter = parameter;
    }

    public BuildParameterQueryOperator(String from) {
        parameter = new QueryOperatorParameter();
        parameter.setFrom(from);
    }

    @Override
    public QueryOperator select(Collection<String> columns) {
        for (String column : columns) {
            parameter.getSelect().add(SelectColumn.of(column));
        }
        return this;
    }

    @Override
    public QueryOperator select(String... columns) {
        for (String column : columns) {
            parameter.getSelect().add(SelectColumn.of(column));
        }
        return this;
    }

    @Override
    public QueryOperator select(SelectColumn... column) {
        for (SelectColumn selectColumn : column) {
            parameter.getSelect().add(selectColumn);
        }
        return this;
    }

    @Override
    public QueryOperator selectExcludes(Collection<String> columns) {
        parameter.getSelectExcludes().addAll(columns);
        return this;
    }

    @Override
    public QueryOperator where(Consumer<Conditional<?>> conditionalConsumer) {
        Query<?, QueryParam> query = Query.of();
        conditionalConsumer.accept(query);
        parameter.getWhere().addAll(query.getParam().getTerms());
        return this;
    }

    @Override
    public QueryOperator where(Term term) {
        parameter.getWhere().add(term);
        return this;
    }

    @Override
    public QueryOperator setParam(QueryParam param) {
        QueryOperator operator = this;
        if (param.isPaging()) {
            operator = operator.paging(param.getPageIndex(), param.getPageSize());
        }
        return operator
                .where(param.getTerms())
                .select(param.getIncludes().toArray(new String[0]))
                .selectExcludes(param.getExcludes().toArray(new String[0]))
                .orderBy(param.getSorts()
                              .stream()
                              .map(sort -> "asc".equals(sort.getOrder()) ?
                                      asc(sort.getName())
                                              .value(sort.getValue())
                                              .function(sort.getType())
                                              .options(sort.getOpts()) :
                                      desc(sort.getName())
                                              .value(sort.getValue())
                                              .function(sort.getType())
                                              .options(sort.getOpts())
                              )
                              .toArray(SortOrder[]::new))
                .context(param.copyContext());
    }

    @Override
    public QueryOperator where(Collection<Term> term) {
        parameter.getWhere().addAll(term);
        return this;
    }

    @Override
    public QueryOperator join(Join... joins) {
        for (Join join : joins) {
            parameter.getJoins().add(join);
        }
        return this;
    }

    @Override
    public QueryOperator groupBy(Operator<SelectColumn>... operators) {
        for (Operator<SelectColumn> operator : operators) {
            parameter.getGroupBy().add(operator.get());
        }
        return this;
    }

    @Override
    public QueryOperator groupBy(SelectColumn... operators) {
        for (SelectColumn operator : operators) {
            parameter.getGroupBy().add(operator);
        }
        return this;
    }

    @Override
    public QueryOperator orderBy(SortOrder... operators) {
        for (SortOrder operator : operators) {
            parameter.getOrderBy().add(operator);
        }
        return this;
    }

    @Override
    public QueryOperator having(Operator<?>... operators) {
        return this;
    }


    @Override
    public QueryOperator paging(int pageIndex, int pageSize) {
        parameter.setPageIndex(pageIndex);
        parameter.setPageSize(pageSize);
        return this;
    }

    @Override
    public QueryOperator forUpdate() {
        parameter.setForUpdate(true);
        return this;
    }

    @Override
    public QueryOperator context(Map<String, Object> context) {
        parameter.setContext(context);
        return this;
    }

    @Override
    public QueryOperator bindTables(QueryTableBindings bindings) {
        parameter.setTableBindings(bindings);
        return this;
    }

    @Override
    public QueryTableBindings getTableBindings() {
        QueryTableBindings bindings = parameter.getTableBindings();
        return bindings == null ? QueryTableBindings.EMPTY : bindings;
    }

    @Override
    public Set<String> getTableReferences() {
        Set<String> names = new LinkedHashSet<>(getTableBindings().getTableNames());
        names.add(parameter.getFrom());
        names.add(parameter.getFromAlias());
        if (parameter.getJoins() != null) {
            for (Join join : parameter.getJoins()) {
                names.add(join.getTarget());
                names.add(join.getAlias());
            }
        }
        names.remove(null);
        return Set.copyOf(names);
    }

    @Override
    public SqlRequest getSql() {
        throw new UnsupportedOperationException();
    }

    @Override
    public <E, R> QueryResultOperator<E, R> fetch(ResultWrapper<E, R> wrapper) {
        throw new UnsupportedOperationException();
    }

    @Override
    @SuppressWarnings("all")
    @SneakyThrows
    public QueryOperator clone() {

        return new BuildParameterQueryOperator(parameter.clone());
    }
}
