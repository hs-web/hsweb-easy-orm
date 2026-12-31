package org.hswebframework.ezorm.rdb.operator.builder.fragments.term;

import org.hswebframework.ezorm.core.param.SqlTerm;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.metadata.key.ForeignKeyColumn;
import org.hswebframework.ezorm.rdb.metadata.key.ForeignKeyMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.PrepareSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.query.QuerySqlBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.query.QueryTermsFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.Join;
import org.hswebframework.ezorm.rdb.operator.dml.query.NativeSelectColumn;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;

import java.util.*;

public class DefaultForeignKeyTermFragmentBuilder implements ForeignKeyTermFragmentBuilder {

    public static final DefaultForeignKeyTermFragmentBuilder INSTANCE = new DefaultForeignKeyTermFragmentBuilder();

    @SuppressWarnings("all")
    public SqlFragments createFragments(String tableName, ForeignKeyMetadata key, List<Term> terms) {
        return createFragments(tableName, key, terms, new QueryOperatorParameter());
    }

    @Override
    public SqlFragments createFragments(String tableName, ForeignKeyMetadata key, List<Term> terms,
                                       QueryOperatorParameter query) {

        PrepareSqlFragments sqlFragments = PrepareSqlFragments.of();
        var target = key.getTarget();
        target.findFeature(QuerySqlBuilder.ID)
                .ifPresent(builder -> {
                    QueryOperatorParameter parameter = new QueryOperatorParameter();
                    parameter.setContext(query.getContext() == null ? null : new HashMap<>(query.getContext()));
                    parameter.setTableBindings(query.getTableBindings());
                    parameter.getSelect().add(NativeSelectColumn.of("1"));
                    parameter.setFrom(target.getName());
                    parameter.setFromAlias(key.getAlias());
                    //关联表
                    for (ForeignKeyMetadata middleForeignKey : key.getMiddleForeignKeys()) {
                        Join join = new Join();

                        for (ForeignKeyColumn column : middleForeignKey.getColumns()) {
                            PrepareSqlFragments condition = PrepareSqlFragments.of();
                            condition.addSql(column.getSourceColumn().getFullName(key.getAlias()));
                            condition.addSql("=").addSql(column.getTargetColumn().getFullName());
                            join.getTerms().add(SqlTerm.of(condition.toRequest().getSql()));
                        }

                        if (middleForeignKey.getTerms() != null) {
                            join.getTerms().addAll(middleForeignKey.getTerms());
                        }
                        join.setAlias(middleForeignKey.getTarget().getName());
                        join.setTarget(middleForeignKey.getTarget().getFullName());
                        join.setType(middleForeignKey.getJoinType());
                        join.addAlias(middleForeignKey.getName(),
                                middleForeignKey.getAlias(),
                                middleForeignKey.getTarget().getAlias());
                        parameter.getJoins().add(join);
                    }
                    // 目标表和本次查询的映射决定操作符能力，外键名和 SQL 别名均可限定列。
                    var table = parameter.findTable(target, parameter.getFrom()).orElse(target);
                    var where = QueryTermsFragmentBuilder.of(table, Collections.singleton(key.getName()));
                    var filter = compileGroup(where, parameter, terms);
                    // 非严格查询可忽略带值的未知列并保留固定筛选。省略值本身不能触发关联。
                    if (filter.isEmpty() && terms.stream().allMatch(term -> term.getValue() == null)) {
                        return;
                    }
                    var fixed = compileGroup(where, parameter, key.getTerms());
                    if (filter.isEmpty() && fixed.isEmpty()) {
                        return;
                    }

                    //关联条件
                    for (ForeignKeyColumn column : key.getColumns()) {
                        PrepareSqlFragments condition = PrepareSqlFragments.of();
                        if (column.getSourceColumn().getOwner().getFullName().equals(key.getSource().getFullName())) {
                            condition.addSql(column.getSourceColumn().getFullName(tableName));
                        } else {
                            condition.addSql(column.getSourceColumn().getFullName());
                        }
                        condition.addSql("=").addSql(column.getTargetColumn().getFullName(key.getAlias()));
                        parameter.getWhere().add(SqlTerm.of(condition.toRequest().getSql()));
                    }
                    fixed.ifPresent(parameter.getWhere()::add);
                    filter.ifPresent(parameter.getWhere()::add);
                    SqlRequest request = builder.build(parameter);
                    if (request.isNotEmpty()) {
                        sqlFragments.addSql("exists(", request.getSql(), ")").addParameter(request.getParameters());
                    }
                });

        return sqlFragments;
    }

    // 复用编译结果，保留每组内部的 AND/OR 边界和绑定参数。关联键不参与有效性判断。
    private static Optional<Term> compileGroup(QueryTermsFragmentBuilder where,
                                               QueryOperatorParameter parameter,
                                               List<Term> terms) {
        if (terms == null || terms.isEmpty()) {
            return Optional.empty();
        }
        parameter.getWhere().addAll(terms);
        SqlFragments fragments = where.createFragments(parameter);
        parameter.getWhere().clear();
        if (fragments.isEmpty()) {
            return Optional.empty();
        }
        SqlRequest request = fragments.toRequest();
        Term group = new Term();
        group.setTerms(Collections.singletonList(SqlTerm.of(request.getSql(), request.getParameters())));
        return Optional.of(group);
    }
}
