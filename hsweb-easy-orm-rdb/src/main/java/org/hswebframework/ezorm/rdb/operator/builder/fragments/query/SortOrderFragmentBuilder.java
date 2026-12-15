package org.hswebframework.ezorm.rdb.operator.builder.fragments.query;

import lombok.AllArgsConstructor;
import lombok.AccessLevel;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.TableOrViewMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.EmptySqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.PrepareSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.function.FunctionFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;
import org.hswebframework.ezorm.rdb.operator.dml.query.SortOrder;
import reactor.function.Function3;

import static java.util.Optional.*;

/**
 * Builds ordering for the current query, resolving joined columns through the parameter's
 * table bindings and schema fallback. It does not add joins or modify shared metadata.
 */
@AllArgsConstructor(access = AccessLevel.PROTECTED)
public class SortOrderFragmentBuilder implements QuerySqlFragmentBuilder {

    private TableOrViewMetadata metadata;

    public static SortOrderFragmentBuilder of(TableOrViewMetadata metadata) {
        return new SortOrderFragmentBuilder(metadata);
    }

    @Override
    public SqlFragments createFragments(QueryOperatorParameter parameter) {
        PrepareSqlFragments fragments = PrepareSqlFragments.of();

        int index = 0, valueIndex = 0;
        PrepareSqlFragments orderByValue = null;

        for (SortOrder sortOrder : parameter.getOrderBy()) {
            Object value = sortOrder.getValue();
            if (null != value) {
                valueIndex++;
                if (orderByValue == null) {
                    orderByValue = PrepareSqlFragments.of();
                    orderByValue.addSql("case");
                }
                orderByValue.addSql("when")
                            .addFragments(createOrder(
                                    sortOrder,
                                    parameter,
                                    (name, column, order) -> PrepareSqlFragments
                                            .of()
                                            .addSql(name, "= ?")
                                            .addParameter(column.encode(order.getValue()))));

                orderByValue.addSql("then", String.valueOf(sortOrder.getOrder() == SortOrder.Order.desc ? 10000 + valueIndex : valueIndex));
                continue;
            }

            SqlFragments orderFragments = createOrder(sortOrder, parameter, this::createOrder);
            if (orderFragments.isNotEmpty()) {
                if (index++ != 0) {
                    fragments.addSql(",");
                }
                fragments.addFragments(orderFragments);
            }
        }

        if (null != orderByValue) {
            orderByValue.addSql("else 10000 end");

            if (fragments.isNotEmpty()) {
                orderByValue.addSql(",");
                orderByValue.addFragments(fragments);
            }
            return orderByValue;
        }

        return fragments;
    }

    private SqlFragments createOrder(String fullName, RDBColumnMetadata column, SortOrder order) {


        SqlFragments fragments = ofNullable(order.getFunction())
                .flatMap(function -> column.findFeature(FunctionFragmentBuilder.createFeatureId(function)))
                .map(builder -> builder.create(fullName, column, order))
                .orElseGet(() -> PrepareSqlFragments.of().addSql(fullName));

        Object nulls = order.getOpts() == null ? null : order.getOpts().get("nulls");
        if (nulls != null && !"first".equals(nulls) && !"last".equals(nulls)) {
            throw new IllegalArgumentException("nulls must be first or last");
        }
        return createOrder(fragments, order, nulls == null ? null : "first".equals(nulls));
    }

    /** 默认使用标准 CASE；数据库可通过排序 Feature 提供等价原生实现。 */
    protected SqlFragments createOrder(SqlFragments expression, SortOrder order, Boolean nullsFirst) {
        BatchSqlFragments result = new BatchSqlFragments();
        if (nullsFirst != null) {
            result.addSql("case when").add(expression).addSql("is null then", nullsFirst ? "0" : "1",
                "else", nullsFirst ? "1" : "0", "end,");
        }
        return result.add(expression).addSql(order.getOrder().name());
    }


    private SqlFragments createOrder(SortOrder order,
                                     QueryOperatorParameter parameter,
                                     Function3<String, RDBColumnMetadata, SortOrder, SqlFragments> builder) {
        String column = order.getColumn();
        if (column.contains(".")) {
            String[] arr = column.split("[.]");
            if (arr[0].equals(parameter.getFrom()) || arr[0].equals(parameter.getFromAlias())) {
                column = arr[1];
            } else {
                //关联表
                return parameter
                        .findJoin(arr[0])
                        .flatMap(join -> parameter.findTable(metadata, join.getTarget())
                                .flatMap(table -> table.getColumn(arr[1]))
                                .map(joinColumn -> builder.apply(joinColumn.getFullName(join.getAlias()), joinColumn, order))
                        )
                        .orElse(EmptySqlFragments.INSTANCE);
            }
        }

        return metadata.getColumn(column)
                       .map(orderColumn -> builder.apply(columnName(parameter, orderColumn), orderColumn, order))
                       .orElse(EmptySqlFragments.INSTANCE);
    }


    /** 派生表可将原列映射到投影名，排序方向、优先值和空值规则保持一致。 */
    protected String columnName(QueryOperatorParameter parameter, RDBColumnMetadata column) {
        return column.getFullName(parameter.getFromAlias());
    }

    @Override
    public String getId() {
        return sortOrder;
    }

    @Override
    public String getName() {
        return "排序";
    }
}
