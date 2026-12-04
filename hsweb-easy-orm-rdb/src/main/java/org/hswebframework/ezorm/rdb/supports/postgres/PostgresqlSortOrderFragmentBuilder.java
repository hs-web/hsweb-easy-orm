package org.hswebframework.ezorm.rdb.supports.postgres;

import org.hswebframework.ezorm.rdb.metadata.TableOrViewMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.query.SortOrderFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.query.SortOrder;

public class PostgresqlSortOrderFragmentBuilder extends SortOrderFragmentBuilder {
    public PostgresqlSortOrderFragmentBuilder(TableOrViewMetadata metadata) { super(metadata); }

    @Override
    protected SqlFragments createOrder(SqlFragments expression, SortOrder order, Boolean nullsFirst) {
        BatchSqlFragments result = new BatchSqlFragments();
        result.add(expression).addSql(order.getOrder().name());
        if (nullsFirst != null) result.addSql("nulls", nullsFirst ? "first" : "last");
        return result;
    }
}
