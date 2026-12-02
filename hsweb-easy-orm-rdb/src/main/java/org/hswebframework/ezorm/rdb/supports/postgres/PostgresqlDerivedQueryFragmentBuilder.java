package org.hswebframework.ezorm.rdb.supports.postgres;

import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.query.DerivedQueryFragmentBuilder;

public class PostgresqlDerivedQueryFragmentBuilder implements DerivedQueryFragmentBuilder {
    public static final PostgresqlDerivedQueryFragmentBuilder INSTANCE = new PostgresqlDerivedQueryFragmentBuilder();

    @Override
    public SqlFragments createFragments(SqlFragments query) {
        // OFFSET 0 保留投影边界，也兼容不支持 AS MATERIALIZED 的旧版本。
        return new BatchSqlFragments().addSql("select * from (").add(query).addSql(") projected_ offset 0");
    }
}
