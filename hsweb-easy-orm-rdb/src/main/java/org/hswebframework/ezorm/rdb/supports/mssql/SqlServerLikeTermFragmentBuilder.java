package org.hswebframework.ezorm.rdb.supports.mssql;

import org.hswebframework.ezorm.rdb.operator.builder.fragments.term.LikeTermFragmentBuilder;

public class SqlServerLikeTermFragmentBuilder extends LikeTermFragmentBuilder {
    public SqlServerLikeTermFragmentBuilder(boolean not) { super(not); }

    @Override
    protected String escapeLiteral(String value) {
        return super.escapeLiteral(value).replace("[", "![");
    }
}
