package org.hswebframework.ezorm.rdb.operator.builder.fragments;

/** 构造 VALUES 派生表。调用方提供每行的列、绑定方式及表别名。 */
public final class ValuesTable {
    private final BatchSqlFragments rows = new BatchSqlFragments();

    /** 开始一行，返回本行内容的写入目标。 */
    public BatchSqlFragments nextRow() {
        return rows.addSql(rows.isEmpty() ? "(VALUES (" : "), (");
    }

    public BatchSqlFragments build() {
        if (rows.isEmpty()) throw new IllegalStateException("VALUES requires at least one row");
        return new BatchSqlFragments().addFragments(rows).addSql("))");
    }
}
