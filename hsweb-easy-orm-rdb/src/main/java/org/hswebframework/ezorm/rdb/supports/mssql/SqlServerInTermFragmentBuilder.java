package org.hswebframework.ezorm.rdb.supports.mssql;

import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.core.param.TermType;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.EmptySqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.ValuesTable;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.term.InTermFragmentBuilder;

final class SqlServerInTermFragmentBuilder extends InTermFragmentBuilder {
    static final String OPTION_VALUES = "valuesTable";

    SqlServerInTermFragmentBuilder() {
        super(TermType.in, "在...之中", false);
    }

    @Override
    public SqlFragments createFragments(String columnFullName, RDBColumnMetadata column, Term term) {
        if (term.getOptions() == null || !term.getOptions().contains(OPTION_VALUES)) {
            return super.createFragments(columnFullName, column, term);
        }
        var values = convertList(column, term);
        if (values == null || values.isEmpty()) return EmptySqlFragments.INSTANCE;

        // 半连接保留 IN 的集合语义。按数据库排序规则相等的输入不能重复返回同一旧行。
        var rows = new ValuesTable();
        for (Object value : values) {
            rows.nextRow().add(SqlFragments.QUESTION_MARK).addParameter(value);
        }
        return new BatchSqlFragments()
            .addSql(columnFullName, "IN (SELECT v.k FROM")
            .add(rows.build()).addSql("AS v(k))");
    }
}
