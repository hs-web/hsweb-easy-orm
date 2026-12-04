package org.hswebframework.ezorm.rdb.operator.builder.fragments.term;

import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.core.param.TermType;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.PrepareSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;

import java.util.ArrayList;
import java.util.List;

public class LikeTermFragmentBuilder extends AbstractTermFragmentBuilder {
    public static final String OPTION_REVERSAL = "reversal";
    public static final String OPTION_START_WITH = "startWith";
    public static final String OPTION_END_WITH = "endWith";
    public static final String OPTION_IGNORE_CASE = "ignoreCase";
    public static final String OPTION_LITERAL = "literal";
    private final boolean not;

    public LikeTermFragmentBuilder(boolean not) {
        super(not ? TermType.nlike : TermType.like, not ? "Not Like" : "Like");
        this.not = not;
    }

    @Override
    public SqlFragments createFragments(String columnFullName, RDBColumnMetadata column, Term term) {

        boolean reversal = term.getOptions().contains(OPTION_REVERSAL);
        boolean startWith = term.getOptions().contains(OPTION_START_WITH);
        boolean endWith = term.getOptions().contains(OPTION_END_WITH);
        boolean ignoreCase = term.getOptions().contains(OPTION_IGNORE_CASE);
        boolean literal = term.getOptions().contains(OPTION_LITERAL);
        Dialect dialect = column == null ? Dialect.H2 : column.getDialect();

        SqlFragments left;
        SqlFragments right;
        if (reversal) {
            left = PrepareSqlFragments.of()
                .add(SqlFragments.QUESTION_MARK)
                .addParameter(term.getValue());
            right = createReversalPattern(columnFullName, dialect, startWith, endWith);
        } else {
            Object pattern = term.getValue();
            if (literal && pattern != null) {
                String escaped = escapeLiteral(String.valueOf(pattern));
                pattern = (startWith ? "%" : "") + escaped + (endWith ? "%" : "");
            }
            left = SqlFragments.of(columnFullName);
            right = PrepareSqlFragments.of()
                .add(SqlFragments.QUESTION_MARK)
                .addParameter(pattern);
        }
        SqlFragments fragments = dialect.buildLike(left, right, not, ignoreCase);
        return literal && !reversal ? new BatchSqlFragments().add(fragments).addSql("escape '!'") : fragments;
    }

    /** literal 仅处理参数模式；通配符在转义后按 startWith/endWith 选项添加。 */
    protected String escapeLiteral(String value) {
        return value.replace("!", "!!").replace("%", "!%").replace("_", "!_");
    }

    private SqlFragments createReversalPattern(String columnFullName,
                                                Dialect dialect,
                                                boolean startWith,
                                                boolean endWith) {
        List<SqlFragments> expressions = new ArrayList<>(3);
        if (startWith) {
            expressions.add(SqlFragments.of("'%'"));
        }
        expressions.add(SqlFragments.of(columnFullName));
        if (endWith) {
            expressions.add(SqlFragments.of("'%'"));
        }
        return dialect.buildConcat(expressions.toArray(new SqlFragments[0]));
    }
}
