package org.hswebframework.ezorm.rdb.operator.builder.fragments;

import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.core.utils.StringUtils;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.TableOrViewMetadata;
import org.hswebframework.ezorm.rdb.metadata.key.ForeignKeyMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.term.ForeignKeyTermFragmentBuilder;

import java.util.Collections;
import java.util.LinkedList;
import java.util.List;


public class SimpleTermsFragmentBuilder extends AbstractTermsFragmentBuilder<TableOrViewMetadata> {

    private static final SimpleTermsFragmentBuilder INSTANCE = new SimpleTermsFragmentBuilder();
    private static final SimpleTermsFragmentBuilder QUALIFIED = new SimpleTermsFragmentBuilder() {
        @Override
        protected SqlFragments createTermFragments(TableOrViewMetadata table, Term term) {
            return SimpleTermsFragmentBuilder.createByTable(table, term, true);
        }
    };

    private SimpleTermsFragmentBuilder() {

    }

    public static SimpleTermsFragmentBuilder instance() {
        return INSTANCE;
    }

    /** 多个关系同时可见时使用表限定列，避免同名列歧义。 */
    public static SimpleTermsFragmentBuilder qualified() { return QUALIFIED; }

    @Override
    public SqlFragments createTermFragments(TableOrViewMetadata parameter, List<Term> terms) {
        return super.createTermFragments(parameter, terms);
    }

    @Override
    protected SqlFragments createNullTermFragments(TableOrViewMetadata parameter, Term term) {
        return createTermFragments(parameter, term);
    }

    @Override
    protected SqlFragments createTermFragments(TableOrViewMetadata table, Term term) {
        return createByTable(table, term);
    }

    public static SqlFragments createByTable(TableOrViewMetadata table, Term term) {
        return createByTable(table, term, false);
    }

    private static SqlFragments createByTable(TableOrViewMetadata table, Term term, boolean qualified) {
        String columnName = term.getColumn();
        if (columnName == null) {
            if (term.getValue() instanceof NativeSql) {
                NativeSql sql = ((NativeSql) term.getValue());
                return SimpleSqlFragments.of(sql.getSql(), sql.getParameters());
            }
            return EmptySqlFragments.INSTANCE;
        }

        if (columnName.contains(".")) {
            String[] arr = StringUtils.split(columnName,'.');
            if (table.equalsNameOrAlias(arr[0])) {
                columnName = arr[1];
            } else {
                return table
                    .getForeignKey(arr[0])
                    .filter(key -> ForeignKeyTermFragmentBuilder.supportsTerm(key, arr[1], term))
                    .flatMap(key -> key
                        .getSource()
                        .findFeature(ForeignKeyTermFragmentBuilder.ID)
                        .map(builder -> builder.createFragments(table.getName(), key, createForeignKeyTerm(key, term))))
                    .orElse(EmptySqlFragments.INSTANCE);
            }
        }

        RDBColumnMetadata column = table.getColumn(columnName).orElse(null);
        if (column == null) {
            return EmptySqlFragments.INSTANCE;
        }

        TermFragmentBuilder builder = column
            .findFeature(TermFragmentBuilder.createFeatureId(term.getTermType()))
            .orElse(null);

        if (builder != null && (term.getValue() != null || builder.supportsNullValue())) {
            return builder
                .createFragments(qualified ? column.getFullName() : column.getQuoteName(), column, term);
        }

        return EmptySqlFragments.INSTANCE;
    }

    static List<Term> createForeignKeyTerm(ForeignKeyMetadata keyMetadata, Term term) {
        Term copy = term.clone();
        //只要是嵌套到外键表的条件则认为是关联表的条件
        term.setTerms(new LinkedList<>());

        return Collections.singletonList(copy);
    }
}
