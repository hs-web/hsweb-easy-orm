package org.hswebframework.ezorm.rdb.operator.builder.fragments.term;

import org.hswebframework.ezorm.core.FeatureId;
import org.hswebframework.ezorm.core.FeatureType;
import org.hswebframework.ezorm.core.meta.Feature;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.metadata.key.ForeignKeyMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBFeatureType;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.TermFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;

import java.util.List;

public interface ForeignKeyTermFragmentBuilder extends Feature {

    String idValue = "foreignKeyTermFragmentBuilder";

    FeatureId<ForeignKeyTermFragmentBuilder> ID = FeatureId.of(idValue);

    @Override
    default String getId() {
        return idValue;
    }

    @Override
    default String getName() {
        return getType().getName();
    }

    @Override
    default FeatureType getType() {
        return RDBFeatureType.foreignKeyTerm;
    }

    // 若目标比较会被略过，不能生成仅包含外键连接条件的 EXISTS。
    static boolean supportsTerm(ForeignKeyMetadata key, String column, Term term) {
        return term.getValue() != null || key.getTarget().getColumn(column)
            .flatMap(target -> target.findFeature(TermFragmentBuilder.createFeatureId(term.getTermType())))
            .map(TermFragmentBuilder::supportsNullValue)
            .orElse(false);
    }

    SqlFragments createFragments(String tableName, ForeignKeyMetadata key, List<Term> terms);

    /** Retains the owning query's build context when compiling a related query. */
    default SqlFragments createFragments(String tableName, ForeignKeyMetadata key, List<Term> terms,
                                        QueryOperatorParameter query) {
        return createFragments(tableName, key, terms);
    }


}
