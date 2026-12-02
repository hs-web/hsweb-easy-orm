package org.hswebframework.ezorm.rdb.operator.builder.fragments.query;

import org.hswebframework.ezorm.core.FeatureId;
import org.hswebframework.ezorm.core.meta.Feature;
import org.hswebframework.ezorm.rdb.metadata.RDBFeatureType;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;

/**
 * 可选的派生查询投影优化；未注册时调用方保持原查询。
 * 不保证物化或跨引用只执行一次，范围和权限应先应用在输入的纯 SELECT 内。
 */
@FunctionalInterface
public interface DerivedQueryFragmentBuilder extends Feature {
    FeatureId<DerivedQueryFragmentBuilder> ID = FeatureId.of("derivedQueryFragmentBuilder");

    @Override
    default String getId() { return ID.getId(); }

    @Override
    default String getName() { return "派生查询投影"; }

    @Override
    default RDBFeatureType getType() { return RDBFeatureType.fragment; }

    /** 优先保留计算投影边界；调用方仍负责外层派生表括号与别名。 */
    SqlFragments createFragments(SqlFragments query);
}
