package org.hswebframework.ezorm.rdb.operator.dml.upsert;

import org.hswebframework.ezorm.core.FeatureId;
import org.hswebframework.ezorm.core.FeatureType;
import org.hswebframework.ezorm.core.meta.Feature;
import org.hswebframework.ezorm.rdb.metadata.RDBFeatureType;
import org.hswebframework.ezorm.rdb.operator.dml.insert.InsertOperatorParameter;

public interface SaveOrUpdateOperator extends Feature {

    String ID_VALUE = "saveOrUpdateOperator";

    FeatureId<SaveOrUpdateOperator> ID = FeatureId.of(ID_VALUE);

    @Override
    default String getId() {
        return ID_VALUE;
    }

    @Override
    default String getName() {
        return getType().getName();
    }

    @Override
    default FeatureType getType() {
        return RDBFeatureType.saveOrUpdateOperator;
    }

    SaveResultOperator execute(UpsertOperatorParameter parameter);
    /** 未声明完整快照NULL覆盖能力的provider使用既有通用批量实现。 */
    default boolean supportsUpdateNulls() { return false; }
    /** 有序请求须保留全部选项（包括NULL覆盖）；不能处理的形态必须回退或拒绝。与旧NULL覆盖分流独立。 */
    default boolean supportsOrderedUpdate() { return false; }

}
