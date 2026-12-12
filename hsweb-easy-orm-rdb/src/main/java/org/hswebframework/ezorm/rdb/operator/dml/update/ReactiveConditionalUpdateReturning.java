package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.hswebframework.ezorm.core.FeatureId;
import org.hswebframework.ezorm.core.meta.Feature;
import org.hswebframework.ezorm.rdb.metadata.RDBFeatureType;
import reactor.core.publisher.Mono;

import java.util.List;
import java.util.Map;

/**
 * RDB 通用原子语义：对有限候选执行条件更新，并返回实际更新成功的行快照。
 *
 * <p>数据库方言只负责编译并发安全的批量语句；它不解释业务状态、租约、重试或外部副作用。
 * 没有该能力时，调用方应使用等价的条件 CAS 回退。</p>
 */
public interface ReactiveConditionalUpdateReturning extends Feature {
    String ID_VALUE = "reactiveConditionalUpdateReturning";
    FeatureId<ReactiveConditionalUpdateReturning> ID = FeatureId.of(ID_VALUE);

    @Override
    default String getId() { return ID_VALUE; }

    @Override
    default String getName() { return "条件批量更新返回"; }

    @Override
    default RDBFeatureType getType() { return RDBFeatureType.updateReturning; }

    Mono<List<Map<String, Object>>> execute(ConditionalUpdateReturningRequest request);
}
