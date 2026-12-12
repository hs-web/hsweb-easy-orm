package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;

import java.util.List;
import java.util.Objects;

/**
 * 数据库中性“条件批量更新并返回成功行”描述。
 *
 * <p>不包含队列、投递或过程字段；调用方只提供候选条件、更新列和返回列。
 * 方言可将其编译为原子批量语句，未提供优化时由宿主使用通用 CAS 回退。</p>
 */
public record ConditionalUpdateReturningRequest(
    RDBTableMetadata table,
    QueryOperatorParameter candidates,
    UpdateOperatorParameter mutation,
    List<String> returning,
    int limit) {

    public ConditionalUpdateReturningRequest {
        table = Objects.requireNonNull(table, "table");
        candidates = Objects.requireNonNull(candidates, "candidates");
        mutation = Objects.requireNonNull(mutation, "mutation");
        returning = returning == null ? List.of() : List.copyOf(returning);
        if (limit < 1) throw new IllegalArgumentException("limit must be greater than zero");
    }
}
