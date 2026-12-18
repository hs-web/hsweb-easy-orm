package org.hswebframework.ezorm.rdb.supports.postgres;

import org.hswebframework.ezorm.rdb.executor.SqlRequests;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.dml.query.ReactiveKeyLock;
import reactor.core.publisher.Mono;

import java.util.List;

public final class PostgresqlKeyLock implements ReactiveKeyLock {

    private static final String SQL = """
        select count(*) as acquired from (
            select pg_advisory_xact_lock(k)
            from unnest(cast(? as bigint[])) as keys(k)
            where k is not null
            order by k
        ) held
        """;

    @Override
    public Mono<Integer> acquire(RDBTableMetadata table, List<Long> ids) {
        // 以单个数组参数绑定，避免 varargs 将每个键展开为单独的参数。
        var request = SqlRequests.of(SQL, (Object) ids.toArray(Long[]::new));
        return table.findFeatureNow(ReactiveSqlExecutor.ID)
                    .select(request, ResultWrappers.column("acquired", Number.class::cast))
                    .single()
                    .map(Number::intValue);
    }
}
