package org.hswebframework.ezorm.rdb.supports.postgres;

import org.hswebframework.ezorm.rdb.executor.SqlRequests;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.dml.query.ReactiveKeyLock;
import reactor.core.publisher.Mono;

import java.util.List;

public final class PostgresqlKeyLock implements ReactiveKeyLock {

    // openGauss 支持相同的事务锁，等待由数据库控制。
    public static final ReactiveKeyLock DATABASE_TIMEOUT = (table, ids) -> acquire(table, ids, """
        select count(*) as acquired from (
            select pg_advisory_xact_lock(k)
            from unnest(cast(? as bigint[])) as keys(k)
            where k is not null
            order by k
        ) held
        """);

    // lock_timeout 对每次等锁单独计时。整批只计算一次截止时间，按 CASE 顺序仅在竞争时
    // 临时设置剩余毫秒数，获取后恢复外层事务的值。发生 SQL 错误时由事务回滚恢复。
    private static final String SQL = """
        with budget as (
            select saved, clock_timestamp() + coalesce(nullif(saved, '0'), '5s')::interval as deadline
            from (select current_setting('lock_timeout') as saved) settings
        )
        select count(held) as acquired from (
            select case
                when pg_try_advisory_xact_lock(k) then saved
                when clock_timestamp() >= deadline then null
                when set_config('lock_timeout',
                    greatest(1, (extract(epoch from deadline - clock_timestamp()) * 1000)::bigint)::text,
                    true) is null then null
                when pg_advisory_xact_lock(k) is not null then set_config('lock_timeout', saved, true)
            end as held
            from unnest(cast(? as bigint[])) as keys(k) cross join budget
            where k is not null
            order by k
        ) locked
        """;

    @Override
    public Mono<Integer> acquire(RDBTableMetadata table, List<Long> ids) {
        return acquire(table, ids, SQL);
    }

    private static Mono<Integer> acquire(RDBTableMetadata table, List<Long> ids, String sql) {
        // 以单个数组参数绑定，避免 varargs 将每个键展开为单独的参数。
        var request = SqlRequests.of(sql, (Object) ids.toArray(Long[]::new));
        return table.findFeatureNow(ReactiveSqlExecutor.ID)
                    .select(request, ResultWrappers.column("acquired", Number.class::cast))
                    .single()
                    .map(Number::intValue);
    }
}
