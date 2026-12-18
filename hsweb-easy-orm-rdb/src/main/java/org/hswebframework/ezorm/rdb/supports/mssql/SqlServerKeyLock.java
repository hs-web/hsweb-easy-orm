package org.hswebframework.ezorm.rdb.supports.mssql;

import org.hswebframework.ezorm.rdb.executor.SqlRequests;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.dml.query.ReactiveKeyLock;
import reactor.core.publisher.Mono;

import java.util.List;
import java.util.stream.Collectors;

final class SqlServerKeyLock implements ReactiveKeyLock {

    // 单个参数保留调用方的有符号顺序，兼容没有 OPENJSON 的 SQL Server。
    // 取消订阅后驱动仍会等待响应，整批共用一个截止时间，不改变会话设置。
    private static final String SQL = """
        declare @keys varchar(max) = ?, @pos int = 1, @next int,
                @resource nvarchar(255), @result int, @acquired int = 0;
        declare @size int = len(@keys), @timeout int = @@lock_timeout;
        if @timeout < 0 set @timeout = 5000;
        declare @deadline datetime2 = dateadd(millisecond, @timeout, sysutcdatetime());
        while @pos <= @size
        begin
            set @next = charindex(',', @keys, @pos);
            set @resource = N'easyorm:key:' + substring(@keys, @pos, @next - @pos);
            set @timeout = datediff(millisecond, sysutcdatetime(), @deadline);
            if @timeout < 0 set @timeout = 0;
            exec @result = sys.sp_getapplock @resource, 'Exclusive', 'Transaction', @timeout;
            if @result < 0 break;
            set @acquired += 1;
            set @pos = @next + 1;
        end;
        select @acquired as acquired
        """;

    @Override
    public Mono<Integer> acquire(RDBTableMetadata table, List<Long> ids) {
        String keys = ids.stream().map(Object::toString).collect(Collectors.joining(",", "", ","));
        return table.findFeatureNow(ReactiveSqlExecutor.ID)
                    .select(SqlRequests.of(SQL, keys), ResultWrappers.column("acquired", Number.class::cast))
                    .single()
                    .map(Number::intValue);
    }
}
