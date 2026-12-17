package org.hswebframework.ezorm.rdb.executor.reactive.r2dbc;

import io.r2dbc.spi.*;
import lombok.Getter;
import lombok.Setter;
import lombok.extern.slf4j.Slf4j;
import org.hswebframework.ezorm.core.CastUtil;
import org.hswebframework.ezorm.rdb.codec.LongCharSequence;
import org.hswebframework.ezorm.rdb.executor.BatchSqlRequest;
import org.hswebframework.ezorm.rdb.executor.DefaultColumnWrapperContext;
import org.hswebframework.ezorm.rdb.executor.NullValue;
import org.hswebframework.ezorm.rdb.executor.R2dbcParameterBinder;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.TransactionIsolation;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrapper;
import org.reactivestreams.Publisher;
import org.slf4j.Logger;
import reactor.core.publisher.*;

import java.time.LocalDateTime;
import java.time.ZoneOffset;
import java.util.Date;
import java.util.List;
import java.util.Objects;
import java.util.function.Function;
import java.util.stream.Collectors;

import static org.hswebframework.ezorm.rdb.utils.SqlUtils.*;

/**
 * 基于r2dbc的响应式sql执行器
 * 默认按配置的参数名称绑定，保留原生具名 SQL 的参数编号和重复引用语义。
 *
 * @author zhouhao
 * @since 4.0
 */
@Slf4j
public abstract class R2dbcReactiveSqlExecutor implements ReactiveSqlExecutor {

    private static final int BIND_NAME_CACHE_SIZE = 1 << 16;

    private volatile BindNameCache bindNameCache;

    @Getter
    @Setter
    private Logger logger = R2dbcReactiveSqlExecutor.log;

    /**
     * 获取连接
     *
     * @return r2dbc Connection
     */
    @Deprecated
    protected abstract Mono<Connection> getConnection();

    @Override
    public Mono<TransactionIsolation> transactionIsolation() {
        return doInConnection(connection -> Mono.justOrEmpty(connection.getTransactionIsolationLevel()))
            .map(R2dbcReactiveSqlExecutor::toTransactionIsolation)
            .single(TransactionIsolation.UNKNOWN);
    }

    static TransactionIsolation toTransactionIsolation(IsolationLevel level) {
        if (IsolationLevel.READ_COMMITTED.equals(level)) {
            return TransactionIsolation.READ_COMMITTED;
        }
        if (IsolationLevel.REPEATABLE_READ.equals(level)) {
            return TransactionIsolation.REPEATABLE_READ;
        }
        if (IsolationLevel.SERIALIZABLE.equals(level)) {
            return TransactionIsolation.SERIALIZABLE;
        }
        if (IsolationLevel.READ_UNCOMMITTED.equals(level)) {
            return TransactionIsolation.READ_UNCOMMITTED;
        }
        return TransactionIsolation.UNKNOWN;
    }

    protected <T> Flux<T> doInConnection(Function<Connection, Publisher<T>> handler) {
        return getConnection()
            .flatMapMany(source -> Flux
                .from(handler.apply(source))
                .doFinally(signal -> releaseConnection(signal, source)));
    }

    /**
     * 释放连接，不建议实现此方法，{@link R2dbcReactiveSqlExecutor#doInConnection(Function)}
     *
     * @param type       type
     * @param connection connection
     */
    protected abstract void releaseConnection(SignalType type, Connection connection);

    enum Interrupted {
        instance;

        static boolean nonInterrupted(Object o) {
            return o != instance;
        }
    }

    protected enum Operation {
        select,
        execute
    }

    @SuppressWarnings("all")
    protected <T> Flux<T> doExecute(Operation operation,
                                    Logger logger,
                                    Connection connection,
                                    SqlRequest request,
                                    Function<Result, Publisher<T>> mapper) {
        return Flux
            .defer(() -> this.prepareStatement(connection.createStatement(request.getSql()), request).execute())
            .flatMap(mapper)
            .doOnSubscribe(subscription -> printSql(logger, request))
            .doOnError(err -> logger.error("==>      Error: {}", request.toNativeSql(), err));
    }

    /**
     * 使用指定的Connection执行SQL并返回执行结果
     *
     * @param connection Connection
     * @param request    SQL
     * @return 执行结果
     */
    @SuppressWarnings("all")
    protected <T> Flux<T> doExecute(Operation operation,
                                    Connection connection,
                                    SqlRequest request,
                                    Function<Result, Publisher<T>> mapper) {
        return Flux.deferContextual(ctx -> {
            return doExecute(operation,
                             ctx.getOrDefault(Logger.class, this.logger),
                             connection,
                             request,
                             mapper);
        });
    }

    /**
     * 执行SQL并返回执行结果,多个SQL将使用同一个Connection执行
     *
     * @param sqlRequestFlux SQL流
     * @return 执行结果
     */
    private <T> Flux<T> doExecute(Operation operation, Logger logger, Flux<SqlRequest> sqlRequestFlux, Function<Result, Publisher<T>> mapper) {
        return doInConnection(connection -> sqlRequestFlux
            .concatMap(sqlRequest -> this.doExecute(operation, logger, connection, sqlRequest, mapper)));
    }

    private <T> Flux<T> doExecute(Operation operation, Flux<SqlRequest> sqlRequestFlux, Function<Result, Publisher<T>> mapper) {
        return Flux.deferContextual(ctx -> doExecute(operation, ctx.getOrDefault(Logger.class, logger), sqlRequestFlux, mapper));
    }

    @Override
    public Mono<Integer> update(Publisher<SqlRequest> request) {
        return Mono.deferContextual(ctx -> {
            Logger _logger = ctx.getOrDefault(Logger.class, logger);
            return this
                .doExecute(Operation.execute, _logger, toFlux(request), Result::getRowsUpdated)
                .doOnNext(count -> _logger.debug("==>    Updated: {}", count))
                .reduce(0, (l, r) -> l + r.intValue());
        });
    }

    @Override
    public Mono<Void> execute(Publisher<SqlRequest> request) {
        return this.doExecute(Operation.execute, toFlux(request), Result::getRowsUpdated).then();
    }

    private <E> Flux<E> wrapResult(Result result, ResultWrapper<E, ?> wrapper) {
        return Flux
            .from(result.map((row, meta) -> {
                      //查询结果的列名
                      List<String> columns = meta
                          .getColumnMetadatas()
                          .stream()
                          .map(ColumnMetadata::getName)
                          .collect(Collectors.toList());

                      wrapper.beforeWrap(() -> columns);
                      E e = wrapper.newRowInstance();
                      for (int i = 0, len = columns.size(); i < len; i++) {
                          String column = columns.get(i);
                          Object value = row.get(i);

                          DefaultColumnWrapperContext<E> context = new DefaultColumnWrapperContext<>(i, column, value, e);

                          wrapper.wrapColumn(context);
                          e = context.getRowInstance();
                      }
                      //中断转换
                      if (!wrapper.completedWrapRow(e)) {
                          return Interrupted.instance;
                      }
                      return e;
                  })
            )
            .takeWhile(Interrupted::nonInterrupted)
            .map(CastUtil::<E>cast);
    }

    @Override
    public <E> Flux<E> select(Publisher<SqlRequest> request, ResultWrapper<E, ?> wrapper) {
        return this
            .doExecute(Operation.select, this.toFlux(request), result -> this.wrapResult(result, wrapper))
            .doAfterTerminate(wrapper::completedWrap);
    }

    /**
     * 将SQL流转为Flux
     *
     * @param request
     * @return
     */
    @SuppressWarnings("all")
    protected Flux<SqlRequest> toFlux(Publisher<SqlRequest> request) {

        return Flux
            .from(request)
            .flatMap(sql -> {
                //批量SQL
                if (sql instanceof BatchSqlRequest) {
                    return Flux.concat(Flux.just(sql), Flux.fromIterable(((BatchSqlRequest) sql).getBatch()));
                }
                return Flux.just(sql);
            })
            //忽略空SQL
            .filter(SqlRequest::isNotEmpty)
            .map(this::convertRequest);
    }

    /**
     * 转换SQL为R2dbcSqlRequest,由于不同数据库的预编译占位符不同,需要进行转换
     *
     * @param sqlRequest SqlRequest
     * @return SqlRequest
     */
    protected SqlRequest convertRequest(SqlRequest sqlRequest) {
        return R2dbcSqlRequest.of(getBindFirstIndex(), getBindSymbol(), sqlRequest);
    }

    /**
     * @return 预编译参数绑定占位符
     */
    protected String getBindSymbol() {
        return "$";
    }

    /**
     * @return 预编译参数绑定起始索引
     */
    protected int getBindFirstIndex() {
        return 1;
    }

    private String getBindName(int index) {
        String symbol = getBindSymbol();
        int firstIndex = getBindFirstIndex();
        if (index < 0 || index >= BIND_NAME_CACHE_SIZE) {
            return symbol + (index + firstIndex);
        }
        BindNameCache cache = bindNameCache;
        if (cache == null || cache.firstIndex != firstIndex || !Objects.equals(cache.symbol, symbol)) {
            // 配置与数组一起发布，配置变化或并发初始化不会混用不同布局的名称。
            cache = new BindNameCache(symbol, firstIndex);
            bindNameCache = cache;
        }
        String name = cache.names[index];
        if (name == null) {
            name = symbol + (index + firstIndex);
            // String 不可变；并发首次访问允许计算相同内容，不在每次绑定时加锁。
            cache.names[index] = name;
        }
        return name;
    }

    private static final class BindNameCache {
        private final String symbol;
        private final int firstIndex;
        private final String[] names = new String[BIND_NAME_CACHE_SIZE];

        private BindNameCache(String symbol, int firstIndex) {
            this.symbol = symbol;
            this.firstIndex = firstIndex;
        }
    }

    protected void bindNull(Statement statement, int index, Class<?> type) {
        if (type == Date.class) {
            type = LocalDateTime.class;
        }
        // 原生命名参数的出现顺序及重复次数不一定等于参数编号。
        statement.bindNull(getBindName(index), type);
    }

    protected void bind(Statement statement, int index, Object value) {
        //时间需要转换为LocalDateTime
        if (value instanceof Date) {
            value = ((Date) value)
                .toInstant()
                .atZone(ZoneOffset.systemDefault())
                .toLocalDateTime();
        }
        statement.bind(getBindName(index), value);
    }

    protected Statement prepareStatement(Statement statement, SqlRequest request) {
        if (request.isEmpty() || request.getParameters() == null) {
            return statement;
        }
        int index = 0;
        for (Object parameter : request.getParameters()) {
            if (parameter == null) {
                bindNull(statement, index, String.class);
            } else if (parameter instanceof R2dbcParameterBinder binder) {
                binder.bind(statement, getBindName(index));
            } else if (parameter instanceof NullValue nullValue) {
                Class<?> javaType = nullValue.getType();
                if (javaType == LongCharSequence.class) {
                    // 空字符,批量保存时,有的数据库不同行不能有的设置null有的不设置.
                    bindNull(statement, index, Clob.class);
                }else {
                    bindNull(statement, index, javaType);
                }

            } else {
                // convert clob
                if (parameter instanceof LongCharSequence cb) {
                    parameter = Clob.from(Mono.just(cb.source()));
                }
                bind(statement, index, parameter);
            }
            index++;
        }
        return statement;
    }
}
