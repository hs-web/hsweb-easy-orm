package org.hswebframework.ezorm.rdb;

import io.r2dbc.spi.Connection;
import reactor.core.publisher.Mono;

public interface R2dbcConnectionProvider {

    /** 借用已有事务连接，释放由持有者负责。 */
    static R2dbcConnectionProvider borrowed(Connection connection) {
        return new R2dbcConnectionProvider() {
            @Override
            public Mono<Connection> getConnection() {
                return Mono.just(connection);
            }

            @Override
            public Mono<Void> releaseConnection(Connection ignored) {
                return Mono.empty();
            }
        };
    }

    Mono<Connection> getConnection();

    default Mono<Void> releaseConnection(Connection connection) {
        return Mono.from(connection.close());
    }
}
