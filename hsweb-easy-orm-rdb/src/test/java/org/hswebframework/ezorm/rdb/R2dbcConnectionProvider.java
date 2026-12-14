package org.hswebframework.ezorm.rdb;

import io.r2dbc.spi.Connection;
import reactor.core.publisher.Mono;

public interface R2dbcConnectionProvider {

    Mono<Connection> getConnection();

    default Mono<Void> releaseConnection(Connection connection) {
        return Mono.from(connection.close());
    }
}
