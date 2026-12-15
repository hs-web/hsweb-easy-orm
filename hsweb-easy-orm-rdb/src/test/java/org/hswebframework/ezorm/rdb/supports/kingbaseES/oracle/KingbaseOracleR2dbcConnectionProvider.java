package org.hswebframework.ezorm.rdb.supports.kingbaseES.oracle;

import io.r2dbc.spi.Connection;
import io.r2dbc.spi.ConnectionFactories;
import io.r2dbc.spi.ConnectionFactory;
import io.r2dbc.spi.ConnectionFactoryOptions;
import org.hswebframework.ezorm.rdb.R2dbcConnectionProvider;
import reactor.core.publisher.Mono;

public class KingbaseOracleR2dbcConnectionProvider implements R2dbcConnectionProvider {

    private final ConnectionFactory connectionFactory;

    static {
        KingbaseOracleConnectionProvider.load();
    }

    public KingbaseOracleR2dbcConnectionProvider() {
        String username = System.getProperty("kingbase.oracle.username", "system");
        String password = System.getProperty("kingbase.oracle.password", "Kingbase_Test_2026");
        String url = System.getProperty("kingbase.oracle.url",
            KingbaseOracleConnectionProvider.container.getHost() + ":" + KingbaseOracleConnectionProvider.port);
        String db = System.getProperty("kingbase.oracle.db", "test");
        connectionFactory = ConnectionFactories.get(ConnectionFactoryOptions
            .parse("r2dbc:kingbase://" + url + "/" + db + "?mode=oracle")
            .mutate()
            .option(ConnectionFactoryOptions.USER, username)
            .option(ConnectionFactoryOptions.PASSWORD, password)
            .build());
    }

    @Override
    public Mono<Connection> getConnection() {
        return Mono.defer(() -> Mono.from(connectionFactory.create()));
    }

    @Override
    public void releaseConnection(Connection connection) {
        Mono.from(connection.close()).subscribe();
    }
}
