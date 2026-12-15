package org.hswebframework.ezorm.rdb.supports.kingbaseES.mssql;

import io.r2dbc.spi.Connection;
import io.r2dbc.spi.ConnectionFactories;
import io.r2dbc.spi.ConnectionFactory;
import io.r2dbc.spi.ConnectionFactoryOptions;
import org.hswebframework.ezorm.rdb.R2dbcConnectionProvider;
import reactor.core.publisher.Mono;

public class KingbaseSqlServerR2dbcConnectionProvider implements R2dbcConnectionProvider {

    private final ConnectionFactory connectionFactory;

    static {
        KingbaseSqlServerConnectionProvider.load();
    }

    public KingbaseSqlServerR2dbcConnectionProvider() {
        String username = System.getProperty("kingbase.sqlserver.username", "system");
        String password = System.getProperty("kingbase.sqlserver.password", "Kingbase_Test_2026");
        String url = System.getProperty("kingbase.sqlserver.url",
            KingbaseSqlServerConnectionProvider.container.getHost() + ":" + KingbaseSqlServerConnectionProvider.port);
        String db = System.getProperty("kingbase.sqlserver.db", "test");
        connectionFactory = ConnectionFactories.get(ConnectionFactoryOptions
            .parse("r2dbc:kingbase://" + url + "/" + db + "?mode=sqlserver")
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
