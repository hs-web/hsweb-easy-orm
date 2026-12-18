package org.hswebframework.ezorm.rdb.supports.mssql;

import io.r2dbc.spi.Connection;
import io.r2dbc.spi.ConnectionFactories;
import io.r2dbc.spi.ConnectionFactory;
import io.r2dbc.spi.ConnectionFactoryOptions;
import lombok.SneakyThrows;
import org.hswebframework.ezorm.rdb.R2dbcConnectionProvider;
import reactor.core.publisher.Mono;

import java.net.URL;

import static io.r2dbc.spi.ConnectionFactoryOptions.*;

public class MSSQLR2dbcConnectionProvider implements R2dbcConnectionProvider {

    final ConnectionFactory connectionFactory;

    @SneakyThrows
    public MSSQLR2dbcConnectionProvider() {

        String username = System.getProperty("mssql.username", "sa");
        String password = System.getProperty("mssql.password", "ezorm@PasswOrd");
        String url = System.getProperty("mssql.url", "127.0.0.1:"+MSSQLConnectionProvider.port);

        URL hostUrl = new URL("file://" + url);

        connectionFactory = ConnectionFactories.get(ConnectionFactoryOptions.builder()
                .option(DRIVER, "mssql")
                .option(HOST, hostUrl.getHost())
                .option(PORT, hostUrl.getPort())
                .option(USER, username)
                .option(PASSWORD, password)
//                .option(DATABASE, "dbo")
                .build());

    }

    @Override
    public Mono<Connection> getConnection() {
        return Mono.from(connectionFactory.create());
    }

}
