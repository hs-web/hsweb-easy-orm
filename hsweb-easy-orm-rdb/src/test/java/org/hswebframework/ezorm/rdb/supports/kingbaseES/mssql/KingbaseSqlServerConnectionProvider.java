package org.hswebframework.ezorm.rdb.supports.kingbaseES.mssql;

import lombok.SneakyThrows;
import org.hswebframework.ezorm.rdb.ConnectionProvider;
import org.testcontainers.containers.GenericContainer;
import org.testcontainers.containers.wait.strategy.Wait;
import org.testcontainers.utility.DockerImageName;

import java.sql.Connection;
import java.sql.DriverManager;
import java.time.Duration;

public class KingbaseSqlServerConnectionProvider implements ConnectionProvider {

    static final GenericContainer<?> container = new GenericContainer<>(
        DockerImageName.parse("lxq1102/kingbase-sqlserver:v009r004c019b0004-zh-cn"))
        .withEnv("TZ", "Asia/Shanghai")
        .withEnv("DB_MODE", "sqlserver")
        .withEnv("DB_USER", "system")
        .withEnv("DB_PASSWORD", "Kingbase_Test_2026")
        .withEnv("NEED_START", "yes")
        .withEnv("ENCODING", "UTF-8")
        .withExposedPorts(54321)
        .withSharedMemorySize(256 * 1024 * 1024L)
        .waitingFor(Wait.forSuccessfulCommand(
            "KINGBASE_PASSWORD=Kingbase_Test_2026 /home/kingbase/install/kingbase/bin/ksql"
                + " -h 127.0.0.1 -p 54321 -U system -d test -w -t -A"
                + " -c 'show database_mode' | grep -Fx 'sqlserver'"))
        .withStartupTimeout(Duration.ofMinutes(3));

    static final int port;

    static {
        container.start();
        port = container.getMappedPort(54321);
    }

    static void load() {
    }

    @Override
    @SneakyThrows
    public Connection getConnection() {
        String username = System.getProperty("kingbase.sqlserver.username", "system");
        String password = System.getProperty("kingbase.sqlserver.password", "Kingbase_Test_2026");
        String url = System.getProperty("kingbase.sqlserver.url", container.getHost() + ":" + port);
        String db = System.getProperty("kingbase.sqlserver.db", "test");
        return DriverManager.getConnection("jdbc:kingbase8://" + url + "/" + db, username, password);
    }

    @Override
    @SneakyThrows
    public void releaseConnect(Connection connection) {
        connection.close();
    }
}
