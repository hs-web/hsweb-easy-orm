package org.hswebframework.ezorm.rdb;

import lombok.SneakyThrows;
import org.testcontainers.containers.GenericContainer;
import org.testcontainers.containers.wait.strategy.Wait;
import org.testcontainers.containers.wait.strategy.WaitStrategy;
import org.testcontainers.utility.DockerImageName;
import org.testcontainers.utility.MountableFile;

import java.time.Duration;

public class Containers {

    public static GenericContainer<?> newMysql(String version) {
        return new GenericContainer<>(DockerImageName.parse("mysql:" + System.getProperty("test.mysql.version", version)))
                .withEnv("TZ", "Asia/Shanghai")
                .withEnv("MYSQL_ROOT_PASSWORD", "root")
                .withEnv("MYSQL_DATABASE", "ezorm")
                .withCommand("--character-set-server=utf8mb4 --max_connections=1024")
                .withExposedPorts(3306)
                .waitingFor(Wait.forListeningPort());
//                .waitingFor(Wait.forLogMessage(".*ready for connections.*",1));
    }

    public static GenericContainer<?> newPostgresql(String version) {
        return new GenericContainer<>(DockerImageName.parse("postgres:" + System.getProperty("test.postgres.version", version)) + "-alpine")
                .withEnv("TZ", "Asia/Shanghai")
                .withEnv("POSTGRES_PASSWORD", "admin")
                .withEnv("POSTGRES_DB", "ezorm")
                .withCommand("postgres", "-c", "max_connections=500")
                .withExposedPorts(5432)
                .waitingFor(postgresReady(5432));
    }

    // 初始化期间可能仅开放本地套接字，正式服务也可能先监听端口再开始接受连接。
    private static WaitStrategy postgresReady(int port) {
        return Wait.forSuccessfulCommand("pg_isready -q -h 127.0.0.1 -p " + port + " -U postgres -d ezorm")
                   .withStartupTimeout(Duration.ofMinutes(2));
    }

    @SneakyThrows
    public static GenericContainer<?> newVectorPostgresql(String version) {
        return new GenericContainer<>(DockerImageName.parse("timescale/timescaledb-ha:pg" + version))
            .withEnv("TZ", "Asia/Shanghai")
            .withEnv("POSTGRES_PASSWORD", "admin")
            .withEnv("POSTGRES_DB", "ezorm")
            .withCommand("postgres", "-c", "port=5433", "-c", "max_connections=2048")
            .withExposedPorts(5433)
            .withCopyFileToContainer(
                MountableFile.forClasspathResource("sql/init-vector.sql"),
                "/docker-entrypoint-initdb.d/init-vector.sql"
            )
            .waitingFor(postgresReady(5433));
    }

    public static GenericContainer<?> newOracle() {
        return new GenericContainer<>(DockerImageName.parse("iatebes/oracle_11g"))
                .withEnv("TZ", "Asia/Shanghai")
                .withExposedPorts(1521)
                .waitingFor(Wait.forLogMessage(".*opened.*", 1).withStartupTimeout(Duration.ofMinutes(2)));
    }

    public static GenericContainer<?> newMSSQL() {
        return new GenericContainer<>(DockerImageName.parse(System.getProperty("test.mssql.image",
                "mcr.microsoft.com/mssql/server:2017-latest-ubuntu")))
                .withEnv("TZ", "Asia/Shanghai")
                .withEnv("SA_PASSWORD","ezorm@PasswOrd")
                .withEnv("ACCEPT_EULA","y")
                .withEnv("MSSQL_PID","Developer")
                .withExposedPorts(1433)
                .waitingFor(Wait.forLogMessage(".*Service Broker manager has started.*",1).withStartupTimeout(Duration.ofMinutes(2)));
    }

}
