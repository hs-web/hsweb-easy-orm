package org.hswebframework.ezorm.rdb.supports.postgres;

import org.hswebframework.ezorm.rdb.metadata.DataType;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.junit.Assume;
import org.junit.Test;

import java.sql.DriverManager;
import java.sql.JDBCType;
import java.util.List;

import static org.junit.Assert.*;

public class PostgresqlExactStringIntegrationTest {
    @Test
    public void exactStringsKeepDefaultColumnJoinIndexesAndDistinctValues() throws Exception {
        Assume.assumeTrue(Boolean.getBoolean("easyorm.exact-string.integration"));
        RDBColumnMetadata column = new RDBColumnMetadata();
        column.setType(DataType.jdbc(JDBCType.VARCHAR, String.class));
        column.setLength(64);
        column.setExactString(true);
        String type = Dialect.POSTGRES.buildColumnDataType(column);

        try (var connection = DriverManager.getConnection(System.getProperty("easyorm.exact-string.jdbc-url"),
            System.getProperty("easyorm.exact-string.username"), System.getProperty("easyorm.exact-string.password"));
             var statement = connection.createStatement()) {
            statement.execute("create temporary table exact_string_ref(id varchar(64) primary key)");
            statement.execute("create temporary table exact_string_value(id " + type + " primary key)");
            statement.execute("insert into exact_string_ref select 'id-' || i from generate_series(1,10000) i");
            statement.execute("insert into exact_string_value select id from exact_string_ref");
            statement.execute("analyze exact_string_ref");
            statement.execute("analyze exact_string_value");
            try (var rows = statement.executeQuery("explain (format json) select r.id from exact_string_value v "
                + "join exact_string_ref r on r.id=v.id where v.id='id-42'")) {
                assertTrue(rows.next());
                String plan = rows.getString(1);
                assertTrue(plan, plan.contains("exact_string_ref_pkey"));
            }

            List<String> values = List.of("Mode", "mode", "móde", "mode ");
            try (var insert = connection.prepareStatement("insert into exact_string_value values (?)");
                 var query = connection.prepareStatement("select count(*) from exact_string_value where id=?")) {
                for (String value : values) {
                    insert.setString(1, value);
                    assertEquals(1, insert.executeUpdate());
                }
                for (String value : values) {
                    query.setString(1, value);
                    try (var rows = query.executeQuery()) {
                        assertTrue(rows.next());
                        assertEquals(1, rows.getInt(1));
                    }
                }
            }
        }
    }
}
