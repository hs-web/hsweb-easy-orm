package org.hswebframework.ezorm.rdb.operator.dml.upsert;

import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.SyncSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.NullValue;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrapper;
import org.hswebframework.ezorm.rdb.metadata.*;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.junit.Test;

import java.sql.JDBCType;
import java.util.*;

import static org.junit.Assert.*;

public class UpsertReplacementTest {
    @Test
    public void unknownProviderUsesExistingGenericBatchInsteadOfRejectingNullReplacement() {
        var executor = new Capture();
        var table = table(executor);
        table.addFeature((SaveOrUpdateOperator) parameter -> { throw new AssertionError("unsupported native path"); });
        DefaultUpsertOperator.of(table).columns("id", "payload").values("a", null).updateNulls(true).execute().sync();
        assertTrue(executor.requests.get(0).getSql().startsWith("update"));
        assertTrue(Arrays.stream(executor.requests.get(0).getParameters()).anyMatch(NullValue.class::isInstance));
    }
    @Test
    public void genericBatchKeepsNullReplacementAndDoesNotInsertExcludedRows() {
        var executor = new Capture();
        var table = table(executor);
        var result = DefaultUpsertOperator.of(table).columns("id", "payload", "revision", "acceptEqual")
            .values("a", null, 2L, false).updateNulls(true).where(query -> query.lt("revision", 2L)).execute().sync();
        assertEquals(0, result.getTotal());
        assertEquals(2, executor.requests.size());
        assertTrue(executor.requests.get(0).getSql().startsWith("update"));
        assertTrue(Arrays.stream(executor.requests.get(0).getParameters()).anyMatch(NullValue.class::isInstance));
        assertFalse(executor.requests.get(0).getSql().contains("=true"));
        assertTrue(executor.requests.get(1).getSql().toLowerCase().startsWith("select"));
    }

    @Test
    public void genericDoNothingOnlyProbesExistingIdentity() {
        var executor = new Capture();
        var table = table(executor);
        DefaultUpsertOperator.of(table).columns("id", "payload").values("a", "replacement")
            .doNothingOnConflict(true).execute().sync();
        assertEquals(1, executor.requests.size());
        assertTrue(executor.requests.get(0).getSql().toLowerCase().startsWith("select"));
    }

    @Test
    public void incompleteCompositeIdentityNeverUpdatesPartialKey() {
        var executor = new Capture();
        var table = table(executor);
        var tenant = column("tenant", JDBCType.VARCHAR, String.class); tenant.setPrimaryKey(true); table.addColumn(tenant);
        DefaultUpsertOperator.of(table).columns("id", "payload", "revision", "acceptEqual")
            .values("a", "value", 2L, false).updateNulls(true).where(query -> query.lt("revision", 2L)).execute().sync();
        assertEquals(1, executor.requests.size());
        assertTrue(executor.requests.get(0).getSql().startsWith("insert"));
    }

    static RDBTableMetadata table(Capture executor) {
        var database = new RDBDatabaseMetadata(Dialect.POSTGRES);
        var schema = new RDBSchemaMetadata("public"); database.addSchema(schema); database.setCurrentSchema(schema);
        var table = new RDBTableMetadata("versioned_batch"); schema.addTable(table); table.addFeature(executor);
        var id = column("id", JDBCType.VARCHAR, String.class); id.setPrimaryKey(true); table.addColumn(id);
        table.addColumn(column("payload", JDBCType.VARCHAR, String.class));
        table.addColumn(column("revision", JDBCType.BIGINT, Long.class));
        table.addColumn(column("acceptEqual", JDBCType.BOOLEAN, Boolean.class));
        table.addFeature(DefaultSaveOrUpdateOperator.of(table));
        return table;
    }

    static RDBColumnMetadata column(String name, JDBCType type, Class<?> javaType) {
        var column = new RDBColumnMetadata(); column.setName(name); column.setType(JdbcDataType.of(type, javaType));
        return column;
    }

    static class Capture implements SyncSqlExecutor {
        final List<SqlRequest> requests = new ArrayList<>();
        public int update(SqlRequest request) { requests.add(request); return 0; }
        public void execute(SqlRequest request) { requests.add(request); }
        @SuppressWarnings("unchecked")
        public <T, R> R select(SqlRequest request, ResultWrapper<T, R> wrapper) {
            requests.add(request); return (R) List.of(Map.of("id", "a"));
        }
    }
}
