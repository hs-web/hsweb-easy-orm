package org.hswebframework.ezorm.rdb.operator.dml.query;

import org.hswebframework.ezorm.rdb.TestReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrapper;
import org.hswebframework.ezorm.rdb.mapping.defaults.record.RecordReactiveRepository;
import org.hswebframework.ezorm.rdb.metadata.JdbcDataType;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBDatabaseMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.DefaultDatabaseOperator;
import org.hswebframework.ezorm.rdb.supports.h2.H2SchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.kingbase.mysql.KingbaseMysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlSchemaMetadata;
import org.hswebframework.ezorm.rdb.supports.oracle.OracleSchemaMetadata;
import org.junit.Test;
import org.reactivestreams.Publisher;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.sql.JDBCType;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.stream.IntStream;
import java.util.stream.LongStream;

import static org.junit.Assert.*;

public class ReactiveKeyLockTest {

    @Test
    public void nativeKeysDoNotRequireAnExistingTable() {
        var metadata = new RDBSchemaMetadata("test").newTable("pending");
        var requests = new ArrayList<List<Long>>();
        ReactiveKeyLock lock = (table, ids) -> {
            assertSame(metadata, table);
            requests.add(ids);
            return Mono.just(ids.size());
        };
        var acquired = lock.acquireNative(metadata, 65536, 0, -1, 65536);
        assertTrue(requests.isEmpty());
        acquired.block();
        assertEquals(List.of(List.of(-1L, 0L, 65536L)), requests);
        assertThrows(IllegalArgumentException.class, () -> lock.acquireNative(metadata).block());
        ReactiveKeyLock partial = (table, ids) -> Mono.just(1);
        assertThrows(IllegalStateException.class, () -> partial.acquireNative(metadata, 1, 2).block());
        ReactiveKeyLock missing = (table, ids) -> Mono.empty();
        assertThrows(IllegalStateException.class, () -> missing.acquireNative(metadata, 1).block());
    }

    @Test
    public void lockSortedDistinctSlotsWithDialectSyntaxAndRejectMissingRows() {
        check(new MysqlSchemaMetadata("test"), Dialect.MYSQL);
        check(new H2SchemaMetadata("PUBLIC"), Dialect.H2);
        check(new KingbaseMysqlSchemaMetadata("test"), Dialect.KINGBASE_MYSQL);
        check(new OracleSchemaMetadata("test"), Dialect.ORACLE);
    }

    private void check(RDBSchemaMetadata schema, Dialect dialect) {
        var statements = new ArrayList<SqlRequest>();
        var db = new RDBDatabaseMetadata(dialect);
        db.addSchema(schema);
        db.setCurrentSchema(schema);
        db.addFeature(new TestReactiveSqlExecutor(null) {
            @Override
            public <T> Flux<T> select(Publisher<SqlRequest> requests, ResultWrapper<T, ?> wrapper) {
                return Flux.from(requests).doOnNext(statements::add).thenMany(Flux.empty());
            }
        });
        var table = schema.newTable("key_slot");
        var id = new RDBColumnMetadata();
        id.setName("id");
        id.setPrimaryKey(true);
        id.setType(JdbcDataType.of(JDBCType.INTEGER, Integer.class));
        table.addColumn(id);
        schema.addTable(table);
        var slots = new RecordReactiveRepository<Integer>(DefaultDatabaseOperator.of(db), () -> table);

        // -1 映射到最后一槽。65536 与 0 合并后，第一批正好 500 行。
        long[] keys = LongStream.concat(LongStream.of(-1, 65536), LongStream.range(0, 500)).toArray();
        assertThrows(IllegalStateException.class, () -> ReactiveKeyLock.acquire(slots, keys).block());
        assertEquals(2, statements.size());
        assertArrayEquals(IntStream.range(0, 500).boxed().toArray(), statements.get(0).getParameters());
        assertArrayEquals(new Object[]{65535}, statements.get(1).getParameters());
        for (var statement : statements) {
            String sql = statement.getSql().toLowerCase(Locale.ROOT);
            assertTrue(sql, sql.contains("order by"));
            assertTrue(sql, sql.contains("for update"));
        }
    }
}
