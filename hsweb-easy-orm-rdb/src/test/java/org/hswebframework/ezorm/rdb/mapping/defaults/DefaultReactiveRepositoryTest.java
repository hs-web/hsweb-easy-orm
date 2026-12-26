package org.hswebframework.ezorm.rdb.mapping.defaults;

import org.hswebframework.ezorm.rdb.executor.TransactionIsolation;
import org.hswebframework.ezorm.rdb.TestSyncSqlExecutor;
import org.hswebframework.ezorm.rdb.TestJdbcReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.TestReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.mapping.*;
import org.hswebframework.ezorm.rdb.mapping.jpa.JpaEntityTableMetadataParser;
import org.hswebframework.ezorm.rdb.mapping.wrapper.EntityResultWrapper;
import org.hswebframework.ezorm.rdb.metadata.key.ForeignKeyBuilder;
import org.hswebframework.ezorm.rdb.metadata.RDBDatabaseMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.DefaultDatabaseOperator;
import org.hswebframework.ezorm.rdb.operator.ddl.TableDDLResultOperator;
import org.hswebframework.ezorm.rdb.operator.dml.JoinType;
import org.hswebframework.ezorm.rdb.operator.dml.query.LockingRead;
import org.hswebframework.ezorm.rdb.operator.dml.query.ReactiveDatabaseTime;
import org.hswebframework.ezorm.rdb.supports.h2.H2ConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.h2.H2R2dbcConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.h2.H2SchemaMetadata;
import org.junit.Assert;
import org.junit.Before;
import org.junit.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.sql.Connection;
import java.util.Date;
import java.util.List;

public class DefaultReactiveRepositoryTest {

    private ReactiveRepository<TestEntity, String> reactiveRepository;

    @Test
    public void isolationIsReadFromTheBoundConnectionOnEverySubscription() throws Exception {
        var provider = new H2ConnectionProvider();
        try (var connection = provider.getConnection()) {
            var isolation = new TestJdbcReactiveSqlExecutor(provider).transactionIsolation();
            connection.setTransactionIsolation(Connection.TRANSACTION_READ_COMMITTED);
            StepVerifier.create(isolation).expectNext(TransactionIsolation.READ_COMMITTED).verifyComplete();
            connection.setTransactionIsolation(Connection.TRANSACTION_REPEATABLE_READ);
            StepVerifier.create(isolation).expectNext(TransactionIsolation.REPEATABLE_READ).verifyComplete();
        }
    }

    @Test
    public void currentReadDoesNotImplyLockingAggregate() {
        reactiveRepository.getTableMetadata().addFeature(new LockingRead() {
            @Override
            public boolean requiresLockingRead(TransactionIsolation isolation) {
                Assert.assertEquals(TransactionIsolation.READ_COMMITTED, isolation);
                return true;
            }
        });

        StepVerifier.create(reactiveRepository.requiresLockingRead())
                    .expectNext(true)
                    .verifyComplete();
        StepVerifier.create(reactiveRepository.createQuery().countForUpdate())
                    .expectError(UnsupportedOperationException.class)
                    .verify();
        StepVerifier.create(reactiveRepository.createQuery().forUpdate().aggregate(query -> Mono.just(1)))
                    .expectError(UnsupportedOperationException.class)
                    .verify();
        StepVerifier.create(reactiveRepository.createQuery().countLong())
                    .expectNextCount(1)
                    .verifyComplete();
    }

    @Test
    public void databaseClockReadsEpochMillisOnEachSubscription() throws Exception {
        Mono<Long> clock = ReactiveDatabaseTime.currentTimeMillis(reactiveRepository);
        long before = System.currentTimeMillis();
        long first = clock.block();
        Thread.sleep(30);
        long second = clock.block();
        Assert.assertTrue(before <= first && first < second && second <= System.currentTimeMillis());
    }

    @Test
    public void resolvesDatabaseClockOnSubscriptionAndRejectsInvalidTime() {
        Mono<Long> clock = ReactiveDatabaseTime.currentTimeMillis(reactiveRepository);
        var table = reactiveRepository.getTableMetadata();
        table.addFeature((ReactiveDatabaseTime) executor -> Mono.just(42L));
        StepVerifier.create(clock).expectNext(42L).verifyComplete();
        table.addFeature(ReactiveDatabaseTime.sql("select current_timestamp as db_now"));
        StepVerifier.create(clock).expectError(IllegalStateException.class).verify();
        table.addFeature(ReactiveDatabaseTime.sql("select 1.5 as db_now"));
        StepVerifier.create(clock).expectError(ArithmeticException.class).verify();
        table.addFeature((ReactiveDatabaseTime) executor -> Mono.empty());
        StepVerifier.create(clock).expectError(java.util.NoSuchElementException.class).verify();
    }

    @Test
    public void transactionReadVisibility() {
        Assert.assertEquals("entity_test", reactiveRepository.getTableMetadata().getName());
        StepVerifier.create(reactiveRepository.requiresLockingRead())
                    .expectNext(false)
                    .verifyComplete();
        StepVerifier.create(reactiveRepository.createQuery().countForUpdate())
                    .expectError(UnsupportedOperationException.class)
                    .verify();
    }

    @Before
    public void init() {
        RDBDatabaseMetadata databaseMetadata = new RDBDatabaseMetadata(Dialect.H2);

        H2SchemaMetadata h2 = new H2SchemaMetadata("PUBLIC");
        databaseMetadata.setCurrentSchema(h2);
        databaseMetadata.addSchema(h2);
        databaseMetadata.addFeature(new TestSyncSqlExecutor(new H2ConnectionProvider()));
        databaseMetadata.addFeature(new TestReactiveSqlExecutor(new H2R2dbcConnectionProvider()));

        DefaultDatabaseOperator operator = DefaultDatabaseOperator.of(databaseMetadata);

        TableDDLResultOperator resultOperator = operator.ddl()
                .createOrAlter("entity_test")
                .addColumn("id").primaryKey().varchar(32).commit()
                .addColumn("name").varchar(32).commit()
                .addColumn("state").number(4).commit()
                .addColumn("create_time").alias("createTime").datetime().commit()
                .commit();

        operator.ddl()
                .createOrAlter("entity_detail")
                .addColumn("id").primaryKey().varchar(32).commit()
                .addColumn("name").varchar(32).commit()
                .commit()
                .reactive()
                .block();

        resultOperator.reactive().block();

        JpaEntityTableMetadataParser parser = new JpaEntityTableMetadataParser();
        parser.setDatabaseMetadata(databaseMetadata);
        RDBTableMetadata table = parser
                .parseTableMetadata(TestEntity.class)
                .orElseThrow(NullPointerException::new);

        h2.addTable(table);

        table.addForeignKey(ForeignKeyBuilder.builder()
                .autoJoin(true)
                .toMany(false)
                .joinType(JoinType.left)
                .target("entity_detail")
                .build().addColumn("id","id"));

        EntityResultWrapper<TestEntity> wrapper = new EntityResultWrapper<>(TestEntity::new);


        wrapper.setMapping(table.<EntityColumnMapping>getFeature(MappingFeatureType.columnPropertyMapping.createFeatureId(TestEntity.class))
                .orElseThrow(NullPointerException::new));

        reactiveRepository = new DefaultReactiveRepository<>(
                DefaultDatabaseOperator.of(databaseMetadata), table, TestEntity.class, wrapper
        );

    }

    @Test
    public void testInsertBatchReactive() {
        List<TestEntity> list = Flux.range(0, 100)
                .map(i -> {
                    TestEntity entity = new TestEntity();
                    entity.setId("test_" + i);
                    entity.setName("test_" + i);
                    if (i < 10) {
                        entity.setState((byte) 1);
                    }
                    entity.setCreateTime(new Date());
                    return entity;
                })
                .collectList()
                .block();

        Assert.assertEquals(Integer.valueOf(100), reactiveRepository.insertBatch(Mono.just(list)).block());
    }


    @Test
    public void conditionalAssignmentSurvivesReactiveExecutionAndExclusions() {
        var entity = new TestEntity();
        entity.setId("reactive-assignments");
        entity.setState((byte) 1);
        var update = reactiveRepository.createUpdate()
                                       .setIfNull(TestEntity::getName, "first")
                                       .increment(TestEntity::getState, 1)
                                       .where(entity::getId);
        StepVerifier.create(reactiveRepository.insert(Mono.just(entity))
                          .then(update.execute())
                          .then(reactiveRepository.createUpdate()
                                .setIfNull("name", "later")
                                .increment("state", 10)
                                .excludes(TestEntity::getState)
                                .where(entity::getId)
                                .execute())
                          .then(reactiveRepository.findById(Mono.just(entity.getId()))))
                    .assertNext(row -> {
                        Assert.assertEquals("first", row.getName());
                        Assert.assertEquals(Byte.valueOf((byte) 2), row.getState());
                    })
                    .verifyComplete();
    }

    @Test
    public void testCrudReactive() {
        TestEntity entity = new TestEntity();
        entity.setId("test");
        entity.setName("test");
        entity.setState((byte) 1);
        entity.setCreateTime(new Date());

        StepVerifier.create(reactiveRepository.insert(Mono.just(entity)))
                .expectNext(1)
                .verifyComplete();

        StepVerifier.create(reactiveRepository.findById(Mono.just(entity.getId())))
                .expectNext(entity)
                .verifyComplete();

        entity.setName("test2");

        StepVerifier.create(reactiveRepository.createUpdate()
                .set(entity::getName)
                .set(entity::getCreateTime)
                .where(entity::getId)
                .execute())
                .expectNext(1)
                .verifyComplete();

        entity.setName("test3");
        StepVerifier.create(reactiveRepository.save(Mono.just(entity))
                .map(SaveResult::getTotal))
                .expectNext(1)
                .verifyComplete();


        StepVerifier.create(reactiveRepository.deleteById(Mono.just(entity.getId())))
                .expectNext(1)
                .verifyComplete();


    }
    @Test
    public void batchUpdatesOnlyMatchedRowsAndSubmittedColumns() {
        for (String id : java.util.List.of("batch-a", "batch-b", "batch-c")) {
            TestEntity row = new TestEntity();
            row.setId(id);
            row.setName("initial");
            row.setState((byte) 1);
            reactiveRepository.insert(row).block();
        }
        TestEntity first = new TestEntity();
        first.setName("one's");
        TestEntity second = new TestEntity();
        second.setName("two");
        TestEntity third = new TestEntity();
        third.setState((byte) 2);
        first.setId("batch-a");
        second.setId("batch-b");
        third.setId("batch-c");
        TestEntity absent = new TestEntity();
        absent.setId("absent");
        absent.setName("missing");
        var changes = java.util.List.of(first, second, third, absent);
        var writes = reactiveRepository.updateById(reactor.core.publisher.Flux.deferContextual(ctx -> {
            Assert.assertEquals("caller", ctx.get("origin"));
            return reactor.core.publisher.Flux.fromIterable(changes);
        }));
        Assert.assertEquals("initial", reactiveRepository.findById("batch-a").block().getName());
        for (int i = 0; i < 2; i++) {
            Assert.assertEquals(3, (int) writes.contextWrite(ctx -> ctx.put("origin", "caller")).block());
        }
        Assert.assertEquals("one's", reactiveRepository.findById("batch-a").block().getName());
        Assert.assertEquals("two", reactiveRepository.findById("batch-b").block().getName());
        Assert.assertEquals(Byte.valueOf((byte) 1), reactiveRepository.findById("batch-b").block().getState());
        Assert.assertEquals("initial", reactiveRepository.findById("batch-c").block().getName());
        Assert.assertEquals(Byte.valueOf((byte) 2), reactiveRepository.findById("batch-c").block().getState());
        Assert.assertNull(reactiveRepository.findById("absent").block());
        Assert.assertEquals(0, (int) reactiveRepository.updateById(java.util.List.of()).block());
        Assert.assertThrows(IllegalArgumentException.class,
            () -> reactiveRepository.updateById(java.util.List.of(new TestEntity())).block());
        var increments = reactiveRepository.updateById(reactor.core.publisher.Flux.just(first, second),
            (row, set) -> set.increment(TestEntity::getState, 2).setNull(TestEntity::getName));
        for (int i = 1; i <= 2; i++) {
            Assert.assertEquals(2, (int) increments.block());
            var result = reactiveRepository.findById(first.getId()).block();
            Assert.assertNull(result.getName());
            Assert.assertEquals(Byte.valueOf((byte) (1 + 2 * i)), result.getState());
        }
        Assert.assertEquals(2, (int) reactiveRepository.updateById(java.util.List.of(first, second),
            (row, set) -> set.setIfNull(TestEntity::getName, row.getId())).block());
        Assert.assertEquals(first.getId(), reactiveRepository.findById(first.getId()).block().getName());
        second.setId(first.getId());
        Assert.assertEquals(2, (int) reactiveRepository.updateById(java.util.List.of(first, second)).block());
        Assert.assertEquals("two", reactiveRepository.findById(first.getId()).block().getName());
    }
}
