package org.hswebframework.ezorm.rdb.mapping.defaults;

import org.hswebframework.ezorm.rdb.TestSyncSqlExecutor;
import org.hswebframework.ezorm.rdb.mapping.EntityColumnMapping;
import org.hswebframework.ezorm.rdb.mapping.MappingFeatureType;
import org.hswebframework.ezorm.rdb.mapping.SyncRepository;
import org.hswebframework.ezorm.rdb.mapping.TestEntity;
import org.hswebframework.ezorm.rdb.mapping.jpa.JpaEntityTableMetadataParser;
import org.hswebframework.ezorm.rdb.mapping.wrapper.EntityResultWrapper;
import org.hswebframework.ezorm.rdb.metadata.RDBDatabaseMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.DefaultDatabaseOperator;
import org.hswebframework.ezorm.rdb.operator.ddl.TableDDLResultOperator;
import org.hswebframework.ezorm.rdb.supports.h2.H2ConnectionProvider;
import org.hswebframework.ezorm.rdb.supports.h2.H2SchemaMetadata;
import org.junit.Assert;
import org.junit.Before;
import org.junit.Test;
import reactor.core.publisher.Flux;

import java.util.Date;
import java.util.List;

public class DefaultSyncRepositoryTest {

    private SyncRepository<TestEntity, String> repository;


    @Before
    public void init() {
        RDBDatabaseMetadata databaseMetadata = new RDBDatabaseMetadata(Dialect.H2);

        H2SchemaMetadata h2 = new H2SchemaMetadata("PUBLIC");
        databaseMetadata.setCurrentSchema(h2);
        databaseMetadata.addSchema(h2);
        databaseMetadata.addFeature(new TestSyncSqlExecutor(new H2ConnectionProvider()));

        DefaultDatabaseOperator operator = DefaultDatabaseOperator.of(databaseMetadata);

        TableDDLResultOperator resultOperator = operator.ddl()
                .createOrAlter("entity_test")
                .addColumn("id").primaryKey().varchar(32).commit()
                .addColumn("name").varchar(32).commit()
                .addColumn("state").number(4).commit()
                .addColumn("create_time").alias("createTime").datetime().commit()
                .commit();

        resultOperator.sync();

        JpaEntityTableMetadataParser parser = new JpaEntityTableMetadataParser();
        parser.setDatabaseMetadata(databaseMetadata);
        RDBTableMetadata table = parser.parseTableMetadata(TestEntity.class).orElseThrow(NullPointerException::new);

        h2.addTable(table);

        EntityResultWrapper<TestEntity> wrapper = new EntityResultWrapper<>(TestEntity::new);


        wrapper.setMapping(table.<EntityColumnMapping>getFeature(MappingFeatureType.columnPropertyMapping.createFeatureId(TestEntity.class)).orElseThrow(NullPointerException::new));

        repository = new DefaultSyncRepository<>(
                DefaultDatabaseOperator.of(databaseMetadata), table, TestEntity.class, wrapper);

    }

    @Test
    public void testInsertBatch() {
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

        Assert.assertEquals(100, repository.insertBatch(list));
    }

    @Test
    public void explicitColumnsAndEntityFollowAssignmentOrder() {
        var entity = new TestEntity();
        entity.setId("sync-order");
        entity.setName("initial");
        entity.setCreateTime(new Date(1000));
        repository.save(entity);

        repository.createUpdate().set(entity).set("name", "explicit")
                  .setNull(TestEntity::getCreateTime).where(entity::getId).execute();
        var updated = repository.findById(entity.getId()).orElseThrow();
        Assert.assertEquals("explicit", updated.getName());
        Assert.assertNull(updated.getCreateTime());

        repository.createUpdate().set("name", "first").set(entity).where(entity::getId).execute();
        Assert.assertEquals("initial", repository.findById(entity.getId()).orElseThrow().getName());
    }

    @Test
    public void conditionalAssignmentAndIncrementUseTheMappedColumn() {
        var entity = new TestEntity();
        entity.setId("sync-assignments");
        entity.setState((byte) 1);
        repository.save(entity);

        var first = new Date(1700000000000L);
        repository.createUpdate()
                  .setIfNull(TestEntity::getCreateTime, first)
                  .increment(TestEntity::getState, 2)
                  .where(entity::getId)
                  .execute();
        repository.createUpdate()
                  .setIfNull("create_time", new Date(1800000000000L))
                  .increment("state", -1)
                  .where(entity::getId)
                  .execute();

        var updated = repository.findById(entity.getId()).orElseThrow();
        Assert.assertEquals(first, updated.getCreateTime());
        Assert.assertEquals(Byte.valueOf((byte) 2), updated.getState());
    }

    @Test
    public void testCrud() {
        TestEntity entity = new TestEntity();
        entity.setId("test");
        entity.setName("test");
        entity.setState((byte) 1);
        entity.setCreateTime(new Date());

        Assert.assertEquals(1, repository.save(entity).getAdded());

        TestEntity inDB = repository.findById("test").orElseThrow(NullPointerException::new);

        Assert.assertEquals(entity, inDB);
        entity.setName("test2");
        Assert.assertEquals(1, repository.save(entity).getUpdated());

        Assert.assertEquals(1, repository.createDelete()
                .where(entity::getId)
                .execute());

    }


    @Test
    public void batchUpdatesOnlyMatchedRowsAndSubmittedColumns() {
        for (String id : java.util.List.of("batch-a", "batch-b", "batch-c")) {
            TestEntity row = new TestEntity();
            row.setId(id);
            row.setName("initial");
            row.setState((byte) 1);
            repository.insert(row);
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
        int count = repository.updateById(changes);
        Assert.assertEquals(3, count);
        Assert.assertEquals("one's", repository.findById("batch-a").orElseThrow().getName());
        Assert.assertEquals("two", repository.findById("batch-b").orElseThrow().getName());
        Assert.assertEquals(Byte.valueOf((byte) 1), repository.findById("batch-b").orElseThrow().getState());
        Assert.assertEquals("initial", repository.findById("batch-c").orElseThrow().getName());
        Assert.assertEquals(Byte.valueOf((byte) 2), repository.findById("batch-c").orElseThrow().getState());
        Assert.assertTrue(repository.findById("absent").isEmpty());
        Assert.assertEquals(0, (int) repository.updateById(java.util.List.of()));
        Assert.assertThrows(IllegalArgumentException.class,
            () -> repository.updateById(java.util.List.of(new TestEntity())));
        second.setId(first.getId());
        Assert.assertEquals(2, (int) repository.updateById(java.util.List.of(first, second)));
        Assert.assertEquals("two", repository.findById(first.getId()).orElseThrow().getName());
    }
}
