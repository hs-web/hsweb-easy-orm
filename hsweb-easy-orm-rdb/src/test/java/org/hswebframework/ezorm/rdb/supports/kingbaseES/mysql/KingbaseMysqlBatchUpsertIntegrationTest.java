package org.hswebframework.ezorm.rdb.supports.kingbaseES.mysql;

import org.hswebframework.ezorm.rdb.supports.kingbaseES.KingbaseTestCategory;
import org.junit.experimental.categories.Category;

import org.hswebframework.ezorm.rdb.TestSyncSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.SyncSqlExecutor;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.supports.AbstractBatchUpsertIntegrationTest;

@Category(KingbaseTestCategory.class)
public class KingbaseMysqlBatchUpsertIntegrationTest extends AbstractBatchUpsertIntegrationTest {

    @Override
    protected RDBSchemaMetadata getSchema() {
        return new KingbaseMysqlSchemaMetadata("public");
    }

    @Override
    protected Dialect getDialect() {
        return new KingbaseMysqlDialect();
    }

    @Override
    protected SyncSqlExecutor getSqlExecutor() {
        return new TestSyncSqlExecutor(new KingbaseMysqlConnectionProvider());
    }
}
