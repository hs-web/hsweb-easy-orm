package org.hswebframework.ezorm.rdb.supports.kingbaseES.oracle;

import org.hswebframework.ezorm.rdb.supports.kingbaseES.KingbaseTestCategory;
import org.junit.experimental.categories.Category;

import org.hswebframework.ezorm.rdb.TestSyncSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.SyncSqlExecutor;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.supports.AbstractBatchUpsertIntegrationTest;

@Category(KingbaseTestCategory.class)
public class KingbaseOracleBatchUpsertIntegrationTest extends AbstractBatchUpsertIntegrationTest {

    @Override
    protected RDBSchemaMetadata getSchema() {
        return new KingbaseOracleSchemaMetadata("public");
    }

    @Override
    protected Dialect getDialect() {
        return new KingbaseOracleDialect();
    }

    @Override
    protected SyncSqlExecutor getSqlExecutor() {
        return new TestSyncSqlExecutor(new KingbaseOracleConnectionProvider());
    }
}
