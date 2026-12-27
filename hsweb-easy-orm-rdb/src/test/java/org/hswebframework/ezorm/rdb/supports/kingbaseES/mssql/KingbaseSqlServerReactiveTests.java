package org.hswebframework.ezorm.rdb.supports.kingbaseES.mssql;

import org.hswebframework.ezorm.rdb.supports.kingbaseES.KingbaseTestCategory;
import org.junit.experimental.categories.Category;

import org.hswebframework.ezorm.rdb.TestReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.supports.BasicReactiveTests;

@Category(KingbaseTestCategory.class)
public class KingbaseSqlServerReactiveTests extends BasicReactiveTests {

    @Override
    protected RDBSchemaMetadata getSchema() {
        return new KingbaseSqlServerSchemaMetadata("public");
    }

    @Override
    protected Dialect getDialect() {
        return new KingbaseSqlServerDialect();
    }

    @Override
    protected ReactiveSqlExecutor getSqlExecutor() {
        return new TestReactiveSqlExecutor(new KingbaseSqlServerR2dbcConnectionProvider());
    }
}
