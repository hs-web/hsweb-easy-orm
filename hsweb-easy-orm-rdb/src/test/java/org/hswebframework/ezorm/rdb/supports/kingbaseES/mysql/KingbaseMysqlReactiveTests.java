package org.hswebframework.ezorm.rdb.supports.kingbaseES.mysql;

import org.hswebframework.ezorm.rdb.supports.kingbaseES.KingbaseTestCategory;
import org.junit.experimental.categories.Category;

import org.hswebframework.ezorm.rdb.TestReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.supports.BasicReactiveTests;

@Category(KingbaseTestCategory.class)
public class KingbaseMysqlReactiveTests extends BasicReactiveTests {

    @Override
    protected RDBSchemaMetadata getSchema() {
        return new KingbaseMysqlSchemaMetadata("public");
    }

    @Override
    protected Dialect getDialect() {
        return new KingbaseMysqlDialect();
    }

    @Override
    protected ReactiveSqlExecutor getSqlExecutor() {
        return new TestReactiveSqlExecutor(new KingbaseMysqlR2dbcConnectionProvider());
    }
}
