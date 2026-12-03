package org.hswebframework.ezorm.rdb.supports.kingbaseES.oracle;

import org.hswebframework.ezorm.rdb.TestReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.supports.BasicReactiveTests;

public class KingbaseOracleReactiveTests extends BasicReactiveTests {

    @Override
    protected RDBSchemaMetadata getSchema() {
        return new KingbaseOracleSchemaMetadata("public");
    }

    @Override
    protected Dialect getDialect() {
        return new KingbaseOracleDialect();
    }

    @Override
    protected ReactiveSqlExecutor getSqlExecutor() {
        return new TestReactiveSqlExecutor(new KingbaseOracleR2dbcConnectionProvider());
    }
}
