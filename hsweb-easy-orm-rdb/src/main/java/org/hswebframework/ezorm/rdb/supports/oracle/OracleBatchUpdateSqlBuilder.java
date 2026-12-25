package org.hswebframework.ezorm.rdb.supports.oracle;

import org.hswebframework.ezorm.rdb.codec.ClobValueCodec;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.JoinedBatchUpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.update.BatchUpdateOperator;

import java.sql.JDBCType;
import java.util.Set;

/** 只更新匹配的主键，不能把已删除的行重新插入。 */
public class OracleBatchUpdateSqlBuilder extends JoinedBatchUpdateSqlBuilder {

    private static final SqlFragments FROM_DUAL = SqlFragments.of("FROM DUAL");

    @Override
    protected boolean canJoin(BatchUpdateOperator batch, Set<Object> ids) {
        // Oracle 的集合运算不支持 LOB 列。
        return super.canJoin(batch, ids) && batch.getColumns().keySet().stream().noneMatch(column -> {
            var type = column.getType();
            return type != null && (ClobValueCodec.isClobType(type)
                || type.getSqlType() == JDBCType.NCLOB || type.getSqlType() == JDBCType.BLOB);
        });
    }

    @Override
    protected SqlRequest buildJoined(BatchUpdateOperator batch, Set<Object> ids) {
        return new BatchSqlFragments()
            .addSql("MERGE INTO", batch.getTable().getFullName(), "t USING (")
            .add(unionAll(batch, ids, FROM_DUAL))
            .addSql(") v ON (t." + batch.getKey().getQuoteName(), "= v.k) WHEN MATCHED THEN UPDATE SET")
            .add(assignments(batch, "t."))
            .toRequest();
    }
}
