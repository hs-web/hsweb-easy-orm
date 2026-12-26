package org.hswebframework.ezorm.rdb.operator.builder.fragments.update;

import org.hswebframework.ezorm.core.param.TermType;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.NativeSql;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.dml.update.BatchUpdateOperator;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateAssignments;

import java.util.ArrayList;
import java.util.Map;
import java.util.Set;

/** 主键连接更新。派生表统一使用 v(k, c0, c1, ...)，目标表使用 t。 */
public abstract class JoinedBatchUpdateSqlBuilder extends DefaultBatchUpdateSqlBuilder {

    @Override
    public final SqlRequest build(BatchUpdateOperator batch) {
        var ids = batch.getColumns().values().iterator().next().keySet();
        return canJoin(batch, ids) ? buildJoined(batch, ids) : super.build(batch);
    }

    protected abstract SqlRequest buildJoined(BatchUpdateOperator batch, Set<Object> ids);

    /** 只有完整的主键等值连接能替代 IN。事件新增的条件、赋值或局部列必须保留。 */
    protected boolean canJoin(BatchUpdateOperator batch, Set<Object> ids) {
        var parameter = batch.getParameter();
        if (!parameter.getColumns().isEmpty() || parameter.getWhere().size() != 1) return false;
        var term = parameter.getWhere().get(0);
        return TermType.in.equals(term.getTermType())
            && batch.getKey().getName().equals(term.getColumn())
            && term.getTerms().isEmpty() && term.getOptions().isEmpty()
            && new ArrayList<>(ids).equals(term.getValue())
            && batch.getColumns().values().stream().allMatch(values ->
                values.keySet().equals(ids) && canJoinColumn(values));
    }

    // 同一列只有一条 SET 表达式。显式 SQL 可以引用目标行，必须在 SET 的 CASE 分支内求值。
    private static boolean canJoinColumn(Map<Object, Object> values) {
        var first = operation(values.values().iterator().next());
        return values.values().stream().allMatch(value ->
            operation(value) == first && !(UpdateAssignments.operand(value) instanceof NativeSql));
    }

    private static Class<?> operation(Object value) {
        return value instanceof UpdateAssignments.Expression ? value.getClass() : null;
    }

    protected SqlFragments assignments(BatchUpdateOperator batch, String prefix) {
        var sql = new BatchSqlFragments();
        int index = 0;
        for (var entry : batch.getColumns().entrySet()) {
            if (index > 0) sql.add(SqlFragments.COMMA);
            var column = entry.getKey();
            sql.addSql(prefix + column.getQuoteName(), "=");
            DefaultUpdateSqlBuilder.appendValue(sql, column, entry.getValue().values().iterator().next(),
                                                "t." + column.getQuoteName(), "v.c" + index++);
        }
        return sql;
    }

    /** 用 SELECT 生成派生表，只有首行需要列别名。Oracle 每行需要 FROM DUAL。 */
    protected SqlFragments unionAll(BatchUpdateOperator batch, Set<Object> ids, SqlFragments from) {
        var sql = new BatchSqlFragments();
        boolean first = true;
        for (var id : ids) {
            if (!first) sql.addSql("UNION ALL");
            sql.addSql("SELECT").addValue(SqlFragments.encodeValue(batch.getKey(), id));
            if (first) sql.addSql("AS k");
            int index = 0;
            for (var entry : batch.getColumns().entrySet()) {
                sql.add(SqlFragments.COMMA)
                   .addValue(SqlFragments.encodeValue(entry.getKey(), UpdateAssignments.operand(entry.getValue().get(id))));
                if (first) sql.addSql("AS c" + index++);
            }
            sql.add(from);
            first = false;
        }
        return sql;
    }

    protected SqlFragments values(BatchUpdateOperator batch, Set<Object> ids) {
        var sql = new BatchSqlFragments().addSql("(VALUES");
        boolean first = true;
        for (var id : ids) {
            if (!first) sql.add(SqlFragments.COMMA);
            first = false;
            sql.addSql("(").addValue(SqlFragments.encodeValue(batch.getKey(), id));
            batch.getColumns().forEach((column, values) -> sql.add(SqlFragments.COMMA)
                .addValue(SqlFragments.encodeValue(column, UpdateAssignments.operand(values.get(id)))));
            sql.addSql(")");
        }
        sql.addSql(") AS v(k");
        for (int i = 0; i < batch.getColumns().size(); i++) sql.addSql(", c" + i);
        return sql.addSql(")");
    }
}
