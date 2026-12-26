package org.hswebframework.ezorm.rdb.operator.builder.fragments.update;

import org.hswebframework.ezorm.core.param.TermType;
import org.hswebframework.ezorm.rdb.executor.NullValue;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.BatchSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.NativeSql;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.dml.update.BatchUpdateOperator;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateAssignments;
import org.hswebframework.ezorm.rdb.utils.SqlUtils;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;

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

    // JOIN 将目标表改名为 t，并引入 v(k,c0,...)。保留依赖原表名、子查询作用域或可能歧义的片段。
    private static final Pattern UNSAFE_JOIN_SCOPE = Pattern.compile(
        "(?iu)\\b(?:select|k|c[0-9]+)\\b|[\\p{L}\\p{N}_$\"`\\]]\\s*\\.\\s*[\\p{L}_$\"`\\[]|\\$\\w*\\$");

    private static boolean canJoinColumn(Map<Object, Object> values) {
        Object first = values.values().iterator().next();
        Class<?> kind = operation(first);
        if (!(UpdateAssignments.operand(first) instanceof NativeSql template)) {
            return values.values().stream().allMatch(value ->
                operation(value) == kind && !(UpdateAssignments.operand(value) instanceof NativeSql));
        }
        String text = template.getSql();
        Object[] parameters = template.getParameters();
        if (text == null || parameters == null || UNSAFE_JOIN_SCOPE.matcher(text).find()) return false;
        int[] count = {0};
        SqlUtils.replaceSqlParameterIndexed(text, new StringBuilder(), (sql, i) -> count[0]++);
        if (parameters.length != count[0]) return false;
        for (Object value : values.values()) {
            if (operation(value) != kind || !(UpdateAssignments.operand(value) instanceof NativeSql fragment)
                || !text.equals(fragment.getSql()) || !compatible(parameters, fragment.getParameters())) return false;
        }
        return true;
    }

    // 派生表同一列共用一个类型。无法确定类型或可能发生跨行隐式转换时保留原来的逐行绑定。
    private static boolean compatible(Object[] first, Object[] row) {
        if (row == null || first.length != row.length) return false;
        for (int i = 0; i < first.length; i++) {
            if (first[i] == null || row[i] == null || parameterType(first[i]) != parameterType(row[i])) return false;
        }
        return true;
    }

    private static Class<?> parameterType(Object value) {
        return value instanceof NullValue empty ? empty.getType() : value.getClass();
    }

    private static Class<?> operation(Object value) {
        return value instanceof UpdateAssignments.Expression ? value.getClass() : null;
    }

    protected SqlFragments assignments(BatchUpdateOperator batch, String prefix) {
        var sql = new BatchSqlFragments();
        int index = 0;
        for (var entry : batch.getColumns().entrySet()) {
            if (!sql.isEmpty()) sql.add(SqlFragments.COMMA);
            var column = entry.getKey();
            Object value = entry.getValue().values().iterator().next();
            String source;
            if (UpdateAssignments.operand(value) instanceof NativeSql template) {
                int offset = index;
                source = SqlUtils.replaceSqlParameter(template.getSql(), 0, i -> "v.c" + (offset + i));
                index += template.getParameters().length;
            } else {
                source = "v.c" + index++;
            }
            sql.addSql(prefix + column.getQuoteName(), "=");
            DefaultUpdateSqlBuilder.appendValue(sql, column, value, "t." + column.getQuoteName(), source);
        }
        return sql;
    }

    // VALUES 和 UNION ALL 共用参数布局。原生 SQL 的参数与普通更新一样直接绑定，不经过目标列编码。
    private static int appendRow(BatchSqlFragments sql, BatchUpdateOperator batch, Object id, boolean aliases) {
        sql.addValue(SqlFragments.encodeValue(batch.getKey(), id));
        if (aliases) sql.addSql("AS k");
        int index = 0;
        for (var entry : batch.getColumns().entrySet()) {
            Object operand = UpdateAssignments.operand(entry.getValue().get(id));
            if (operand instanceof NativeSql fragment) {
                for (Object parameter : fragment.getParameters()) {
                    sql.add(SqlFragments.COMMA).add(SqlFragments.QUESTION_MARK).addParameter(parameter);
                    if (aliases) sql.addSql("AS c" + index);
                    index++;
                }
            } else {
                sql.add(SqlFragments.COMMA).addValue(SqlFragments.encodeValue(entry.getKey(), operand));
                if (aliases) sql.addSql("AS c" + index);
                index++;
            }
        }
        return index;
    }

    /** 用 SELECT 生成派生表，只有首行需要列别名。Oracle 每行需要 FROM DUAL。 */
    protected SqlFragments unionAll(BatchUpdateOperator batch, Set<Object> ids, SqlFragments from) {
        var sql = new BatchSqlFragments();
        for (var id : ids) {
            boolean first = sql.isEmpty();
            if (!first) sql.addSql("UNION ALL");
            sql.addSql("SELECT");
            appendRow(sql, batch, id, first);
            sql.add(from);
        }
        return sql;
    }

    /** 与连接更新使用相同的 VALUES 数据源，避免每个主键一个查询分支。 */
    protected SqlRequest selectKeysFromValues(RDBTableMetadata table, RDBColumnMetadata key, List<?> ids, int offset) {
        var sql = new BatchSqlFragments();
        String name = "t." + key.getQuoteName();
        sql.addSql("SELECT", name, "AS db_key, v.input_pos FROM", table.getFullName(), "AS t JOIN (VALUES");
        for (int i = 0; i < ids.size(); i++) {
            if (i != 0) sql.add(SqlFragments.COMMA);
            sql.addSql("(").addValue(SqlFragments.encodeValue(key, ids.get(i)))
                .addSql(",", String.valueOf(offset + i), ")");
        }
        return sql.addSql(") AS v(k, input_pos) ON", name, "= v.k").toRequest();
    }

    protected SqlFragments values(BatchUpdateOperator batch, Set<Object> ids) {
        var sql = new BatchSqlFragments();
        sql.addSql("(VALUES");
        int width = -1;
        for (var id : ids) {
            if (width >= 0) sql.add(SqlFragments.COMMA);
            sql.addSql("(");
            width = appendRow(sql, batch, id, false);
            sql.addSql(")");
        }
        sql.addSql(") AS v(k");
        for (int i = 0; i < width; i++) sql.addSql(", c" + i);
        sql.addSql(")");
        return sql;
    }
}
