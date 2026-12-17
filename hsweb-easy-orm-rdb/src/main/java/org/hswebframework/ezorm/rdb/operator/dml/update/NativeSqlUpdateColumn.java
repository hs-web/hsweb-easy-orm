package org.hswebframework.ezorm.rdb.operator.dml.update;

import lombok.EqualsAndHashCode;
import lombok.Getter;
import lombok.Setter;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.NativeSql;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;

@Getter
@Setter
@EqualsAndHashCode(callSuper = true, exclude = {"sql", "parameters"})
public class NativeSqlUpdateColumn extends UpdateColumn implements NativeSql {

    private String sql;

    private Object[] parameters;

    /** 自增表达式只使用元数据中的列名，增量由预编译参数绑定。 */
    public static NativeSqlUpdateColumn increment(RDBColumnMetadata column, Number delta) {
        String name = column.getQuoteName();
        var update = of(column.getName(), name + " = " + name + " + ?", delta);
        update.setValue(delta);
        return update;
    }

    /** 仅在列值为空时赋值，使用列元数据和绑定参数。 */
    public static NativeSqlUpdateColumn setIfNull(RDBColumnMetadata column, Object value) {
        String name = column.getQuoteName();
        var update = of(column.getName(), name + " = COALESCE(" + name + ", ?)", value);
        update.setValue(value);
        return update;
    }

    public static NativeSqlUpdateColumn of(String column, String sql, Object... parameters) {
        NativeSqlUpdateColumn updateColumn = new NativeSqlUpdateColumn();
        updateColumn.setSql(sql);
        updateColumn.setColumn(column);
        updateColumn.setParameters(parameters);
        return updateColumn;
    }
}
