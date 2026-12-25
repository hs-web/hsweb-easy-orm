package org.hswebframework.ezorm.rdb.operator.builder.fragments.update;

import com.google.common.collect.Sets;
import lombok.Getter;
import org.apache.commons.collections.CollectionUtils;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.executor.EmptySqlRequest;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.*;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateAssignments;
import org.hswebframework.ezorm.rdb.operator.dml.update.ValuesById;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateColumn;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateOperatorParameter;

import java.util.*;

import static org.hswebframework.ezorm.rdb.operator.builder.fragments.function.FunctionFragmentBuilder.createFeatureId;

@SuppressWarnings("all")
public class DefaultUpdateSqlBuilder extends AbstractTermsFragmentBuilder<UpdateOperatorParameter> implements UpdateSqlBuilder {

    @Getter
    private RDBTableMetadata table;

    private SqlFragments PREFIX = null;

    private DefaultUpdateSqlBuilder(RDBTableMetadata table) {
        this.table = table;
    }

    public static DefaultUpdateSqlBuilder of(RDBTableMetadata table) {
        return new DefaultUpdateSqlBuilder(table);
    }


    @Override
    public SqlRequest build(UpdateOperatorParameter parameter) {
        if (PREFIX == null) {
            PREFIX = SqlFragments.of("update", table.getFullName(), "set");
        }
        if (CollectionUtils.isEmpty(parameter.getColumns())) {
            return EmptySqlRequest.INSTANCE;
        }
        if (CollectionUtils.isEmpty(parameter.getWhere())) {
            throw new UnsupportedOperationException("unsupported no conditions update");
        }
        BatchSqlFragments fragments = new BatchSqlFragments();
        fragments.add(PREFIX).add(assignments(parameter)).add(SqlFragments.WHERE);
        SqlFragments where = createTermFragments(parameter, parameter.getWhere());
        if (where.isEmpty()) {
            throw new UnsupportedOperationException("Unsupported No Conditions update");
        }
        return fragments.add(where).toRequest();
    }

    /** 复用更新列的编码、表达式和权限检查，方言可组合不同的返回行语法。 */
    public SqlFragments assignments(UpdateOperatorParameter parameter) {
        int columnSize = parameter.getColumns().size();

        Set<RDBColumnMetadata> distinctColumns = Sets.newHashSetWithExpectedSize(columnSize);

        BatchSqlFragments fragments = new BatchSqlFragments(3 + columnSize, columnSize);

        int index = 0;

        for (UpdateColumn column : parameter.getColumns()) {
            RDBColumnMetadata metadata = table.getColumn(column.getColumn()).orElse(null);
            Object value = column.getValue();
            if (metadata == null || !metadata.isUpdatable() || value == null || !distinctColumns.add(metadata)) {
                continue;
            }
            if (index++ != 0) {
                fragments.add(SqlFragments.COMMA);
            }
            if (column instanceof NativeSql sql) {
                fragments.addSql(sql.getSql()).addParameter(sql.getParameters());
                continue;
            }
            String name = metadata.getQuoteName();
            fragments.addSql(name, "=");
            if (column.getFunction() != null) {
                fragments.add(metadata.findFeatureNow(createFeatureId(column.getFunction()))
                    .create(metadata.getName(), metadata, column));
            } else if (value instanceof ValuesById batch) {
                fragments.addSql("CASE", batch.key().getQuoteName());
                batch.values().forEach((id, item) -> fragments
                    .addSql("WHEN").addValue(SqlFragments.encodeValue(batch.key(), id))
                    .addSql("THEN").addValue(SqlFragments.encodeValue(metadata, item)));
                fragments.addSql("ELSE", name, "END");
            } else if (value instanceof UpdateAssignments.IfNull init) {
                fragments.addSql("COALESCE(", name, ",")
                         .addValue(SqlFragments.encodeValue(metadata, init.value()))
                         .addSql(")");
            } else if (value instanceof UpdateAssignments.Increment add) {
                fragments.addSql(name, "+").addValue(SqlFragments.encodeValue(metadata, add.delta()));
            } else {
                fragments.addValue(SqlFragments.encodeValue(metadata, value));
            }
        }
        if (index == 0) {
            throw new UnsupportedOperationException("No columns are updated");
        }
        return fragments;
    }

    @Override
    protected SqlFragments createTermFragments(UpdateOperatorParameter parameter, Term term) {
        return SimpleTermsFragmentBuilder.createByTable(table, term);
    }

}
