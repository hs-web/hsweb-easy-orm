package org.hswebframework.ezorm.rdb.supports.mssql;

import org.hswebframework.ezorm.rdb.codec.EnumValueCodec;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.dml.query.ReactiveDatabaseTime;
import org.hswebframework.ezorm.rdb.supports.json.JsonValueFunctionFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.function.SimpleFunctionFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.NotFillOrNullFragmentBuilder;

public class SqlServerSchemaMetadata extends RDBSchemaMetadata {

    public SqlServerSchemaMetadata(String name) {
        super(name);
        addFeature(ReactiveDatabaseTime.sql(
            "select datediff_big(millisecond, cast('1970-01-01' as datetime2), sysutcdatetime()) as db_now"));
        addFeature(new SqlServerCreateTableSqlBuilder());
        addFeature(new SqlServerAlterTableSqlBuilder());
        addFeature(new SqlServer2012Paginator());
        addFeature(new SqlServerLockingRead());
        addFeature(new SqlServerBatchUpdateSqlBuilder());
        addFeature(new SqlServerKeyLock());
        addFeature(new SqlServer2012TableMetadataParser(this));
        addFeature(new SqlServerIndexMetadataParser(this));
        addFeature(Dialect.MSSQL);
        addFeature(new JsonValueFunctionFragmentBuilder(SqlServerJsonTermFragmentBuilder.value));
        addFeature(SqlServerJsonTermFragmentBuilder.contains);
        addFeature(SqlServerJsonTermFragmentBuilder.notContains);
        addFeature(new SqlServerQuerySqlBuilder(this));
        addFeature(new SqlServerInTermFragmentBuilder());
        addFeature(new SqlServerLikeTermFragmentBuilder(false));
        addFeature(new NotFillOrNullFragmentBuilder(new SqlServerLikeTermFragmentBuilder(true)));
        addFeature(new SimpleFunctionFragmentBuilder("stddev_pop", "stdevp", "标准差(总体)"));
        addFeature(new SimpleFunctionFragmentBuilder("stddev_samp", "stdev", "标准差(样本)"));


    }

    @Override
    public RDBTableMetadata newTable(String name) {
        RDBTableMetadata metadata = super.newTable(name);
        metadata.addFeature(new SqlServerBatchUpsertOperator(metadata));
        metadata.setOnColumnAdded(column -> {
            if (column.getValueCodec() instanceof EnumValueCodec && ((EnumValueCodec) column.getValueCodec()).isToMask()) {
                column.addFeature(SqlServerEnumInFragmentBuilder.in);
                column.addFeature(SqlServerEnumInFragmentBuilder.notIn);
            }
            SqlServerJsonTermFragmentBuilder.addJsonFeatures(column);
        });
        return metadata;
    }
}
