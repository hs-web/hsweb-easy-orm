package org.hswebframework.ezorm.rdb.supports.mysql;

import org.hswebframework.ezorm.rdb.codec.EnumValueCodec;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.dml.query.ReactiveDatabaseTime;
import org.hswebframework.ezorm.rdb.operator.dml.update.LockingConditionalUpdateReturning;
import org.hswebframework.ezorm.rdb.supports.json.JsonValueFunctionFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.CompositeExceptionTranslation;
import org.hswebframework.ezorm.rdb.utils.FeatureUtils;

public class MysqlSchemaMetadata extends RDBSchemaMetadata {

    public MysqlSchemaMetadata(String name) {
        super(name);
        addFeature(ReactiveDatabaseTime.sql(
            "select timestampdiff(microsecond, '1970-01-01 00:00:00', utc_timestamp(3)) div 1000 as db_now"));

        addFeature(new MysqlCreateTableSqlBuilder());
        addFeature(new MysqlAlterTableSqlBuilder());
        addFeature(new MysqlPaginator());
        addFeature(new MysqlLockingRead());
        addFeature(new LockingConditionalUpdateReturning());
        addFeature(new MysqlBatchUpdateSqlBuilder());

        addFeature(new MysqlIndexMetadataParser(this));
        addFeature(new MysqlTableMetadataParser(this));
        addFeature(Dialect.MYSQL);
        addFeature(new JsonValueFunctionFragmentBuilder(MysqlJsonTermFragmentBuilder.value));
        addFeature(MysqlJsonTermFragmentBuilder.contains);
        addFeature(MysqlJsonTermFragmentBuilder.notContains);
        addFeature(new CompositeExceptionTranslation()
                           .add(FeatureUtils.r2dbcIsAlive(), () -> MysqlR2DBCExceptionTranslation.of(this))
                           .add(MysqlJDBCExceptionTranslation.of(this))
        );
    }

    @Override
    public RDBTableMetadata newTable(String name) {
        RDBTableMetadata metadata = super.newTable(name);
        metadata.addFeature(new MysqlBatchUpsertOperator(metadata));
        metadata.setOnColumnAdded(column -> {
            if (column.getValueCodec() instanceof EnumValueCodec && ((EnumValueCodec) column.getValueCodec()).isToMask()) {
                column.addFeature(MysqlEnumInFragmentBuilder.in);
                column.addFeature(MysqlEnumInFragmentBuilder.notIn);
            }
            MysqlJsonTermFragmentBuilder.addJsonFeatures(column);
        });
        return metadata;
    }

    @Override
    public void addTable(RDBTableMetadata metadata) {
        metadata.addFeature(new MysqlBatchUpsertOperator(metadata));
        super.addTable(metadata);
    }
}
