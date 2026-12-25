package org.hswebframework.ezorm.rdb.supports.h2;

import org.hswebframework.ezorm.rdb.codec.EnumValueCodec;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.dml.query.ReactiveDatabaseTime;
import org.hswebframework.ezorm.rdb.operator.CompositeExceptionTranslation;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.insert.BatchInsertSqlBuilder;
import org.hswebframework.ezorm.rdb.supports.mysql.MysqlR2DBCExceptionTranslation;
import org.hswebframework.ezorm.rdb.supports.json.UnsupportedJsonTermFragmentBuilder;
import org.hswebframework.ezorm.rdb.utils.FeatureUtils;

public class H2SchemaMetadata extends RDBSchemaMetadata {

    public H2SchemaMetadata(String name) {
        super(name);
        // H2 默认模式的 CURRENT_TIMESTAMP 固定在事务内，取当前会话的语句开始时间。
        addFeature(ReactiveDatabaseTime.sql(
            "select floor(extract(epoch from executing_statement_start) * 1000) as db_now"
                + " from information_schema.sessions where session_id = session_id()"));
        addFeature(new H2CreateTableSqlBuilder());
        addFeature(new H2AlterTableSqlBuilder());
        addFeature(new H2Paginator());
        addFeature(new H2IndexMetadataParser(this));
        addFeature(new H2TableMetadataParser(this));
        addFeature(Dialect.H2);
        addFeature(new CompositeExceptionTranslation()
                           .add(FeatureUtils.r2dbcIsAlive(), () -> H2R2DBCExceptionTranslation.of(this))
                           .add(H2JDBCExceptionTranslation.of(this))
        );
    }

    @Override
    public RDBTableMetadata newTable(String name) {
        RDBTableMetadata metadata = super.newTable(name);
        metadata.addFeature(BatchInsertSqlBuilder.of(metadata));
        metadata.setOnColumnAdded(column -> {
            if (column.getValueCodec() instanceof EnumValueCodec && ((EnumValueCodec) column.getValueCodec()).isToMask()) {
                column.addFeature(H2EnumInFragmentBuilder.in);
                column.addFeature(H2EnumInFragmentBuilder.notIn);
            }
            UnsupportedJsonTermFragmentBuilder.addJsonFeatures(column);
        });
        return metadata;
    }

    @Override
    public void addTable(RDBTableMetadata metadata) {
        metadata.addFeature(BatchInsertSqlBuilder.of(metadata));
        super.addTable(metadata);
    }
}
