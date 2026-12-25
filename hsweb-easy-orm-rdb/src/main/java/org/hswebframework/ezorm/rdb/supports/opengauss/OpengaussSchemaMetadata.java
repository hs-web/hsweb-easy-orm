package org.hswebframework.ezorm.rdb.supports.opengauss;

import org.hswebframework.ezorm.rdb.codec.EnumValueCodec;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.supports.json.JsonValueFunctionFragmentBuilder;
import org.hswebframework.ezorm.rdb.operator.CompositeExceptionTranslation;
import org.hswebframework.ezorm.rdb.supports.postgres.*;
import org.hswebframework.ezorm.rdb.utils.FeatureUtils;

public class OpengaussSchemaMetadata extends RDBSchemaMetadata {

    public OpengaussSchemaMetadata(String name) {
        super(name);
        addFeature(PostgresqlSchemaMetadata.DATABASE_TIME);
        addFeature(new PostgresqlPaginator());
        addFeature(new PostgresqlLockingRead());
        addFeature(new PostgresqlBatchUpdateSqlBuilder());
        addFeature(PostgresqlKeyLock.DATABASE_TIMEOUT);
        addFeature(new PostgresqlConditionalUpdateReturning());
        addFeature(PostgresqlDropIndexSqlBuilder.INSTANCE);
        addFeature(new PostgresqlAlterTableSqlBuilder());

        addFeature(new PostgresqlTableMetadataParser(this));
        addFeature(new PostgresqlIndexMetadataParser(this));
        addFeature(Dialect.POSTGRES);
        addFeature(new JsonValueFunctionFragmentBuilder(PostgresqlJsonTermFragmentBuilder.value));
        addFeature(org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlJsonTermFragmentBuilder.contains);
        addFeature(org.hswebframework.ezorm.rdb.supports.postgres.PostgresqlJsonTermFragmentBuilder.notContains);

        addFeature(new CompositeExceptionTranslation()
                .add(FeatureUtils.r2dbcIsAlive(), () -> PostgresqlR2DBCExceptionTranslation.of(this))
        );
    }

    @Override
    public void addTable(RDBTableMetadata metadata) {
        metadata.addFeature(new OpengaussBatchUpsertOperator(metadata));
        super.addTable(metadata);
    }

    @Override
    public RDBTableMetadata newTable(String name) {
        RDBTableMetadata metadata = super.newTable(name);
        metadata.addFeature(new OpengaussBatchUpsertOperator(metadata));
        metadata.setOnColumnAdded(column->{
            if(column.getValueCodec() instanceof EnumValueCodec &&((EnumValueCodec) column.getValueCodec()).isToMask()){
                column.addFeature(PostgresqlEnumInFragmentBuilder.in);
                column.addFeature(PostgresqlEnumInFragmentBuilder.notIn);
            }
            PostgresqlJsonTermFragmentBuilder.addJsonFeatures(column);
        });
        return metadata;
    }
}
