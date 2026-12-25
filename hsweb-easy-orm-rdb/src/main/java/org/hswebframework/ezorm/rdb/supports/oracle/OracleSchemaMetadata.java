package org.hswebframework.ezorm.rdb.supports.oracle;

import org.hswebframework.ezorm.rdb.codec.EnumValueCodec;
import org.hswebframework.ezorm.rdb.metadata.RDBSchemaMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.metadata.dialect.Dialect;
import org.hswebframework.ezorm.rdb.operator.dml.query.ReactiveDatabaseTime;
import org.hswebframework.ezorm.rdb.supports.json.JsonValueFunctionFragmentBuilder;

public class OracleSchemaMetadata extends RDBSchemaMetadata {

    public OracleSchemaMetadata(String name) {
        super(name);
        addFeature(ReactiveDatabaseTime.sql(
            "select (trunc(ts, 'MI') - date '1970-01-01') * 86400000 + floor(extract(second from ts) * 1000) as db_now"
                + " from (select sys_extract_utc(systimestamp) ts from dual)"));
        addFeature(new OraclePaginator());
        addFeature(new OracleConditionalUpdateReturning());
        addFeature(new OracleBatchUpdateSqlBuilder());

        addFeature(new OracleTableMetadataParser(this));
        addFeature(new OracleAlterTableSqlBuilder());

        addFeature(Dialect.ORACLE);
        addFeature(new JsonValueFunctionFragmentBuilder(OracleJsonTermFragmentBuilder.value));
        addFeature(OracleJsonTermFragmentBuilder.contains);
        addFeature(OracleJsonTermFragmentBuilder.notContains);
    }

    @Override
    public void addTable(RDBTableMetadata metadata) {
        metadata.addFeature(OracleInsertSqlBuilder.of(metadata));
        super.addTable(metadata);
    }

    @Override
    public RDBTableMetadata newTable(String name) {
        RDBTableMetadata metadata = super.newTable(name);
        metadata.addFeature(OracleInsertSqlBuilder.of(metadata));
        metadata.addFeature(new OracleBatchUpsertOperator(metadata));
        metadata.setOnColumnAdded(column->{
            if(column.getValueCodec() instanceof EnumValueCodec &&((EnumValueCodec) column.getValueCodec()).isToMask()){
                column.addFeature(OracleEnumInFragmentBuilder.in);
                column.addFeature(OracleEnumInFragmentBuilder.notIn);
            }
            OracleJsonTermFragmentBuilder.addJsonFeatures(column);
        });
        return metadata;
    }
}
