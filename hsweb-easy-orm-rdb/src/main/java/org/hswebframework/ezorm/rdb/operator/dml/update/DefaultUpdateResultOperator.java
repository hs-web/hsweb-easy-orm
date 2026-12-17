package org.hswebframework.ezorm.rdb.operator.dml.update;

import lombok.AllArgsConstructor;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.SqlRequests;
import org.hswebframework.ezorm.rdb.executor.SyncSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.DefaultUpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.UpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.utils.ExceptionUtils;
import reactor.core.publisher.Mono;

import java.util.function.Supplier;

@AllArgsConstructor(staticName = "of")
class DefaultUpdateResultOperator implements UpdateResultOperator {

    private final RDBTableMetadata table;

    private final Supplier<SqlRequest> sql;

    @Override
    public Integer sync() {
        return ExceptionUtils.translation(() -> table.findFeatureNow(SyncSqlExecutor.ID).update(sql.get()), table);
    }

    @Override
    public Mono<Integer> reactive() {
        return Mono.defer(() -> {
            ReactiveSqlExecutor executor = table.findFeatureNow(ReactiveSqlExecutor.ID);
            var schema = table.getSchema();
            if (!executor.supportsSingleUpdate()
                || schema == null || !schema.supportsImplicitUpdate()
                || !(table.findFeatureNow(UpdateSqlBuilder.ID) instanceof DefaultUpdateSqlBuilder)) {
                return executor.update(Mono.fromSupplier(sql));
            }
            SqlRequest request = sql.get();
            return SqlRequests.isSingleStatement(request)
                ? executor.updateSingle(request)
                : executor.update(Mono.just(request));
        }).onErrorMap(err -> ExceptionUtils.translation(table, err));
    }

}
