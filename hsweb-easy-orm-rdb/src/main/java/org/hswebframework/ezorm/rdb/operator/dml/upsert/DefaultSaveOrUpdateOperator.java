package org.hswebframework.ezorm.rdb.operator.dml.upsert;

import lombok.AllArgsConstructor;
import lombok.Getter;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.executor.NullValue;
import org.hswebframework.ezorm.rdb.executor.SqlRequest;
import org.hswebframework.ezorm.rdb.executor.SyncSqlExecutor;
import org.hswebframework.ezorm.rdb.executor.wrapper.ResultWrappers;
import org.hswebframework.ezorm.rdb.executor.reactive.ReactiveSqlExecutor;
import org.hswebframework.ezorm.rdb.mapping.defaults.SaveResult;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.insert.InsertSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.query.QuerySqlBuilder;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.update.UpdateSqlBuilder;
import org.hswebframework.ezorm.rdb.operator.dml.insert.InsertColumn;
import org.hswebframework.ezorm.rdb.operator.dml.insert.InsertOperatorParameter;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;
import org.hswebframework.ezorm.rdb.operator.dml.query.SelectColumn;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateColumn;
import org.hswebframework.ezorm.rdb.operator.dml.update.UpdateOperatorParameter;
import org.hswebframework.ezorm.rdb.utils.ExceptionUtils;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.util.ArrayList;
import java.util.List;
import java.util.HashMap;
import java.util.Map;
import java.util.Set;
import java.util.function.Function;
import java.util.function.Supplier;
import java.util.stream.Collectors;

public class DefaultSaveOrUpdateOperator implements SaveOrUpdateOperator {
    @Override public boolean supportsUpdateNulls() { return true; }
    @Override public boolean supportsOrderedUpdate() { return true; }

    private final RDBTableMetadata table;

    private RDBColumnMetadata idColumn;

    private volatile boolean idColumnParsed;

    public static DefaultSaveOrUpdateOperator of(RDBTableMetadata table) {
        return new DefaultSaveOrUpdateOperator(table);
    }

    public DefaultSaveOrUpdateOperator(RDBTableMetadata table) {
        this.table = table;
    }

    protected RDBColumnMetadata getIdColumn() {
        if (idColumnParsed) {
            return idColumn;
        }
        if (idColumn == null) {
            this.idColumn = table.getColumns()
                                 .stream()
                                 .filter(RDBColumnMetadata::isPrimaryKey)
                                 .findFirst()
                                 .orElse(null);
            idColumnParsed = true;
        }

        return idColumn;
    }

    @Getter
    @AllArgsConstructor
    protected static class UpdateOrInsert {
        SqlRequest updateSql;
        Supplier<SqlRequest> insertSql;
        boolean queryOnly;
        SqlRequest existsSql;

        public UpdateOrInsert(SqlRequest updateSql, Supplier<SqlRequest> insertSql) {
            this(updateSql, insertSql, false, null);
        }
    }

    @Override
    public SaveResultOperator execute(UpsertOperatorParameter parameter) {
        return new DefaultSaveResultOperator(() -> createUpsert(parameter));
    }

    protected Upsert createUpsert(UpsertOperatorParameter parameter) {
        parameter = UpsertOperatorParameters.ensureRuntimeDefaultPrimaryKey(parameter, table);
        UpsertOrder.validate(parameter, table);
        if (!parameter.getUpdateOrder().isEmpty() && getIdColumn() == null) {
            throw new UnsupportedOperationException("ordered update fallback requires a primary key");
        }
        boolean conditional = !parameter.getWhere().isEmpty() || !parameter.getUpdateOrder().isEmpty()
            || table.getColumns().stream().filter(RDBColumnMetadata::isPrimaryKey).count() > 1;
        boolean updateNulls = parameter.isUpdateNulls();
        boolean doNothing = parameter.isDoNothingOnConflict();
        Map<String, InsertColumn> mapping = parameter.getColumns().stream()
                                                     .collect(Collectors.toMap(InsertColumn::getColumn, Function.identity()));
        InsertSqlBuilder insertSqlBuilder = table.findFeatureNow(InsertSqlBuilder.ID);
        List<SqlRequest> insert = new ArrayList<>();
        List<UpdateOrInsert> uoi = new ArrayList<>();

        if (getIdColumn() != null) {
            InsertOperatorParameter insertParameter = new InsertOperatorParameter();
            insertParameter.getColumns().addAll(parameter.getColumns());

            InsertColumn id = mapping.getOrDefault(idColumn.getName(), mapping.get(idColumn.getAlias()));
            if (id != null) {
                //update
                UpdateSqlBuilder updateSqlBuilder = table.findFeatureNow(UpdateSqlBuilder.ID);
                Set<UpsertColumn> columns = parameter.getColumns();


                V:
                for (List<Object> value : parameter.getValues()) {
                    List<Term> where = new ArrayList<>();
                    if (conditional) {
                        Term scope = new Term();
                        scope.setTerms(parameter.getWhere().stream().map(Term::clone).collect(Collectors.toList()));
                        where.add(scope);
                    }
                    Map<String, Object> incoming = new HashMap<>();
                    UpdateOperatorParameter updateParameter = new UpdateOperatorParameter();
                    updateParameter.setWhere(where);
                    int index = 0;
                    for (UpsertColumn column : columns) {
                        Object supplied = value.size() > index ? value.get(index) : null;
                        table.getColumn(column.getColumn()).ifPresent(metadata -> incoming.put(metadata.getName(), supplied));
                        if (column.getColumn().equals(id.getColumn())
                            || (conditional || doNothing) && table.getColumn(column.getColumn()).map(RDBColumnMetadata::isPrimaryKey).orElse(false)) {
                            Object idValue = value.size() > index ? value.get(index) : null;
                            if (idValue == null || idValue instanceof NullValue) {//ID未指定则新增
                                insertParameter.getValues().add(value);
                                continue V;
                            }
                            Term whereIdIs = new Term();
                            whereIdIs.setColumn(table.getColumnNow(column.getColumn()).getName());
                            whereIdIs.setValue(idValue);
                            updateParameter.getWhere().add(whereIdIs);
                        } else {
                            RDBColumnMetadata columnMetadata = table.getColumn(column.getColumn()).orElse(null);

                            if (column.isUpdateIgnore()
                                    || columnMetadata == null
                                    || !columnMetadata.isUpdatable()
                                    || !columnMetadata.isSaveable()) {
                                index++;
                                continue;
                            }
                            // Null means an omitted assignment; explicit SQL NULL uses NullValue.
                            if (supplied == null && !updateNulls) {
                                index++;
                                continue;
                            }
                            UpdateColumn updateColumn = new UpdateColumn();
                            updateColumn.setValue(supplied == null ? NullValue.of(columnMetadata.getType()) : supplied);
                            updateColumn.setColumn(column.getColumn());
                            updateColumn.setFunction(column.getFunction());
                            updateParameter.getColumns().add(updateColumn);
                        }
                        index++;
                    }
                    if ((conditional || doNothing) && table.getColumns().stream()
                        .filter(RDBColumnMetadata::isPrimaryKey).anyMatch(key -> !incoming.containsKey(key.getName()))) {
                        insertParameter.getValues().add(value);
                        continue;
                    }
                    if (!doNothing && !parameter.getUpdateOrder().isEmpty()) {
                        where.add(UpsertOrder.condition(parameter, table, incoming));
                    }
                    boolean queryOnly = doNothing || updateParameter.getColumns().isEmpty();
                    SqlRequest updateSql;
                    SqlRequest existsSql = null;
                    if (queryOnly) {
                        // Saving an identity-only patch is a no-op for an existing row. Probe the
                        // original predicates instead of inventing an UPDATE that fires DB triggers.
                        QueryOperatorParameter query = new QueryOperatorParameter();
                        query.setFrom(table.getName());
                        query.setWhere(where);
                        query.getSelect().add(SelectColumn.of(idColumn.getName()));
                        updateSql = table.findFeatureNow(QuerySqlBuilder.ID).build(query);
                    } else {
                        updateSql = updateSqlBuilder.build(updateParameter);
                        if (conditional) {
                            var identity = new QueryOperatorParameter();
                            identity.setFrom(table.getName());
                            identity.getSelect().add(SelectColumn.of(idColumn.getName()));
                            table.getColumns().stream().filter(RDBColumnMetadata::isPrimaryKey)
                                .forEach(key -> identity.getWhere().add(Term.of(key.getName(), "eq", incoming.get(key.getName()))));
                            existsSql = table.findFeatureNow(QuerySqlBuilder.ID).build(identity);
                        }
                    }
                    uoi.add(new UpdateOrInsert(updateSql,
                                               () -> {
                                                   InsertOperatorParameter insertOperatorParameter = new InsertOperatorParameter();
                                                   insertOperatorParameter.getColumns().addAll(columns);
                                                   insertOperatorParameter.getValues().add(value);
                                                   return insertSqlBuilder.build(insertOperatorParameter);
                                               }, queryOnly, existsSql));
                }
            } else {
                insertParameter.getColumns().add(InsertColumn.of(idColumn.getName()));
                insertParameter.getValues().addAll(parameter.getValues());
            }
            if (!insertParameter.getValues().isEmpty()) {
                insert.add(insertSqlBuilder.build(insertParameter));
            }
        } else {
            InsertOperatorParameter insertParameter = new InsertOperatorParameter();
            insertParameter.setColumns(parameter.toInsertColumns());
            insertParameter.setValues(parameter.getValues());
            insert.add(insertSqlBuilder.build(insertParameter));
        }
        return new Upsert(insert, uoi);
    }

    @AllArgsConstructor
   protected static class Upsert {
        protected List<SqlRequest> insert;
        protected List<UpdateOrInsert> upserts;
    }


    @AllArgsConstructor
    protected class DefaultSaveResultOperator implements SaveResultOperator {

        Supplier<Upsert> supplier;

        @Override
        public SaveResult sync() {
            SyncSqlExecutor sqlExecutor = table.findFeatureNow(SyncSqlExecutor.ID);
            return ExceptionUtils.translation(() -> {
                Upsert upsert = supplier.get();
                int inserted = 0;
                int updated = 0;

                for (SqlRequest sqlRequest : upsert.insert) {
                    inserted += sqlExecutor.update(sqlRequest);
                }
                for (UpdateOrInsert updateOrInsert : upsert.upserts) {
                    int tmp = updateOrInsert.queryOnly
                        ? sqlExecutor.select(updateOrInsert.updateSql, ResultWrappers.mapList()).size()
                        : sqlExecutor.update(updateOrInsert.updateSql);
                    updated += tmp;
                    if (tmp == 0 && (updateOrInsert.existsSql == null
                        || sqlExecutor.select(updateOrInsert.existsSql, ResultWrappers.mapList()).isEmpty())) {
                        inserted += sqlExecutor.update(updateOrInsert.insertSql.get());
                    }
                }
                return SaveResult.of(inserted, updated);
            }, table);
        }

        @Override
        public Mono<SaveResult> reactive() {

            return Mono.defer(() -> {
                ReactiveSqlExecutor sqlExecutor = table.findFeatureNow(ReactiveSqlExecutor.ID);
                Upsert upsert = supplier.get();
                return sqlExecutor
                        .update(Flux.fromIterable(upsert.insert))
                        .flatMap(inserted -> Flux
                                .fromIterable(upsert.upserts)
                                .concatMap(updateOrInsert -> (updateOrInsert.queryOnly
                                        ? sqlExecutor.select(updateOrInsert.updateSql, ResultWrappers.map()).count().map(Math::toIntExact)
                                        : sqlExecutor.update(Mono.just(updateOrInsert.updateSql)))
                                        .flatMap(updated -> {
                                            if (updated == 0) {
                                                return (updateOrInsert.existsSql == null ? Mono.just(false)
                                                    : sqlExecutor.select(updateOrInsert.existsSql, ResultWrappers.map()).hasElements())
                                                    .flatMap(exists -> exists ? Mono.just(SaveResult.of(0, 0))
                                                        : sqlExecutor.update(Mono.fromSupplier(updateOrInsert.insertSql)).map(r -> SaveResult.of(r, 0)));
                                            }
                                            return Mono.just(SaveResult.of(0, updated));
                                        })).reduce(SaveResult.of(inserted, 0), SaveResult::merge)
                        )
                        .as(ExceptionUtils.translation(table));

            });
        }
    }
}
