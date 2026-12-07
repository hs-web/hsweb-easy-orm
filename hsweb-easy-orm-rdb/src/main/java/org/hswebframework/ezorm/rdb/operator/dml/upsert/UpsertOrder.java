package org.hswebframework.ezorm.rdb.operator.dml.upsert;

import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.executor.NullValue;
import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.PrepareSqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;

import java.util.*;

/** Ordering predicate shared by native conflict updates and the generic update/insert path. */
public final class UpsertOrder {
    private UpsertOrder() { }

    public static void validate(UpsertOperatorParameter parameter, RDBTableMetadata table) {
        if (parameter.getUpdateOrder().isEmpty()) return;
        List<String> supplied = parameter.getColumns().stream().map(column -> table.getColumn(column.getColumn())
            .map(metadata -> metadata.getName()).orElse(column.getColumn())).collect(java.util.stream.Collectors.toList());
        Set<String> seen = new HashSet<>();
        for (String name : parameter.getUpdateOrder()) {
            var column = table.getColumnNow(name);
            int index = supplied.indexOf(column.getName());
            if (column.isPrimaryKey() || !column.isUpdatable() || !column.isSaveable()
                || index < 0 || !seen.add(column.getName())
                || parameter.getColumns().stream().anyMatch(suppliedColumn -> column.equalsNameOrAlias(suppliedColumn.getColumn())
                    && (suppliedColumn.isUpdateIgnore() || suppliedColumn.getFunction() != null)))
                throw new IllegalArgumentException("Invalid upsert order column: " + name);
            for (List<Object> values : parameter.getValues()) {
                if (values.size() <= index || values.get(index) == null || values.get(index) instanceof NullValue)
                    throw new IllegalArgumentException("Upsert order requires a non-null value: " + name);
            }
        }
    }

    public static Term condition(UpsertOperatorParameter parameter, RDBTableMetadata table, Map<String,Object> incoming) {
        Term condition = new Term();
        List<Term> prefix = new ArrayList<>();
        for (int index = 0; index < parameter.getUpdateOrder().size(); index++) {
            String column = table.getColumnNow(parameter.getUpdateOrder().get(index)).getName();
            Object value = incoming.get(column);
            Term branch = new Term();
            branch.setType(Term.Type.or);
            branch.setTerms(new ArrayList<>(prefix));
            Term range = new Term();
            Term less = Term.of(column, index == parameter.getUpdateOrder().size() - 1 ? "lte" : "lt", value);
            less.setType(Term.Type.or);
            range.setTerms(Arrays.asList(Term.of(column, "isnull", true), less));
            branch.getTerms().add(range);
            condition.getTerms().add(branch);
            prefix.add(Term.of(column, "eq", value));
        }
        return condition;
    }

    public static SqlFragments nativeCondition(RDBTableMetadata table, List<String> columns, String incomingAlias) {
        return nativeCondition(table, columns, null, incomingAlias);
    }

    /** MERGE names its target and source independently; neither alias changes shared metadata. */
    public static SqlFragments nativeCondition(RDBTableMetadata table, List<String> columns,
                                              String targetAlias, String incomingAlias) {
        var sql = PrepareSqlFragments.of().addSql("(");
        for (int index = 0; index < columns.size(); index++) {
            if (index > 0) sql.addSql("or");
            sql.addSql("(");
            for (int prefix = 0; prefix < index; prefix++) {
                var column = table.getColumnNow(columns.get(prefix));
                sql.addSql(column.getFullName(targetAlias), "=", column.getFullName(incomingAlias), "and");
            }
            var column = table.getColumnNow(columns.get(index));
            sql.addSql("(", column.getFullName(targetAlias), "is null or", column.getFullName(targetAlias),
                index == columns.size() - 1 ? "<=" : "<", column.getFullName(incomingAlias), "))");
        }
        return sql.addSql(")");
    }
}
