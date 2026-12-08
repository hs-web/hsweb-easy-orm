package org.hswebframework.ezorm.rdb.operator.dml.query;

import lombok.Getter;
import lombok.Setter;
import lombok.SneakyThrows;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.core.param.QueryParam;
import org.hswebframework.ezorm.rdb.operator.dml.*;
import org.hswebframework.ezorm.rdb.metadata.TableOrViewMetadata;

import java.util.*;

@Getter
@Setter
public class QueryOperatorParameter {

    public static final String STRICT_TERM_KEY = QueryParam.STRICT_TERM_KEY;

    private List<SelectColumn> select = new ArrayList<>();

    /**
     * 别名,用于标识可使用的条件别名对应的列信息.
     *
     * @since 4.1.4
     */
    private List<SelectColumn> alias = new ArrayList<>();

    private Set<String> selectExcludes = new HashSet<>();

    private String from;

    private String fromAlias;

    private List<Term> where = new ArrayList<>(5);

    private List<Join> joins = new ArrayList<>();

    private List<SortOrder> orderBy = new ArrayList<>(2);

    private List<SelectColumn> groupBy = new ArrayList<>(2);

    private List<Term> having = new ArrayList<>();

    private Integer pageIndex;

    private Integer pageSize;

    private Boolean forUpdate;

    private Map<String, Object> context;

    /** 服务端显式绑定的本次查询映射，不从 QueryParam/context 解析。 */
    private QueryTableBindings tableBindings;

    public QueryOperatorParameter() {
    }

    /** 优先使用本次查询的映射；未绑定的表仍由原 schema 解析。 */
    public Optional<TableOrViewMetadata> findTable(TableOrViewMetadata owner, String name) {
        if (tableBindings != null) {
            Optional<TableOrViewMetadata> selected = tableBindings.find(name);
            if (selected.isPresent()) {
                return selected;
            }
        }
        return owner.getSchema().findTableOrView(name);
    }

    public Optional<Join> findJoin(String targetName) {
        return Optional
            .ofNullable(joins)
            .flatMap(_joins -> _joins
                .stream()
                .filter(join -> join.equalsTargetOrAlias(targetName))
                .findFirst());
    }

    public String getFromAlias() {
        if (fromAlias == null) {
            return from;
        }

        return fromAlias;
    }

    public boolean isStrictTerm() {
        if (context != null && context.containsKey(STRICT_TERM_KEY)) {
            Object value = context.get(STRICT_TERM_KEY);
            if (value instanceof Boolean) {
                return (Boolean) value;
            }
        }
        return false;
    }

    @Override
    @SuppressWarnings("all")
    @SneakyThrows
    public QueryOperatorParameter clone() {
        QueryOperatorParameter parameter = new QueryOperatorParameter();
        parameter.select.addAll(this.select);
        parameter.selectExcludes.addAll(this.selectExcludes);
        parameter.from = this.from;
        parameter.fromAlias = this.fromAlias;
        parameter.alias.addAll(this.alias);
        parameter.where.addAll(this.where);
        parameter.joins.addAll(this.joins);
        parameter.tableBindings = tableBindings;
        parameter.orderBy.addAll(this.orderBy);
        parameter.groupBy.addAll(this.groupBy);
        parameter.having.addAll(this.having);
        parameter.pageIndex = pageIndex;
        parameter.pageSize = pageSize;
        parameter.forUpdate = forUpdate;
        if (context != null) {
            parameter.context = new HashMap<>(context);
        }

        return parameter;
    }
}
