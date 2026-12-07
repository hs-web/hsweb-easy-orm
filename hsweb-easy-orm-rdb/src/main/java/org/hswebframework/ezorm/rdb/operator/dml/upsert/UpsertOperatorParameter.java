package org.hswebframework.ezorm.rdb.operator.dml.upsert;

import lombok.Getter;
import lombok.Setter;
import org.hswebframework.ezorm.core.param.Param;
import org.hswebframework.ezorm.core.param.Term;
import org.hswebframework.ezorm.rdb.operator.dml.insert.InsertColumn;

import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;

@Getter
@Setter
public class UpsertOperatorParameter {

    private Set<UpsertColumn> columns = new LinkedHashSet<>();

    private List<List<Object>> values = new ArrayList<>();

    private List<Term> where = new ArrayList<>();

    private boolean doNothingOnConflict = false;

    private boolean nativeConflict = false;
    private boolean updateNulls;
    private List<String> updateOrder = new ArrayList<>();

    @SuppressWarnings("all")
    public Set<InsertColumn> toInsertColumns() {
        return (Set) columns;
    }
}
