package org.hswebframework.ezorm.rdb.supports.json;

import lombok.AllArgsConstructor;
import org.hswebframework.ezorm.rdb.metadata.RDBColumnMetadata;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.SqlFragments;
import org.hswebframework.ezorm.rdb.operator.builder.fragments.function.FunctionFragmentBuilder;

import java.util.Map;

/** JSON 文本标量函数与条件算子共用提取器、路径校验和参数绑定。 */
@AllArgsConstructor
public class JsonValueFunctionFragmentBuilder implements FunctionFragmentBuilder {
    private final AbstractJsonTermFragmentBuilder delegate;

    @Override
    public String getFunction() { return JsonTermType.value; }

    @Override
    public String getName() { return "JSON文本标量"; }

    @Override
    public SqlFragments create(String fullName, RDBColumnMetadata column, Map<String, Object> opts) {
        Object path = opts == null ? null : opts.get("path");
        return delegate.createScalarFragments(fullName, column, path == null ? null : String.valueOf(path));
    }
}
