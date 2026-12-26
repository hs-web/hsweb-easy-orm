package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.hswebframework.ezorm.rdb.executor.NullValue;

import java.io.Serializable;
import java.math.BigDecimal;
import java.util.function.UnaryOperator;

/** 实体更新和底层更新共用的列赋值。表达式保留到 SQL 构造时再解析列和编码参数。 */
public interface UpdateAssignments<SELF> {

    SELF set(String column, Object value);

    /** 仅在数据库中当前列值为 NULL 时赋值。 */
    default SELF setIfNull(String column, Object value) {
        return set(column, value == null ? null : new IfNull(value));
    }

    /** 原子地将当前列增加指定值。 */
    default SELF increment(String column, Number delta) {
        return set(column, delta == null ? null : new Increment(delta));
    }

    /** 普通赋值、按主键连接和 CASE 共用同一操作数。 */
    static Object operand(Object value) {
        if (value instanceof IfNull init) return init.value();
        if (value instanceof Increment add) return add.delta();
        return value;
    }

    /** 内置运算只接受标量或原生 SQL 作为操作数，不能嵌套另一条赋值指令。 */
    static void checkBatchValue(Object value) {
        Object operand = operand(value);
        if (operand instanceof Expression || operand == null
            || value instanceof IfNull && operand instanceof NullValue) {
            throw new IllegalArgumentException("Batch expressions require a non-null scalar or SQL expression");
        }
    }

    /** 按读取的旧值计算事件中的预期值。实际更新仍须将表达式交给数据库执行。 */
    sealed interface Expression extends UnaryOperator<Object>, Serializable {}

    record IfNull(Object value) implements Expression {
        @Override
        public Object apply(Object current) {
            return current == null ? value : current;
        }
    }

    record Increment(Number delta) implements Expression {
        @Override
        public Object apply(Object current) {
            // NULL + delta 仍为 NULL。非数值映射无法在实体侧推算，保留原值。
            return current instanceof Number number
                ? new BigDecimal(number.toString()).add(new BigDecimal(delta.toString()))
                : current;
        }
    }
}
