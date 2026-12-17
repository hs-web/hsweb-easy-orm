package org.hswebframework.ezorm.rdb.executor;

/** 连接报告的事务隔离级别。NONE 和 UNKNOWN 是驱动状态，不是 SQL 隔离级别。 */
public enum TransactionIsolation {
    READ_UNCOMMITTED,
    READ_COMMITTED,
    REPEATABLE_READ,
    SERIALIZABLE,
    /** 驱动明确报告不支持事务。 */
    NONE,
    /** 执行器未提供隔离级别，或驱动返回了未识别的扩展级别。 */
    UNKNOWN
}
