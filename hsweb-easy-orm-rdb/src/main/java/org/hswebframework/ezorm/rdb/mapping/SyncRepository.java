package org.hswebframework.ezorm.rdb.mapping;

import org.hswebframework.ezorm.rdb.mapping.defaults.SaveResult;
import org.hswebframework.ezorm.rdb.utils.PropertyUtils;
import org.hswebframework.ezorm.rdb.operator.dml.QueryOperator;
import reactor.core.publisher.Mono;

import java.util.*;
import java.util.function.BiConsumer;

@SuppressWarnings("all")
public interface SyncRepository<T, K> {

    T newInstance();

    Optional<T> findById(K primaryKey);

    List<T> findById(Collection<K> primaryKey);

    default int deleteById(K... idList) {
        return deleteById(Arrays.asList(idList));
    }

    int deleteById(Collection<K> idList);

    default SaveResult save(T... data) {
        return save(Arrays.asList(data));
    }

    SaveResult save(Collection<T> list);

    int updateById(K id, T data);

    /**
     * 按主键批量更新非空属性。不插入缺失行，返回实际更新数，由调用方管理事务。
     * 默认委托原单行入口，支持自定义仓储。
     */
    default int updateById(Collection<T> data) {
        int count = 0;
        for (T row : data) {
            count = Math.addExact(count, updateById(PropertyUtils.requireId(row), row));
        }
        return count;
    }

    /** 在各实体非空属性的基础上指定逐行赋值。 */
    default int updateById(Collection<T> data, BiConsumer<T, UpdateRow<T>> assignments) {
        throw new UnsupportedOperationException("Repository does not support row assignments");
    }

    void insert(T data);

    int insertBatch(Collection<T> batch);

    SyncQuery<T> createQuery();

    SyncUpdate<T> createUpdate();

    SyncDelete createDelete();

    /**
     * 获取原始查询操作
     *
     * @return 原始查询操作
     */
    QueryOperator nativeQuery();
}
