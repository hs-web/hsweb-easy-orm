package org.hswebframework.ezorm.rdb.operator.dml.upsert;

import org.hswebframework.ezorm.rdb.mapping.defaults.SaveResult;
import org.hswebframework.ezorm.rdb.operator.ResultOperator;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Flux;

import java.util.List;

public interface SaveResultOperator extends ResultOperator<SaveResult, SaveResult> {
    static SaveResultOperator combine(List<SaveResultOperator> operations) {
        if (operations.size() == 1) return operations.get(0);
        return new SaveResultOperator() {
            @Override
            public SaveResult sync() {
                SaveResult result = SaveResult.of(0, 0);
                for (var operation : operations) result = result.merge(operation.sync());
                return result;
            }

            @Override
            public Mono<SaveResult> reactive() {
                return Flux.fromIterable(operations)
                    .concatMap(SaveResultOperator::reactive, 1)
                    .reduce(SaveResult.of(0, 0), SaveResult::merge);
            }
        };
    }

    @Override
    SaveResult sync();

    @Override
    Mono<SaveResult> reactive();
}
