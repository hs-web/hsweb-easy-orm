package org.hswebframework.ezorm.rdb;

import io.r2dbc.spi.Connection;
import io.r2dbc.spi.ValidationDepth;
import org.hswebframework.ezorm.rdb.supports.h2.H2R2dbcConnectionProvider;
import org.junit.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

public class TestReactiveSqlExecutorTest {

    @Test
    public void closesOwnedConnectionOnCompletionErrorAndCancellation() {
        Connection completed = connection();
        executor(completed).doInConnection(c -> Mono.just(1))
                           .as(StepVerifier::create).expectNext(1).verifyComplete();
        assertClosed(completed);

        Connection failed = connection();
        executor(failed).doInConnection(c -> Mono.error(new IllegalStateException("failure")))
                        .as(StepVerifier::create).expectErrorMessage("failure").verify();
        assertClosed(failed);

        Connection cancelled = connection();
        executor(cancelled).doInConnection(c -> Flux.just(1).concatWith(Mono.never()))
                           .as(StepVerifier::create).expectNext(1).thenCancel().verify();
        assertClosed(cancelled);
    }

    private static Connection connection() {
        return new H2R2dbcConnectionProvider().getConnection().block();
    }

    private static TestReactiveSqlExecutor executor(Connection connection) {
        return new TestReactiveSqlExecutor(() -> Mono.just(connection));
    }

    private static void assertClosed(Connection connection) {
        StepVerifier.create(connection.validate(ValidationDepth.LOCAL)).expectNext(false).verifyComplete();
    }
}
