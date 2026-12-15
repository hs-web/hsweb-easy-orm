package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.hswebframework.ezorm.rdb.metadata.RDBTableMetadata;
import org.hswebframework.ezorm.rdb.operator.dml.query.QueryOperatorParameter;
import org.junit.Test;

import java.util.List;

import static org.junit.Assert.*;

public class ConditionalUpdateReturningRequestTest {
    @Test public void requestContainsOnlyDatabaseMutationShape() {
        var table = new RDBTableMetadata("task");
        var request = new ConditionalUpdateReturningRequest(table, new QueryOperatorParameter(),
            new UpdateOperatorParameter(), List.of("id"), List.of("id", "state"), 16);
        assertSame(table, request.table());
        assertEquals(List.of("id", "state"), request.returning());
        assertEquals(16, request.limit());
    }

    @Test public void limitMustBeBounded() {
        assertThrows(IllegalArgumentException.class, () -> new ConditionalUpdateReturningRequest(
            new RDBTableMetadata("task"), new QueryOperatorParameter(), new UpdateOperatorParameter(), List.of("id"), List.of("id"), 0));
    }
}
