package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.junit.Test;

import java.math.BigDecimal;

import static org.junit.Assert.*;

public class UpdateAssignmentsTest {
    @Test
    public void projectUsingEachRowsCurrentValue() {
        var init = new UpdateAssignments.IfNull("new");
        assertEquals("new", init.apply(null));
        assertEquals("", init.apply(""));
        assertEquals(0, init.apply(0));

        var add = new UpdateAssignments.Increment(2);
        assertNull(add.apply(null));
        assertEquals(new BigDecimal("9007199254740995"), add.apply(9007199254740993L));
        assertEquals(new BigDecimal("2.25"), add.apply(new BigDecimal("0.25")));
    }
}
