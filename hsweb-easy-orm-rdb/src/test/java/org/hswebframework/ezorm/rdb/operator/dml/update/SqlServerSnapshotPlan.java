package org.hswebframework.ezorm.rdb.operator.dml.update;

import org.xml.sax.InputSource;

import javax.xml.parsers.DocumentBuilderFactory;
import javax.xml.xpath.XPathFactory;
import java.io.StringReader;
import java.sql.Connection;
import java.util.List;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNotNull;

/** 仅在容器中对照实际执行计划。物理算子、读页和耗时由优化器和运行环境决定。 */
final class SqlServerSnapshotPlan {
    static void compare(Connection connection, List<String> ids, String ordinary, String snapshot) throws Exception {
        try (var control = connection.createStatement()) {
            control.execute("SET STATISTICS XML ON");
            try {
                measure(connection, ids, "in", ordinary);
                measure(connection, ids, "values", snapshot);
            } finally {
                control.execute("SET STATISTICS XML OFF");
            }
        }
    }

    private static void measure(Connection connection, List<String> ids, String path, String sql) throws Exception {
        String xml = null;
        int count = 0;
        try (var statement = connection.prepareStatement(sql)) {
            for (int i = 0; i < ids.size(); i++) statement.setObject(i + 1, ids.get(i));
            boolean result = statement.execute();
            while (result || statement.getUpdateCount() != -1) {
                if (result) {
                    try (var rows = statement.getResultSet()) {
                        if (rows.getMetaData().getColumnCount() == 1) {
                            if (rows.next()) xml = rows.getString(1);
                        } else {
                            while (rows.next()) count++;
                        }
                    }
                }
                result = statement.getMoreResults();
            }
        }
        assertEquals(ids.size(), count);
        assertNotNull(xml);
        var factory = DocumentBuilderFactory.newInstance();
        factory.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true);
        var doc = factory.newDocumentBuilder().parse(new InputSource(new StringReader(xml)));
        var xpath = XPathFactory.newInstance().newXPath();
        System.out.printf("MSSQL snapshot plan path=%s root=%s/%s access=%s index=%s rowsRead=%s logicalReads=%s cpuMs=%s conversion=%s%n",
            path, xpath.evaluate("//RelOp/@PhysicalOp", doc), xpath.evaluate("//RelOp/@LogicalOp", doc),
            xpath.evaluate("//RelOp[IndexScan]/@PhysicalOp", doc), xpath.evaluate("//IndexScan/Object/@IndexKind", doc),
            xpath.evaluate("sum(//RunTimeCountersPerThread/@ActualRowsRead)", doc),
            xpath.evaluate("sum(//RunTimeCountersPerThread/@ActualLogicalReads)", doc),
            xpath.evaluate("//QueryTimeStats/@CpuTime", doc), xpath.evaluate("//PlanAffectingConvert/@ConvertIssue", doc));
    }
}
