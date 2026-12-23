USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlGroupCorrelationTests
        PRIVATE CONST Grouped := " FROM gc_rows p GROUP BY p.bucket" AS STRING

        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR gc_rows (bucket I, qty I)
                INSERT INTO gc_rows VALUES (1, 2)
                INSERT INTO gc_rows VALUES (1, 1)
                INSERT INTO gc_rows VALUES (2, 2)
                CREATE CURSOR gc_keys (code I)
                INSERT INTO gc_keys VALUES (1)
                INSERT INTO gc_keys VALUES (2)
                work()
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD Reject(sql AS STRING) AS VOID
            VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql + " INTO CURSOR gc_out") })
            Check.True(failure:Message:Contains("GROUP BY"), sql + " " + failure:Message)
            Check.False(Used("gc_out"))
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD OutputClauses(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                FOREACH VAR op IN <STRING>{"1 =", "1 IN", "1 = ANY", "1 = ALL", "EXISTS"}
                    VAR condition := op + " (SELECT i.code FROM gc_keys i WHERE i.code = p.bucket" + ;
                        IIF(op == "EXISTS", " AND i.code = 1)", ")")
                    VAR projection := "SELECT p.bucket, " + condition + " AS hit" + Grouped + " ORDER BY 1"
                    VAR havingSql := "SELECT p.bucket" + Grouped + " HAVING " + condition
                    VAR ordering := "SELECT p.bucket" + Grouped + " ORDER BY IIF(" + condition + ", 2, 1)"
                    __SqlSelect(projection + " INTO CURSOR gc_out")
                    VerifyTable(2, projection, TRUE, {{1,TRUE}, {2,FALSE}})
                    __SqlSelect(havingSql + " INTO CURSOR gc_out")
                    VerifyTable(1, havingSql, TRUE, {{1}})
                    __SqlSelect(ordering + " INTO CURSOR gc_out")
                    VerifyTable(2, ordering, TRUE, {{2}, {1}})
                    FOREACH VAR sql IN <STRING>{projection, havingSql, ordering}
                        FOREACH VAR field IN <STRING>{"p.qty", "gc_rows.qty", "qty"}
                            Reject(sql:Replace("i.code = p.bucket", "i.code = " + field))
                        NEXT
                    NEXT
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ScopeAndKeys(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                SELECT p.bucket + 1 AS plusone, (SELECT COUNT(*) FROM gc_keys i WHERE i.code = gc_rows.bucket + 1) AS hits ;
                    FROM gc_rows p GROUP BY 1 ORDER BY 1 INTO CURSOR gc_out
                VerifyTable(2, "Complete outer key using the physical name", TRUE, {{2,1}, {3,0}})
                Reject("SELECT (SELECT COUNT(*) FROM gc_keys i WHERE i.code = p.bucket) FROM gc_rows p GROUP BY p.bucket + 1")

                CREATE CURSOR gc_local (qty I)
                INSERT INTO gc_local VALUES (1)
                // The second operand binds locally, even though its spelling matches the outer key.
                Reject("SELECT (SELECT COUNT(*) FROM gc_local i WHERE p.bucket + qty = 2) " + ;
                    "FROM gc_rows p GROUP BY p.bucket + qty")
                VAR nested := " HAVING EXISTS (SELECT i.code FROM gc_keys i WHERE " + ;
                    "EXISTS (SELECT 1 FROM gc_local n WHERE p.qty = 1))"
                Reject("SELECT p.bucket" + Grouped + nested)
                __SqlSelect("SELECT p.bucket" + Grouped + nested:Replace("gc_local n", "gc_local p") + ;
                    " ORDER BY 1 INTO CURSOR gc_out")
                VerifyTable(2, "Nested local alias shadows the grouped source", TRUE, {{1}, {2}})
                Reject("SELECT p.bucket FROM gc_rows p WHERE .F. GROUP BY p.bucket HAVING EXISTS " + ;
                    "(SELECT i.code FROM gc_keys i UNION ALL SELECT j.code FROM gc_keys j WHERE j.code = p.qty)")
                SELECT p.bucket, COUNT(*) AS hits FROM gc_rows p WHERE EXISTS ;
                    (SELECT i.code FROM gc_keys i WHERE i.code = p.qty AND i.code = 1) GROUP BY p.bucket INTO CURSOR gc_out
                VerifyTable(1, "WHERE runs before grouping", TRUE, {{1,1}})
            })
            RETURN
    END CLASS
END NAMESPACE
