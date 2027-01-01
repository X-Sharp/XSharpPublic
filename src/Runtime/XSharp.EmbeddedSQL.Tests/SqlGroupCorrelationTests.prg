USING System
USING System.Collections.Generic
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
                        FOREACH VAR field IN <STRING>{"p.qty", "qty"}
                            Reject(sql:Replace("i.code = p.bucket", "i.code = " + field))
                        NEXT
                    NEXT
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD GroupAliases(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR sql := "SELECT p.bucket, (SELECT COUNT(*) FROM gc_keys i WHERE i.code=p.bucket AND i.code=1) AS hits" + Grouped
                __SqlSelect(sql + " HAVING hits>0 ORDER BY hits INTO CURSOR gc_out")
                VerifyTable(1, "HAVING reads the current group's scalar", TRUE, {{1,1}})
                __SqlSelect(sql + " HAVING hits=0 INTO CURSOR gc_out")
                VerifyTable(1, "Missing matches do not inherit the previous count", TRUE, {{2,0}})
                __SqlSelect(sql + " ORDER BY hits+1 INTO CURSOR gc_out")
                VerifyTable(2, "Composite ORDER BY uses the projection alias", TRUE, {{2,0}, {1,1}})

                DifferentialTests.Calls := List<INT>{}
                TRY
                    SELECT p.bucket, (SELECT SqlParityProbe(i.code) FROM gc_keys i WHERE i.code=p.bucket) AS score ;
                        FROM gc_rows p GROUP BY p.bucket HAVING score>0 AND score<3 ORDER BY score+1 DESC INTO CURSOR gc_out
                    VerifyTable(2, "One correlated value per group across all output clauses", TRUE, {{2,2}, {1,1}})
                    Check.Equal("0,1,2", String.Join(",", DifferentialTests.Calls))
                FINALLY
                    DifferentialTests.Calls := NULL
                END TRY
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AggregateInputs(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR total := "SUM((SELECT COUNT(*) FROM gc_keys i WHERE i.code=p.bucket AND i.code=1))"
                __SqlSelect("SELECT p.bucket, " + total + " AS hits" + Grouped + " ORDER BY 1 INTO CURSOR gc_out")
                VerifyTable(2, "Repeated outer rows each contribute to the sum", TRUE, {{1,2}, {2,0}})
                __SqlSelect("SELECT " + total + " AS hits FROM gc_rows p INTO CURSOR gc_out")
                VerifyTable(1, "Global sum of correlated counts", TRUE, {{2}})
                __SqlSelect("SELECT " + total + " AS hits FROM gc_rows p WHERE .F. INTO CURSOR gc_out")
                VerifyTable(1, "An empty global sum remains NULL", TRUE, {{NULL}})
                __SqlSelect("SELECT p.bucket, " + total + " AS hits FROM gc_rows p WHERE .F. GROUP BY p.bucket INTO CURSOR gc_out")
                VerifyTable(0, "Empty input creates no groups", TRUE)

                // The first group has two different quantities. Only the second row contributes to hits.
                SELECT p.bucket, SUM((SELECT COUNT(*) FROM gc_keys i WHERE i.code=p.qty AND i.code=1)) AS hits, ;
                    COUNT((SELECT i.code FROM gc_keys i WHERE i.code<p.qty)) AS foundrows ;
                    FROM gc_rows p GROUP BY p.bucket ORDER BY 1 INTO CURSOR gc_out
                VerifyTable(2, "Aggregate inputs can reference non-key fields", TRUE, {{1,1,1}, {2,0,1}})
                Reject("SELECT " + total + " + (SELECT COUNT(*) FROM gc_keys i WHERE i.code=p.qty)" + Grouped)
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SelfJoinSources(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR scalar := "(SELECT COUNT(*) FROM gc_keys i WHERE i.code=q.bucket AND i.code=1)"
                VAR source := " FROM gc_rows p, gc_rows q GROUP BY p.bucket"
                __SqlSelect("SELECT p.bucket, q.bucket AS otherkey, " + scalar + " AS hits" + source + ;
                    ", q.bucket ORDER BY 1,2 INTO CURSOR gc_out")
                VerifyTable(4, "Both source occurrences are grouped", TRUE, {{1,1,1}, {1,2,0}, {2,1,1}, {2,2,0}})
                Reject("SELECT p.bucket, " + scalar + " AS hits" + source)
                Reject("SELECT p.bucket" + source + " HAVING " + scalar + ">0")
                Reject("SELECT p.bucket" + source + " ORDER BY " + scalar)
                Reject("SELECT p.bucket" + source + " HAVING EXISTS (SELECT i.code FROM gc_keys i WHERE " + ;
                    "EXISTS (SELECT 1 FROM gc_keys j WHERE j.code=q.bucket))")

                CREATE CURSOR gc_out (marker I)
                INSERT INTO gc_out VALUES (77)
                VAR original := RuntimeState.Workareas:CurrentWorkarea
                DbSelectArea("gc_keys")
                VAR count := RuntimeState.Workareas:OpenAliases:Count
                VAR sql := "SELECT p.bucket, " + scalar + " AS hits" + source + " INTO CURSOR gc_out"
                VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql) })
                Check.Contains("GROUP BY", failure:Message)
                Check.Equal("GC_KEYS", Alias():ToUpperInvariant())
                Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                DbSelectArea("gc_out")
                Check.Same(original, RuntimeState.Workareas:CurrentWorkarea)
                VerifyTable(1, "Invalid correlation preserves the previous cursor", TRUE, {{77}})
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ScopeAndKeys(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                SELECT p.bucket + 1 AS plusone, (SELECT COUNT(*) FROM gc_keys i WHERE i.code = gc_rows.bucket + 1) AS hits ;
                    FROM gc_rows p GROUP BY 1 ORDER BY 1 INTO CURSOR gc_out
                VerifyTable(2, "Physical qualifier is independent of the group", TRUE, {{2,0}, {3,0}})
                SELECT p.bucket + 1 AS plusone, (SELECT COUNT(*) FROM gc_keys i WHERE i.code - 1 = p.bucket) AS hits ;
                    FROM gc_rows p GROUP BY p.bucket ORDER BY 1 INTO CURSOR gc_out
                VerifyTable(2, "Correlated grouped key", TRUE, {{2,1}, {3,0}})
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
