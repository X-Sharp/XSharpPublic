USING XSharp.TestSupport
USING System
USING System.Collections.Generic
USING System.IO
USING System.Text
USING XSharp.RDD
USING XSharp.RDD.Enums
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    [Xunit.Trait("Verification", "Differential")];
    PUBLIC CLASS DifferentialTests
        INTERNAL STATIC Calls AS List<INT>

        PRIVATE STATIC METHOD Metric(name AS STRING) AS INT
            VAR collector := TYPEOF(XSharp.Parsers.SQLParser):Assembly:GetType("XSharp.Data.Sql.SqlTopRows", TRUE)
            RETURN (INT)collector:GetField(name, System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static):GetValue(NULL)

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TopBoundaries(temporary AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR top_rows (id I, grp I)
                FOR VAR n := 1 TO 1000
                    DbAppend()
                    FieldPut(1, n)
                    FieldPut(2, IIF(n < 500, 9, n % 5))
                NEXT
                VAR saved := RuntimeState.SqlOptimizeTemporaryIndexes
                TRY
                    RuntimeState.SqlOptimizeTemporaryIndexes := temporary
                    SELECT TOP 10 id FROM top_rows ORDER BY id DESC INTO CURSOR best
                FINALLY
                    RuntimeState.SqlOptimizeTemporaryIndexes := saved
                END TRY
                XunitAssert.Equal(IIF(temporary, 10, 1000), Metric("LastCandidates"))
                XunitAssert.Equal(10, Metric("LastPeak"))
                XunitAssert.Equal(IIF(temporary, 0, 990), Metric("LastDiscarded"))
                FOR VAR n := 1 TO 10
                    DbGoTo(n)
                    XunitAssert.Equal(1001-n, (INT)FieldGet(1))
                NEXT
                USE IN best
                SELECT TOP 1 id,grp FROM top_rows ORDER BY grp INTO CURSOR tied
                XunitAssert.Equal(101, (INT)RecCount())
                FOR VAR n := 1 TO 101
                    DbGoTo(n)
                    XunitAssert.Equal(495+n*5, (INT)FieldGet(1))
                NEXT
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD VerifyOrderedResult(sql AS STRING, expected AS ARRAY) AS VOID
            VAR before := Position()
            __SqlSelect(sql + " INTO CURSOR best")
            XunitAssert.Equal((INT)expected:Count, (INT)_TALLY)
            VerifyTable((DWORD)expected:Count, sql, TRUE, expected)
            DbSelectArea("top_rows")
            XunitAssert.Equal(before, Position())
            RETURN

        PRIVATE STATIC METHOD VerifyIndexedTop(sql AS STRING, visited AS INT, expected AS ARRAY) AS VOID
            VAR plans := SqlOptimizationCount("IndexOrderedTopPlans")
            VAR rows := SqlOptimizationCount("IndexOrderedTopRows")
            VerifyOrderedResult(sql, expected)
            VAR enabled := XSharp.VFP.EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            XunitAssert.Equal(IIF(enabled, 1, 0), SqlOptimizationCount("IndexOrderedTopPlans") - plans)
            XunitAssert.Equal(IIF(enabled, visited, 0), SqlOptimizationCount("IndexOrderedTopRows") - rows)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD IndexOrderedTop(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR top_rows (id I, grp I NULL)
                INSERT INTO top_rows VALUES (5, 3)
                INSERT INTO top_rows VALUES (4, .NULL.)
                INSERT INTO top_rows VALUES (2, 3)
                INSERT INTO top_rows VALUES (8, 1)
                INSERT INTO top_rows VALUES (3, 2)
                INSERT INTO top_rows VALUES (6, 1)
                INSERT INTO top_rows VALUES (1, 4)
                INDEX ON grp TAG bygrp
                FOREACH VAR isDesc IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("bygrp",, isDesc)
                    OrdSetFocus(0)
                    DbGoTo(5)
                    VerifyIndexedTop("SELECT TOP 2 id, grp AS score FROM top_rows ORDER BY score", ;
                        4, {{4,.NULL.}, {8,1}, {6,1}})
                    DbGoTop()
                    DbSkip(-1)
                    VerifyIndexedTop("SELECT TOP 2 * FROM top_rows ORDER BY 2 DESC", 4, {{1,4}, {5,3}, {2,3}})

                    // The original active order determines the order within each tie.
                    OrdSetFocus("bygrp")
                    DbGoBottom()
                    DbSkip()
                    VerifyIndexedTop("SELECT TOP 2 t.id FROM top_rows t ORDER BY t.grp", ;
                        4, IIF(isDesc, {{4}, {6}, {8}}, {{4}, {8}, {6}}))
                    VerifyIndexedTop("SELECT TOP 2 id FROM top_rows ORDER BY grp DESC", ;
                        4, IIF(isDesc, {{1}, {2}, {5}}, {{1}, {5}, {2}}))
                    XunitAssert.Equal(isDesc, OrdDescend())
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD OrderedTopPercent(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                SET DELETED OFF
                CREATE CURSOR top_rows (id I, grp I NULL, extra I)
                VerifyOrderedResult("SELECT TOP 1 PERCENT id FROM top_rows ORDER BY id", {})
                FOR VAR n := 1 TO 32
                    DbAppend()
                    FieldPut(1, n)
                    FieldPut(2, IIF(n <= 2, (USUAL).NULL., (USUAL)Math.Min(n, 30)))
                    FieldPut(3, n % 2)
                NEXT
                DbGoTo(8)
                VerifyOrderedResult("SELECT TOP 4 PERCENT id FROM top_rows ORDER BY id DESC", {{32}, {31}})
                IF !disabled
                    XunitAssert.Equal(32, Metric("LastCandidates"))
                    XunitAssert.Equal(2, Metric("LastPeak"))
                ENDIF
                VerifyOrderedResult("SELECT TOP 4 PERCENT id FROM top_rows ORDER BY grp DESC, id", {{30}, {31}})
                INDEX ON id TAG byid
                INDEX ON grp TAG bygrp
                OrdSetFocus(0)
                DbGoTo(8)
                VerifyIndexedTop("SELECT TOP 0.01 PERCENT id FROM top_rows ORDER BY grp", 3, {{1}, {2}})
                VerifyIndexedTop("SELECT TOP (2 + 2) PERCENT id FROM top_rows ORDER BY grp DESC", 4, {{30}, {31}, {32}})
                VerifyIndexedTop("SELECT TOP 12.5 PERCENT id FROM top_rows ORDER BY id", 5, {{1}, {2}, {3}, {4}})

                // The cutoff uses the 24 exact matches.
                VAR bitmaps := SqlOptimizationCount("BitmapIndexOrderPlans")
                VerifyIndexedTop("SELECT TOP 10 PERCENT id FROM top_rows WHERE id <= 24 ORDER BY grp", 4, {{1}, {2}, {3}})
                VerifySqlOptimization("BitmapIndexOrderPlans", bitmaps)

                VAR plans := SqlOptimizationCount("IndexOrderedTopPlans")
                VAR savedOptimize := RuntimeState.Optimize
                TRY
                    SET OPTIMIZE OFF
                    VerifyOrderedResult("SELECT TOP 4 PERCENT id FROM top_rows ORDER BY id", {{1}, {2}})
                FINALLY
                    RuntimeState.Optimize := savedOptimize
                END TRY
                VerifyOrderedResult("SELECT TOP 10 PERCENT id FROM top_rows WHERE id <= 24 AND extra = 1 ORDER BY id", {{1}, {3}})
                VerifyOrderedResult("SELECT DISTINCT TOP 10 PERCENT extra FROM top_rows ORDER BY extra", {{0}})
                VerifyOrderedResult("SELECT TOP 13 PERCENT id FROM top_rows ORDER BY id", {{1}, {2}, {3}, {4}, {5}})
                OrdSetFocus("byid")
                OrdScope(0, 17)
                VerifyOrderedResult("SELECT TOP 10 PERCENT id FROM top_rows ORDER BY id", {{17}, {18}})
                OrdScope(0, NIL)
                OrdSetFocus(0)
                DbSetFilter("id <= 16")
                VerifyOrderedResult("SELECT TOP 10 PERCENT id FROM top_rows ORDER BY id", {{1}, {2}, {3}, {4}})
                DbClearFilter()
                DbGoTo(1)
                DbDelete()
                DbGoTo(8)
                SET DELETED ON
                VerifyOrderedResult("SELECT TOP 3.2 PERCENT id FROM top_rows ORDER BY id", {{2}})
                SET DELETED OFF
                VAR failure := XunitAssert.ThrowsAny<Error>({ =>
                    SELECT TOP 1 PERCENT CAST(SqlTopSortProbe(id) AS I) AS seen FROM top_rows ORDER BY id INTO CURSOR best
                })
                XunitAssert.Contains("Sort error on row 5", failure:Message)
                XunitAssert.False(Used("best"))
                XunitAssert.Equal(plans, SqlOptimizationCount("IndexOrderedTopPlans"))
                FOREACH VAR invalid IN <STRING>{"0", "100.01"}
                    failure := XunitAssert.ThrowsAny<Error>({ =>
                        __SqlSelect("SELECT TOP " + invalid + " PERCENT id FROM top_rows ORDER BY id INTO CURSOR best")
                    })
                    XunitAssert.Contains("TOP PERCENT", failure:Message)
                    XunitAssert.False(Used("best"))
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD GroupedOutput(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR weights (grp I, points I)
                INSERT INTO weights VALUES (1, 5)
                INSERT INTO weights VALUES (2, 1)
                INSERT INTO weights VALUES (3, 9)
                CREATE CURSOR top_rows (grp I)
                FOR VAR n := 256 DOWNTO 1
                    DbAppend()
                    FieldPut(1, n)
                NEXT
                INSERT INTO top_rows VALUES (1)
                INSERT INTO top_rows VALUES (3)
                DbGoTo(17)
                VAR grouped := " grp, COUNT(*) AS hits FROM top_rows GROUP BY grp"
                VAR savedCollation := SetFoxCollation("MACHINE")
                TRY
                    VerifyOrderedResult("SELECT" + grouped + " HAVING COUNT(*) > 1", {{1,2}, {3,2}})
                FINALLY
                    SetFoxCollation(savedCollation)
                END TRY
                VerifyOrderedResult("SELECT" + grouped + " HAVING COUNT(*) > 2 ORDER BY grp", {})
                VerifyOrderedResult("SELECT TOP 1" + grouped + " ORDER BY 2 DESC", {{3,2}, {1,2}})
                VerifyOrderedResult("SELECT TOP 100 PERCENT" + grouped + " HAVING COUNT(*) > 1 ORDER BY grp DESC", {{3,2}, {1,2}})
                VerifyOrderedResult("SELECT DISTINCT COUNT(*) AS hits FROM top_rows GROUP BY grp ORDER BY 1 DESC", {{2}, {1}})
                VerifyOrderedResult("SELECT t.grp FROM top_rows t GROUP BY t.grp " + ;
                    "HAVING (SELECT w.points FROM weights w WHERE w.grp = t.grp) > 1 ORDER BY t.grp", {{1}, {3}})
                // Only ORDER BY needs the grouped source, including its NULL-extended row.
                VerifyOrderedResult("SELECT w.grp, COUNT(*) AS hits FROM top_rows t LEFT JOIN weights w ON t.grp = w.grp " + ;
                    "GROUP BY w.grp ORDER BY (SELECT m.points FROM weights m WHERE m.grp = w.grp) DESC", ;
                    {{3,2}, {1,2}, {2,1}, {.NULL.,253}})

                VAR ranked := "SELECT TOP 1 t.grp, (SELECT w.points FROM weights w WHERE w.grp = t.grp) AS pts " + ;
                    "FROM top_rows t WHERE t.grp <= 3 GROUP BY t.grp ORDER BY t.grp DESC"
                VerifyOrderedResult(ranked, {{3,9}})
                // The last group cannot win, but its projection must still read the matching source row.
                INSERT INTO weights VALUES (1, 7)
                DbSelectArea("top_rows")
                VAR before := Position()
                _TALLY := 77
                VAR failure := XunitAssert.ThrowsAny<Error>({ => __SqlSelect(ranked + " INTO CURSOR best") })
                XunitAssert.Contains("more than one record", failure:Message)
                XunitAssert.False(Used("best"))
                XunitAssert.Equal(77, (INT)_TALLY)
                XunitAssert.Equal(before, Position())
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD GroupedTopReuse(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR top_rows (grp I, score I NULL, extra I)
                INSERT INTO top_rows VALUES (1, 30, 9)
                INSERT INTO top_rows VALUES (2, 15, 8)
                INSERT INTO top_rows VALUES (3, 10, 7)
                INSERT INTO top_rows VALUES (4, 20, 8)
                INSERT INTO top_rows VALUES (5, 40, 4)
                INSERT INTO top_rows VALUES (6, 20, 8)
                INSERT INTO top_rows VALUES (7, .NULL., 2)
                INSERT INTO top_rows VALUES (8, .NULL., 3)
                INSERT INTO top_rows VALUES (2, 5, 1)
                DbGoTo(4)
                VAR grouped := " grp, SUM(score) AS total FROM top_rows GROUP BY grp"
                VAR ordered := grouped + " HAVING SUM(score) > 0 ORDER BY 2, MAX(extra) DESC"
                // Groups 4 and 6 reuse an evicted row and a rejected row. Both tie after group 2.
                VerifyOrderedResult("SELECT TOP 2" + ordered, {{3,10}, {2,20}, {4,20}, {6,20}})
                IF !disabled
                    XunitAssert.Equal(6, Metric("LastCandidates"))
                    XunitAssert.Equal(4, Metric("LastPeak"))
                    XunitAssert.Equal(2, Metric("LastDiscarded"))
                ENDIF
                VerifyOrderedResult("SELECT TOP 25 PERCENT" + ordered, {{3,10}, {2,20}, {4,20}, {6,20}})
                // A new cutoff drops all the old ties. Only the hidden key separates the NULLs.
                VerifyOrderedResult("SELECT TOP 2" + grouped + " ORDER BY 2, MAX(extra) DESC", {{8,.NULL.}, {7,.NULL.}})
                VerifyOrderedResult("SELECT DISTINCT TOP 2 SUM(score) AS total FROM top_rows GROUP BY grp ORDER BY 1", ;
                    {{.NULL.}, {10}})
                VerifyOrderedResult("SELECT DISTINCT SUM(score) AS total, MAX(extra) AS peak FROM top_rows " + ;
                    "GROUP BY grp ORDER BY 1, 2 DESC", {{.NULL.,3}, {.NULL.,2}, {10,7}, {20,8}, {30,9}, {40,4}})
                // The first group with total 20 is group 2. Later copies must not change its sort key.
                VerifyOrderedResult("SELECT DISTINCT SUM(score) AS total FROM top_rows GROUP BY grp ORDER BY grp DESC", ;
                    {{.NULL.}, {40}, {10}, {20}, {30}})
                VerifyOrderedResult("SELECT TOP 2" + grouped + " ORDER BY 1 DESC, 2", {{8,.NULL.}, {7,.NULL.}})
                VerifyOrderedResult("SELECT TOP 1 grp FROM top_rows GROUP BY grp ORDER BY COUNT(*)", ;
                    {{1}, {3}, {4}, {5}, {6}, {7}, {8}})

                // Only a group beyond the cutoff can supply the type of the winning NULL.
                PRIVATE probeOffset := 0
                SELECT TOP 1 grp, SqlDynamicIntUdf(grp+m.probeOffset) AS dyn FROM top_rows GROUP BY grp ORDER BY grp INTO CURSOR best
                VerifySchemaColumn(DbStruct(), 2, "I", 4, 0, TRUE)
                VerifyTable(1, "Grouped dynamic projection", TRUE, {{1,.NULL.}})

                Calls := List<INT>{}
                TRY
                    VAR failure := XunitAssert.ThrowsAny<Error>({ =>
                        SELECT TOP 1 CAST(SqlParityProbe(grp) AS I) AS seen FROM top_rows ;
                            GROUP BY grp ORDER BY grp, SqlTopSortProbe(grp) INTO CURSOR best
                    })
                    XunitAssert.Contains("Sort error on row 5", failure:Message)
                    XunitAssert.Equal("1,1,1,2,3,4,5", String.Join(",", Calls))
                    XunitAssert.False(Used("best"))
                FINALLY
                    Calls := NULL
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ImplicitGroupKeys(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR savedCollation := SetFoxCollation("MACHINE")
                TRY
                    CREATE CURSOR top_rows (grp I NULL, label C(4) NULL, dayval D, amt I)
                    INSERT INTO top_rows VALUES (1, "B", {^2024-01-01}, 1)
                    INSERT INTO top_rows VALUES (1, "A", {^2024-01-02}, 2)
                    INSERT INTO top_rows VALUES (.NULL., "B", {^2024-01-01}, 3)
                    INSERT INTO top_rows VALUES (1, "A", {^2024-01-01}, 4)
                    INSERT INTO top_rows VALUES (1, .NULL., {^2024-01-01}, 5)
                    INSERT INTO top_rows VALUES (1, "A", {^2024-01-01}, 6)
                    VerifyOrderedResult("SELECT grp, dayval, SUM(amt) AS total FROM top_rows GROUP BY grp, dayval", ;
                        {{.NULL.,{^2024-01-01},3}, {1,{^2024-01-01},16}, {1,{^2024-01-02},2}})
                    // The middle key needs byte ordering without changing the projected text or adjacent keys.
                    SELECT grp, label AS descr, dayval, SUM(amt) AS total FROM top_rows ;
                        GROUP BY grp, label, dayval INTO CURSOR best
                    VerifySchemaColumn(DbStruct(), 2, "C", 4, 0, TRUE)
                    VerifyTable(5, "Mixed implicit group keys", TRUE, ;
                        {{.NULL.,"B",{^2024-01-01},3}, {1,.NULL.,{^2024-01-01},5}, ;
                         {1,"A",{^2024-01-01},10}, {1,"A",{^2024-01-02},2}, {1,"B",{^2024-01-01},1}})
                    DbSelectArea("top_rows")
                    VerifyOrderedResult("SELECT SUM(amt) AS total FROM top_rows GROUP BY DTOT(dayval)", {{19}, {2}})
                    INSERT INTO top_rows VALUES (1, "a", {^2024-01-01}, 8)
                    SetFoxCollation("GENERAL")
                    VerifyOrderedResult("SELECT SUM(amt) AS total FROM top_rows GROUP BY label ORDER BY 1", {{4}, {5}, {20}})
                FINALLY
                    SetFoxCollation(savedCollation)
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD IndexOrderedTopVisibility(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR top_rows (id I, amt N(8,2) NULL, dayval D NULL, grp I)
                INSERT INTO top_rows VALUES (7, 1.50, {^2024-01-02}, 1)
                INSERT INTO top_rows VALUES (5, .NULL., .NULL., 1)
                INSERT INTO top_rows VALUES (4, -1.25, STOD(""), 1)
                INSERT INTO top_rows VALUES (2, 0, {^2024-01-01}, 1)
                INSERT INTO top_rows VALUES (8, -1.25, STOD(""), 1)
                INSERT INTO top_rows VALUES (1, 3, {^2024-01-04}, 1)
                INDEX ON amt TAG byamt
                INDEX ON dayval TAG byday DESCENDING
                INDEX ON grp TAG bygrp
                OrdSetFocus(0)
                SetDeleted(FALSE)
                DbGoTo(2)
                DbDelete()
                VerifyIndexedTop("SELECT TOP 2 id FROM top_rows ORDER BY dayval", 4, {{5}, {4}, {8}})
                VerifyIndexedTop("SELECT TOP 2 id FROM top_rows WHERE id < 5 ORDER BY amt", 5, {{4}, {2}})
                // The first row past the cutoff fails WHERE. It must still end traversal.
                VerifyIndexedTop("SELECT TOP 2 id FROM top_rows WHERE id >= 4 AND id <= 7 ORDER BY amt", 4, {{5}, {4}})
                SetDeleted(TRUE)
                DbGoTo(1)
                VerifyIndexedTop("SELECT TOP 1 id FROM top_rows ORDER BY dayval", 3, {{4}, {8}})
                VerifyIndexedTop("SELECT TOP 3 id,amt FROM top_rows ORDER BY amt DESC", 4, {{1,3}, {7,1.50}, {2,0}})
                VerifyIndexedTop("SELECT TOP 1 id FROM top_rows ORDER BY grp DESC", 5, {{7}, {4}, {2}, {8}, {1}})
                VerifyIndexedTop("SELECT TOP 2 id FROM top_rows WHERE id > 10 ORDER BY amt DESC", 5, {})
                DELETE FROM top_rows
                VerifyIndexedTop("SELECT TOP 1 id FROM top_rows ORDER BY amt DESC", 0, {})
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD VerifyIndexedOrder(sql AS STRING, peak AS INT, expected AS ARRAY) AS VOID
            VAR plans := SqlOptimizationCount("IndexOrderedPlans")
            VerifyOrderedResult(sql, expected)
            VerifySqlOptimization("IndexOrderedPlans", plans)
            IF XSharp.VFP.EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
                XunitAssert.Equal(peak, SqlOptimizationCount("LastIndexOrderPeak"))
            ENDIF
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD IndexOrderedScan(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR top_rows (id I, grp I NOT NULL)
                INSERT INTO top_rows VALUES (5, 3)
                INSERT INTO top_rows VALUES (8, 1)
                INSERT INTO top_rows VALUES (2, 3)
                INSERT INTO top_rows VALUES (9, 1)
                INSERT INTO top_rows VALUES (3, 2)
                INSERT INTO top_rows VALUES (6, 1)
                INSERT INTO top_rows VALUES (1, 4)
                INDEX ON grp TAG bygrp
                FOREACH VAR isDesc IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("bygrp",, isDesc)
                    OrdSetFocus(0)
                    DbGoTo(5)
                    VerifyIndexedOrder("SELECT id, grp AS score FROM top_rows ORDER BY score", 0, ;
                        {{8,1}, {9,1}, {6,1}, {3,2}, {5,3}, {2,3}, {1,4}})
                    DbGoTop()
                    DbSkip(-1)
                    VerifyIndexedOrder("SELECT * FROM top_rows ORDER BY 2 DESC", 3, ;
                        {{1,4}, {5,3}, {2,3}, {3,2}, {8,1}, {9,1}, {6,1}})

                    OrdSetFocus("bygrp")
                    DbGoBottom()
                    DbSkip()
                    VerifyIndexedOrder("SELECT t.id FROM top_rows t ORDER BY t.grp", IIF(isDesc, 3, 0), ;
                        IIF(isDesc, {{6}, {9}, {8}, {3}, {2}, {5}, {1}}, {{8}, {9}, {6}, {3}, {5}, {2}, {1}}))
                    VerifyIndexedOrder("SELECT id FROM top_rows WHERE id < 8 ORDER BY grp DESC", IIF(isDesc, 0, 2), ;
                        IIF(isDesc, {{1}, {2}, {5}, {3}, {6}}, {{1}, {5}, {2}, {3}, {6}}))
                    XunitAssert.Equal(isDesc, OrdDescend())
                NEXT
            }, disabled)
            RETURN

        INTERNAL STATIC METHOD SetRawValue(recno AS INT, offset AS INT, value AS STRING) AS VOID
            DbGoTo(recno)
            VAR rdd := RuntimeState.DataSession:CurrentWorkarea
            VAR record := rdd:GetRec()
            System.Array.Copy(Encoding.ASCII:GetBytes(value), 0, record, offset, value:Length)
            XunitAssert.True(rdd:PutRec(record))
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD IndexOrderedKeyBoundaries(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR top_rows (id I, amt N(8,2), dayval D)
                INSERT INTO top_rows VALUES (1, 0, STOD(""))
                INSERT INTO top_rows VALUES (2, 0, STOD(""))
                INSERT INTO top_rows VALUES (3, 1, {^2024-01-02})
                INSERT INTO top_rows VALUES (4, -1, {^2024-01-01})
                // Preserve both representations that ordinary field writes normalize.
                SetRawValue(1, 13, "00010101")
                SetRawValue(2, 5, "   -0.00")
                INDEX ON amt TAG byamt
                INDEX ON dayval TAG byday
                OrdSetFocus(0)
                VerifyIndexedOrder("SELECT id FROM top_rows ORDER BY amt", 2, {{4}, {1}, {2}, {3}})
                VerifyIndexedOrder("SELECT id FROM top_rows ORDER BY amt DESC", 2, {{3}, {1}, {2}, {4}})
                VerifyIndexedOrder("SELECT id FROM top_rows ORDER BY dayval", 2, {{2}, {1}, {4}, {3}})
                VerifyIndexedOrder("SELECT id FROM top_rows ORDER BY dayval DESC", 2, {{3}, {4}, {1}, {2}})
                VerifyIndexedTop("SELECT TOP 1 id FROM top_rows ORDER BY dayval", 3, {{2}})
                VerifyIndexedTop("SELECT TOP 3 id FROM top_rows ORDER BY dayval DESC", 4, {{3}, {4}, {1}})
                VerifyIndexedOrder("SELECT t.amt, t.dayval, t.id, t.amt AS price FROM top_rows t WHERE id >= 3 ORDER BY price", ;
                    0, {{-1, {^2024-01-01}, 4, -1}, {1, {^2024-01-02}, 3, 1}})
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD IndexOrderedVisibility(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR top_rows (id I, amt N(8,2) NULL, grp I)
                INDEX ON grp TAG bygrp
                OrdSetFocus(0)
                VerifyOrderedResult("SELECT id FROM top_rows ORDER BY grp DESC", {})
                INSERT INTO top_rows VALUES (7, 1.50, 1)
                INSERT INTO top_rows VALUES (5, .NULL., 1)
                INSERT INTO top_rows VALUES (4, -1.25, 1)
                INSERT INTO top_rows VALUES (2, .NULL., 1)
                INSERT INTO top_rows VALUES (8, -1.25, 1)
                INDEX ON amt TAG byamt
                OrdSetFocus(0)
                SetDeleted(FALSE)
                DbGoTo(1)
                DbDelete()
                VerifyIndexedOrder("SELECT id FROM top_rows ORDER BY grp DESC", 5, {{7}, {5}, {4}, {2}, {8}})
                SetDeleted(TRUE)
                DbGoTo(3)
                VerifyIndexedOrder("SELECT id FROM top_rows WHERE id > 10 ORDER BY amt DESC", 0, {})
                VerifyIndexedOrder("SELECT id FROM top_rows ORDER BY amt DESC", 2, {{4}, {8}, {5}, {2}})

                VAR area := RuntimeState.DataSession:CurrentWorkarea:Area
                VAR plans := SqlOptimizationCount("IndexOrderedPlans")
                SELECT id, amt AS price FROM top_rows ORDER BY price INTO CURSOR top_rows
                VerifySqlOptimization("IndexOrderedPlans", plans)
                XunitAssert.Equal(area, RuntimeState.DataSession:CurrentWorkarea:Area)
                XunitAssert.Equal(4, (INT)_TALLY)
                XunitAssert.True((LOGIC)DbInfo(DBI_ISREADONLY))
                VerifyFieldType("top_rows", "price", "N:0", "Ordered replacement")
                VerifyFieldNullability("top_rows", "price", TRUE, "Ordered replacement")
                VerifyTable(4, "Ordered replacement", TRUE, {{5,.NULL.}, {2,.NULL.}, {4,-1.25}, {8,-1.25}})
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TopRowReuse(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR top_rows (id I, grp I, score I NULL)
                INSERT INTO top_rows VALUES (1, 3, 3)
                INSERT INTO top_rows VALUES (2, 2, 3)
                INSERT INTO top_rows VALUES (3, 1, 2)
                INSERT INTO top_rows VALUES (4, 2, 4)
                INSERT INTO top_rows VALUES (5, 4, .NULL.)
                INSERT INTO top_rows VALUES (6, 5, .NULL.)

                VAR ranked := "SELECT DISTINCT TOP 1 score AS points, grp FROM top_rows ORDER BY "
                VerifyOrderedResult(ranked + "points, 2 DESC", {{.NULL.,5}})
                VerifyOrderedResult(ranked + "2, 1 DESC", {{2,1}})
                VerifyOrderedResult(ranked + "1, 1 DESC", {{.NULL.,4}, {.NULL.,5}})

                // Row 4 reuses row 1's buffers and must follow row 2 in the tie.
                SELECT TOP 2 id,score FROM top_rows ORDER BY grp INTO CURSOR best
                VerifyTable(3, "Stable cutoff ties", TRUE, {{3,2}, {2,3}, {4,4}})
                SELECT TOP 2 id FROM top_rows WHERE score IS NOT NULL ORDER BY score INTO CURSOR best
                VerifyTable(3, "Evicted row still ties", TRUE, {{3}, {1}, {2}})
                SELECT TOP 2 id,score FROM top_rows ORDER BY score,grp DESC INTO CURSOR best
                VerifyTable(2, "New cutoff with a hidden second key", TRUE, {{6,.NULL.}, {5,.NULL.}})

                Calls := List<INT>{}
                TRY
                    SELECT TOP 1 CAST(SqlParityProbe(id) AS I) AS seen FROM top_rows ;
                        ORDER BY SqlParityProbe(id + 10) INTO CURSOR best
                    VerifyTable(1, "Rejected rows still evaluate projections and sort keys", TRUE, {{1}})
                    XunitAssert.Equal("1,1,1,11,2,12,3,13,4,14,5,15,6,16", String.Join(",", Calls))
                    IF !disabled
                        XunitAssert.Equal(5, Metric("LastDiscarded"))
                    ENDIF
                    Calls:Clear()
                    SELECT DISTINCT TOP 2 grp FROM top_rows ORDER BY SqlParityProbe(id) DESC INTO CURSOR best
                    VerifyTable(2, "Duplicate keys skip the hidden sort expression", TRUE, {{5}, {4}})
                    XunitAssert.Equal("1,2,3,5,6", String.Join(",", Calls))
                FINALLY
                    Calls := NULL
                END TRY

                VAR failure := XunitAssert.ThrowsAny<Error>({ =>
                    SELECT TOP 1 id FROM top_rows ORDER BY id,SqlTopSortProbe(id) INTO CURSOR best
                })
                XunitAssert.Contains("Sort error on row 5", failure:Message)
                XunitAssert.False(Used("best"))

                // The DISTINCT set must still recognize the discarded key 3.
                INSERT INTO top_rows VALUES (7, 3, 1)
                SELECT DISTINCT TOP 2 grp FROM top_rows ORDER BY grp INTO CURSOR best
                VerifyTable(2, "Distinct discarded rows", TRUE, {{1}, {2}})
                IF !disabled
                    XunitAssert.Equal(5, Metric("LastCandidates"))
                ENDIF
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ComparePlans(writes AS LOGIC) AS VOID
            VAR extended := Environment.GetEnvironmentVariable("XSHARP_SQL_STRESS") == "1"
            FOR VAR seed := 1 TO IIF(extended, IIF(writes, 100, 200), 10)
                VAR baseline := ExecuteSeed(seed, writes, TRUE)
                VAR optimized := ExecuteSeed(seed, writes, FALSE)
                XunitAssert.Equal(baseline:Count, optimized:Count)
                FOR VAR n := 0 TO baseline:Count - 1
                    IF !String.Equals(baseline[n], optimized[n], StringComparison.Ordinal)
                        THROW Exception{i"Seed {seed} step {n} baseline {baseline[n]} optimized {optimized[n]}"}
                    ENDIF
                NEXT
            NEXT
            RETURN

        PRIVATE STATIC METHOD ExecuteSeed(seed AS INT, writes AS LOGIC, disabled AS LOGIC) AS List<STRING>
            VAR report := List<STRING>{}
            RunInEmbeddedSqlScope({ =>
                VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                VAR collate := RuntimeState.GetValue<STRING>(Set.CollateFox)
                VAR cp := RuntimeState.WinCodePage
                VAR exact := RuntimeState.GetValue<LOGIC>(Set.Exact)
                TRY
                    SetDeleted(seed % 2 == 0)
                    RuntimeState.SetValue(Set.SqlAnsi, seed % 3 == 0)
                    RuntimeState.SetValue(Set.Exact, seed % 4 == 0)
                    RuntimeState.WinCodePage := IIF(seed % 5 == 0, 850, 1252)
                    RuntimeState.SetValue(Set.CollateFox, IIF(seed % 7 == 0, "GENERAL", "MACHINE"))
                    Calls := List<INT>{}
                    Prepare(seed)
                    IF writes
                        WriteCases(seed, report)
                    ELSE
                        ReadCases(seed, report)
                    ENDIF
                CATCH failure AS Exception
                    THROW Exception{i"SQL seed {seed} disabled {disabled} after {report:Count} cases", failure}
                FINALLY
                    Calls := NULL
                    RuntimeState.SetValue(Set.SqlAnsi, ansi)
                    RuntimeState.SetValue(Set.Exact, exact)
                    RuntimeState.SetValue(Set.CollateFox, collate)
                    RuntimeState.WinCodePage := cp
                END TRY
            }, disabled)
            RETURN report

        PRIVATE STATIC METHOD Prepare(seed AS INT) AS VOID
            VAR data := Random{seed}
            CREATE TABLE targets FREE (id I UNIQUE, grp I, qty I NULL, txt C(6), note M)
            FOR VAR n := 1 TO 48
                DbAppend()
                FieldPut(1, n)
                FieldPut(2, data:Next(IIF(seed % 3 == 0, 2, 8)))
                FieldPut(3, IIF(n % 7 == 0, (USUAL).NULL., (USUAL)data:Next(50)))
                FieldPut(4, IIF(n % 3 == 0, "AB", IIF(n % 2 == 0, "abc", "ABC")))
                FieldPut(5, "memo" + n:ToString())
                IF n % 11 == 0
                    DbDelete()
                ENDIF
            NEXT
            INDEX ON grp TAG bygrp
            INDEX ON txt TAG bytxt
            IF seed % 2 == 0
                INDEX ON UPPER(txt) TAG folded DESCENDING
            ELSE
                INDEX ON qty TAG partial FOR id > 5
            ENDIF
            CREATE CURSOR lookups (keyid I, delta I)
            FOR VAR n := 1 TO 12
                DbAppend()
                FieldPut(1, n % 5)
                FieldPut(2, n)
            NEXT
            DbGoTop()
            DbSelectArea("targets")
            IF seed % 4 == 0
                OrdSetFocus("bygrp")
            ELSE
                OrdSetFocus(0)
            ENDIF
            IF seed % 6 == 0
                DbSetFilter("id > 3")
            ENDIF
            DbGoTo(3)
            RETURN

        PRIVATE STATIC METHOD Position() AS STRING
            RETURN i"{Alias()}:{RecNo()}:{Bof()}:{Eof()}:{Found()}:{OrdName()}"

        PRIVATE STATIC METHOD Snapshot(ordered AS LOGIC) AS STRING
            VAR schema := StringBuilder{}
            VAR fields := DbStruct()
            FOR VAR col := 1 TO (INT)FCount()
                VAR flags := RuntimeState.DataSession:CurrentWorkarea:GetField(col):Flags
                schema:Append(i"{fields[col][1]}:{fields[col][2]}:{fields[col][3]}:{fields[col][4]}:{flags};")
            NEXT
            VAR rows := List<STRING>{}
            FOR VAR row := 1 TO (INT)RecCount()
                DbGoTo(row)
                VAR values := StringBuilder{}
                values:Append(Deleted())
                FOR VAR col := 1 TO (INT)FCount()
                    VAR cell := FieldGet(col)
                    IF IsNull(cell)
                        values:Append("|NULL")
                    ELSE
                        LOCAL txtValue := cell:ToString() AS STRING
                        values:Append("|"):Append(txtValue:Length):Append(":"):Append(txtValue)
                    ENDIF
                NEXT
                rows:Add(values:ToString())
            NEXT
            IF !ordered
                rows:Sort(StringComparer.Ordinal)
            ENDIF
            RETURN schema:ToString() + String.Join("/", rows)

        PRIVATE STATIC METHOD Observe(sql AS STRING, report AS List<STRING>, expected := 0u AS DWORD, ;
            indexedEnd := 0 AS INT) AS VOID
            DbSelectArea("targets")
            Calls:Clear()
            LOCAL code := 0u AS DWORD
            TRY
                IF sql:StartsWith("UPDATE")
                    __SqlUpdate(sql)
                ELSEIF sql:StartsWith("DELETE")
                    __SqlDelete(sql)
                ELSE
                    __SqlSelect(sql + " INTO CURSOR got READWRITE")
                ENDIF
            CATCH failure AS Error
                IF failure:SubCode != expected .OR. expected == 0
                    THROW Exception{sql, failure}
                ENDIF
                code := failure:SubCode
            END TRY
            XunitAssert.Equal(expected, code)
            VAR tally := (INT)_TALLY
            IF indexedEnd > 0
                // Verify the plan-specific position before comparing the remaining state.
                VAR indexed := RuntimeState.Optimize .AND. XSharp.VFP.EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
                XunitAssert.Equal(IIF(indexed, indexedEnd, (INT)RecCount()), (INT)RecNo())
                DbGoTo(RecCount())
            ENDIF
            VAR state := i"{sql} {code} {tally} {Position()} " + String.Join(",", Calls)
            IF Used("got")
                state += Snapshot(sql:Contains("ORDER BY"))
                DbCloseArea()
            ENDIF
            FOREACH VAR name IN <STRING>{"lookups", "targets"}
                DbSelectArea(name)
                state += Position()
            NEXT
            report:Add(state)
            RETURN

        PRIVATE STATIC METHOD ReadCases(seed AS INT, report AS List<STRING>) AS VOID
            VAR k := seed % 10
            VAR seeks := QueryOptimizerIndexSeekCount()
            Observe("SELECT id FROM targets WHERE id=19", report)
            IF seed == 1
                VerifyIndexEqualitySeek(seeks, XSharp.VFP.EmbeddedSqlRuntimeOptions.OptimizationsEnabled())
            ENDIF
            Observe("SELECT id FROM targets WHERE txt == 'AB' ORDER BY id", report)
            Observe(i"SELECT id,qty FROM targets WHERE (grp={k} OR grp IN (1,4)) AND NOT (qty IS NULL) ORDER BY id", report)
            Observe("SELECT id FROM targets WHERE txt <= 'AB' ORDER BY id", report)
            Observe("SELECT id FROM targets WHERE txt <= '' ORDER BY id", report)
            Observe("SELECT DISTINCT txt FROM targets WHERE txt >= 'AB'", report)
            Observe("SELECT grp,COUNT(*) AS cnt,SUM(qty) AS total FROM targets GROUP BY grp HAVING COUNT(*)>1", report)
            Observe("SELECT id,qty,txt,grp AS score FROM targets ORDER BY score", report)
            Observe("SELECT id,qty FROM targets ORDER BY grp DESC", report)
            Observe("SELECT TOP 7 id,grp FROM targets ORDER BY grp,id", report)
            Observe("SELECT TOP 1 id,grp FROM targets ORDER BY grp DESC", report)
            Observe("SELECT TOP 5 id,qty FROM targets ORDER BY qty DESC,id", report)
            Observe("SELECT TOP 1000 id FROM targets ORDER BY id DESC", report)
            Observe("SELECT TOP 3 grp,COUNT(*) AS cnt FROM targets GROUP BY grp ORDER BY cnt DESC,grp", report)
            Observe("SELECT TOP 4 t.id,l.delta FROM targets t JOIN lookups l ON t.grp=l.keyid ORDER BY l.delta,t.id", report)
            Observe("SELECT TOP 2 id FROM targets WHERE id<0 ORDER BY id", report)
            Observe("SELECT TOP 20 PERCENT grp FROM targets ORDER BY grp", report)
            Observe("SELECT t.id,l.delta FROM targets t LEFT JOIN lookups l ON t.grp=l.keyid WHERE t.id<10", report)
            Observe("SELECT t.id FROM targets t WHERE EXISTS (SELECT keyid FROM lookups l WHERE l.keyid=t.grp)", report)
            Observe("SELECT id FROM targets WHERE grp IN (SELECT keyid FROM lookups WHERE delta>5)", report)
            Observe("SELECT id FROM targets WHERE grp=1 OR SqlParityProbe(id)=3", report)
            Observe("SELECT t.grp,AVG(t.qty) AS mean,AVG(t.qty)*2 AS doubled FROM targets t GROUP BY grp ORDER BY mean,1", report)
            Observe("SELECT t.id, (SELECT AVG(l.delta) FROM lookups l WHERE l.keyid=t.grp)*2 AS mean FROM targets t WHERE t.id<=5 ORDER BY 1", report)
            Observe("SELECT id, IIF(qty IS NULL,0,CAST(qty AS I NOT NULL)) AS restored FROM targets WHERE txt LIKE 'A%' ORDER BY id", report)
            Observe("SELECT id FROM targets WHERE CAST(qty AS I NOT NULL)>0", report, 2159u)
            RETURN

        PRIVATE STATIC METHOD WriteCases(seed AS INT, report AS List<STRING>) AS VOID
            VAR transactional := seed % 3 != 0
            VAR shared := seed <= 2
            VAR pathName := Path.Combine(SetDefault(), "targets.dbf")
            IF shared
                DbCloseArea()
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", pathName, "targets", TRUE, FALSE))
                OrdSetFocus(0)
            ENDIF
            IF transactional
                XunitAssert.True(MakeTransactable())
                BEGIN TRANSACTION
                UPDATE targets SET grp=2, note="changed" WHERE id=1
                INSERT INTO targets VALUES (49, 3, 10, "AB", "added")
                DELETE FROM targets WHERE id=2
                IF shared
                    CheckOverlay(pathName, report)
                ENDIF
                BEGIN TRANSACTION
            ENDIF
            VAR startRecord := (INT)RecNo()
            VAR lastGroupRow := startRecord
            FOR VAR row := (INT)RecCount() DOWNTO 1
                DbGoTo(row)
                IF (INT)FieldGet(2) == 2
                    lastGroupRow := row
                    EXIT
                ENDIF
            NEXT
            DbGoTo(startRecord)
            Observe("UPDATE targets SET grp=grp+1 WHERE grp=2 AND qty IS NOT NULL", report, 0u, lastGroupRow)
            Observe("UPDATE targets SET qty=IIF(qty IS NULL,0,CAST(qty AS I NOT NULL)) WHERE id=7", report, 0u, 7)
            Observe("UPDATE targets SET qty=lookups.delta FROM lookups WHERE targets.grp=lookups.keyid", report)
            Observe("UPDATE targets SET id=100 WHERE id IN (3,4)", report, 1884u)
            XunitAssert.Equal(IIF(transactional, 2, 0), TxnLevel())
            XunitAssert.Equal(4, (INT)RecNo())
            DbGoTo(3)
            XunitAssert.Equal(100, (INT)FieldGet(1))
            report:Add(Snapshot(TRUE))
            Observe("DELETE FROM targets WHERE grp IN (SELECT keyid FROM lookups WHERE delta<3)", report)
            Observe("DELETE FROM targets WHERE grp=999", report)
            CheckTable(report)
            IF transactional
                IF seed % 5 == 0
                    ROLLBACK
                ELSE
                    END TRANSACTION
                ENDIF
                CheckTable(report)
                IF seed % 2 == 0
                    END TRANSACTION
                ELSE
                    ROLLBACK
                ENDIF
            ENDIF
            DbCloseArea()
            XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "targets.dbf"), "targets", FALSE, FALSE))
            CheckTable(report)
            RETURN

        PRIVATE STATIC METHOD CheckOverlay(pathName AS STRING, report AS List<STRING>) AS VOID
            XunitAssert.True(DbUseArea(TRUE, "DBFVFP", pathName, "mirror", TRUE, TRUE))
            TRY
                XunitAssert.Equal(49, (INT)RecCount())
                DbGoTo(1)
                XunitAssert.Equal("changed", (STRING)FieldGet(5))
                report:Add(Snapshot(TRUE))
            FINALLY
                DbCloseArea()
                DbSelectArea("targets")
            END TRY
            VAR original := RuntimeState.SetDataSession(DataSession{"SQL observer"})
            TRY
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", pathName, "observer", TRUE, TRUE))
                TRY
                    XunitAssert.Equal(48, (INT)RecCount())
                    DbGoTo(1)
                    XunitAssert.Equal("memo1", (STRING)FieldGet(5))
                    XunitAssert.False(Seek(49, "observer", "id"))
                    report:Add(Snapshot(TRUE))
                FINALLY
                    DbCloseArea()
                END TRY
            FINALLY
                RuntimeState.SetDataSession(original)
            END TRY
            RETURN

        PRIVATE STATIC METHOD CheckTable(report AS List<STRING>) AS VOID
            DbSelectArea("targets")
            report:Add(Snapshot(TRUE))
            VAR deletedState := SetDeleted()
            SetDeleted(FALSE)
            TRY
                FOREACH VAR tag IN <STRING>{"id","bygrp","bytxt"}
                    OrdSetFocus(tag)
                    DbGoTop()
                    VAR entries := List<INT>{}
                    DO WHILE !Eof()
                        entries:Add((INT)RecNo())
                        XunitAssert.True(entries:Count <= (INT)RecCount())
                        DbSkip()
                    ENDDO
                    report:Add(tag + String.Join(",", entries))
                NEXT
            FINALLY
                SetDeleted(deletedState)
            END TRY
            RETURN
    END CLASS
END NAMESPACE

FUNCTION SqlParityProbe(id AS INT) AS INT
    XSharp.EmbeddedSQL.Tests.DifferentialTests.Calls:Add(id)
    RETURN id

FUNCTION SqlTopSortProbe(id AS INT) AS INT
    IF id == 5
        THROW Error{"Sort error on row 5"}
    ENDIF
    RETURN id
