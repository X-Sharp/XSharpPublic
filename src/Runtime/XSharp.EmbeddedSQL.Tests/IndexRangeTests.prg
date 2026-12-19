USING System
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS IndexRangeTests
        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR savedOptimize := RuntimeState.Optimize
                VAR savedDeleted := SetDeleted()
                TRY
                    SET OPTIMIZE ON
                    SET DELETED OFF
                    CREATE CURSOR range_rows (Id I, Score I NULL, Extra I)
                    INSERT INTO range_rows VALUES (1, -3, 1)
                    INSERT INTO range_rows VALUES (2, .NULL., 1)
                    INSERT INTO range_rows VALUES (3, 5, 0)
                    INSERT INTO range_rows VALUES (4, 5, 1)
                    INSERT INTO range_rows VALUES (5, 2, 1)
                    INSERT INTO range_rows VALUES (6, 0, 1)
                    INSERT INTO range_rows VALUES (7, 2, 1)
                    INSERT INTO range_rows VALUES (8, 9, 0)
                    INDEX ON Id TAG byid
                    INDEX ON Score TAG byscore
                    OrdSetFocus(0)
                    DbGoTo(5)
                    work()
                FINALLY
                    RuntimeState.Optimize := savedOptimize
                    SetDeleted(savedDeleted)
                END TRY
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, counter AS STRING, eligible := TRUE AS LOGIC) AS VOID
            VAR plans := SqlOptimizationCount(counter)
            VAR position := i"{RecNo()}:{Bof()}:{Eof()}:{Found()}:{OrdName()}"
            __SqlSelect(sql + " INTO CURSOR range_result")
            Check.Equal((INT)expected:Count, (INT)_TALLY)
            VerifyTable((DWORD)expected:Count, sql, TRUE, expected)
            DbSelectArea("range_rows")
            Check.Equal(position, i"{RecNo()}:{Bof()}:{Eof()}:{Found()}:{OrdName()}")
            VAR enabled := eligible .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.Equal(IIF(enabled, 1, 0), SqlOptimizationCount(counter) - plans)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD OrderedRanges(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                Verify("SELECT MAX(Id) FROM range_rows WHERE Id <= 5", {{5}}, "IndexRangeMinMaxPlans")
                FOREACH VAR isDesc IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byscore",, isDesc)
                    OrdSetFocus(0)
                    DbGoTo(5)
                    VAR visited := SqlOptimizationCount("IndexOrderedTopRows")
                    VAR scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
                    Verify("SELECT TOP 1 s.Id FROM range_rows s WHERE 1 < s.Score AND s.Score < 9 ORDER BY s.Score DESC", ;
                        {{3}, {4}}, "IndexRangeOrderPlans")
                    Check.Equal(IIF(disabled, 0, 3), SqlOptimizationCount("IndexOrderedTopRows") - visited)
                    Verify("SELECT Id FROM range_rows WHERE Score > 2 AND 5 >= Score ORDER BY Score", ;
                        {{3}, {4}}, "IndexRangeOrderPlans")
                    Verify("SELECT Score, Id FROM range_rows WHERE Score BETWEEN 0 AND 5 ORDER BY 1", ;
                        {{0,6}, {2,5}, {2,7}, {5,3}, {5,4}}, "IndexRangeOrderPlans")
                    Verify("SELECT Id FROM range_rows WHERE Score = 2 ORDER BY Score DESC", {{5}, {7}}, "IndexRangeOrderPlans")
                    DbGoTop()
                    DbSkip(-1)
                    Verify("SELECT Id FROM range_rows WHERE Score < 2 ORDER BY Score", {{1}, {6}}, "IndexRangeOrderPlans")
                    Check.Equal(scanned, QueryOptimizerDiagnostic("IndexRangeEntriesScanned"))
                NEXT
                Verify("SELECT Id FROM range_rows WHERE Score > 5 AND Score <= 5 ORDER BY Score", {}, "IndexRangeOrderPlans")
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD RangeExtrema(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                FOREACH VAR isDesc IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byscore",, isDesc)
                    OrdSetFocus(0)
                    DbGoTo(0)
                    Verify("SELECT MAX(Score), MIN(Score) FROM range_rows WHERE -4 < Score AND Score < 5", ;
                        {{2,-3}}, "IndexRangeMinMaxPlans")
                    Verify("SELECT MIN(Score), MAX(Score) FROM range_rows WHERE Score BETWEEN 2 AND 2", ;
                        {{2,2}}, "IndexRangeMinMaxPlans")
                    Verify("SELECT MIN(Score) FROM range_rows WHERE Score > 2 AND Score >= 1", {{5}}, "IndexRangeMinMaxPlans")
                    Verify("SELECT (SELECT MAX(Score) FROM range_rows WHERE Score <= 3) AS Hi FROM range_rows s WHERE s.Id = 2", ;
                        {{2}}, "IndexRangeMinMaxPlans")
                NEXT
                Verify("SELECT MIN(Score), MAX(Score) FROM range_rows WHERE Score BETWEEN 5 AND 2", ;
                    {{NULL,NULL}}, "IndexRangeMinMaxPlans")
                Verify("SELECT MAX(Score) FROM range_rows WHERE Score < -3", {{NULL}}, "IndexRangeMinMaxPlans")
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DeletedBoundaries(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                DbGoTo(3)
                DbDelete()
                DbGoTo(8)
                DbDelete()
                DbGoTo(5)
                Verify("SELECT TOP 1 Id FROM range_rows WHERE Score <= 9 ORDER BY Score DESC", {{8}}, "IndexRangeOrderPlans")
                SET DELETED ON
                FOREACH VAR isDesc IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byscore",, isDesc)
                    OrdSetFocus(0)
                    Verify("SELECT TOP 1 Id FROM range_rows WHERE Score <= 9 ORDER BY Score DESC", {{4}}, "IndexRangeOrderPlans")
                    Verify("SELECT Id FROM range_rows WHERE Score >= 5 ORDER BY Score", {{4}}, "IndexRangeOrderPlans")
                    Verify("SELECT MIN(Score), MAX(Score) FROM range_rows WHERE Score BETWEEN 5 AND 9", ;
                        {{5,5}}, "IndexRangeMinMaxPlans")
                NEXT
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD BitmapMembership(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                // Exactly six of eight matches. Both extrema lie outside this bitmap.
                Verify("SELECT Id FROM range_rows WHERE Id BETWEEN 2 AND 7 ORDER BY Score", ;
                    {{2}, {6}, {5}, {7}, {3}, {4}}, "BitmapIndexOrderPlans")
                Verify("SELECT TOP 1 Id FROM range_rows WHERE Id BETWEEN 2 AND 7 ORDER BY Score DESC", ;
                    {{3}, {4}}, "BitmapIndexOrderPlans")
                Verify("SELECT TOP 4 Id FROM range_rows WHERE Id <= 6 ORDER BY Score", ;
                    {{2}, {1}, {6}, {5}}, "BitmapIndexOrderPlans")
                Verify("SELECT MIN(Score), MAX(Score) FROM range_rows WHERE Id BETWEEN 2 AND 7", ;
                    {{0,5}}, "BitmapIndexMinMaxPlans")
                Verify("SELECT (SELECT MAX(Score) FROM range_rows WHERE Id <= 6) AS Hi FROM range_rows s WHERE s.Id = 2", ;
                    {{5}}, "BitmapIndexMinMaxPlans")
                Verify("SELECT TOP 1 Id FROM range_rows WHERE Id <= 5 ORDER BY Score DESC", ;
                    {{3}, {4}}, "BitmapIndexOrderPlans", FALSE)
                Verify("SELECT MAX(Score) FROM range_rows WHERE Id <= 5", {{5}}, "BitmapIndexMinMaxPlans", FALSE)
                DbGoTo(8)
                DbDelete()
                DbGoTo(5)
                SET DELETED ON
                Verify("SELECT TOP 1 Id FROM range_rows WHERE Id >= 2 ORDER BY Score DESC", {{3}, {4}}, "BitmapIndexOrderPlans")
                Verify("SELECT MAX(Score) FROM range_rows WHERE Id >= 2", {{5}}, "BitmapIndexMinMaxPlans")
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD BitmapProbeLimit(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                FOR VAR n := 9 TO 256
                    DbAppend()
                    FieldPut(1, n)
                    FieldPut(2, n)
                NEXT
                DbGoTo(5)
                // The 64th key can satisfy MAX. One more miss on the second endpoint requires a scan.
                Verify("SELECT MAX(Score) FROM range_rows WHERE Id <= 193", {{193}}, "BitmapIndexMinMaxPlans")
                Verify("SELECT MIN(Score), MAX(Score) FROM range_rows WHERE Id <= 192", ;
                    {{-3,192}}, "BitmapIndexMinMaxPlans", FALSE)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD RangeFallbacks(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR failure := Check.ThrowsAny<Error>({ =>
                    SELECT TOP 0 Id FROM range_rows WHERE Id > 0 ORDER BY 2 INTO CURSOR invalid_range
                })
                Check.Contains("TOP value", failure:Message)
                Check.False(Used("invalid_range"))
                Verify("SELECT TOP 1 Id FROM range_rows WHERE Score >= 0 AND Extra = 1 ORDER BY Score DESC", ;
                    {{4}}, "IndexRangeOrderPlans", FALSE)
                Verify("SELECT MAX(Score) FROM range_rows WHERE Id >= 2 AND Extra = 1", {{5}}, "BitmapIndexMinMaxPlans", FALSE)
                Verify("SELECT MAX(Score) FROM range_rows WHERE NOT (Id = 8)", {{5}}, "BitmapIndexMinMaxPlans", FALSE)
                Verify("SELECT TOP 1 Id FROM range_rows WHERE Score > 1.5 ORDER BY Score", {{5}, {7}}, "IndexRangeOrderPlans", FALSE)
                Verify("SELECT MAX(Extra) FROM range_rows WHERE Extra >= 0", {{1}}, "IndexRangeMinMaxPlans", FALSE)
                Verify("SELECT TOP 1 Id FROM range_rows WHERE Extra >= 0 ORDER BY Extra", {{3}, {8}}, "IndexRangeOrderPlans", FALSE)
                OrdSetFocus("byid")
                Verify("SELECT MIN(Score) FROM range_rows WHERE Score >= 1", {{2}}, "IndexRangeMinMaxPlans", FALSE)
                OrdSetFocus(0)
                DbSetFilter("Id < 8")
                Verify("SELECT MAX(Score) FROM range_rows WHERE Score >= 1", {{5}}, "IndexRangeMinMaxPlans", FALSE)
                DbClearFilter()
                SET OPTIMIZE OFF
                Verify("SELECT TOP 1 Id FROM range_rows WHERE Score >= 1 ORDER BY Score", {{5}, {7}}, "IndexRangeOrderPlans", FALSE)
                Verify("SELECT MIN(Score) FROM range_rows WHERE Id <= 6", {{-3}}, "BitmapIndexMinMaxPlans", FALSE)
            })
            RETURN
    END CLASS
END NAMESPACE
