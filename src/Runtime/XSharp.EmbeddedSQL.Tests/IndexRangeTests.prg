USING System
USING XSharp.Data.Sql
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS TypedNtx INHERIT XSharp.RDD.DBFNTX
        INTERNAL Seeks AS INT
        INTERNAL FailSeek AS LOGIC

        PUBLIC OVERRIDE METHOD Seek(info AS XSharp.RDD.Support.DbSeekInfo) AS LOGIC
            SELF:Seeks++
            IF SELF:FailSeek
                THROW System.IO.IOException{"Typed seek failure"}
            ENDIF
            RETURN SUPER:Seek(info)
    END CLASS

    PUBLIC CLASS UnregisteredNtx INHERIT TypedNtx
    END CLASS

    PUBLIC CLASS IndexRangeTests
        PRIVATE STATIC METHOD WithNtx(disabled AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR savedOptimize := RuntimeState.Optimize
                VAR savedDeleted := SetDeleted(FALSE)
                TRY
                    SET OPTIMIZE ON
                    Check.True(DbCreate("points.dbf", {{"id","N",8,0},{"seq","N",5,0},{"stamp","D",8,0}}, "DBFNTX", TRUE, "points"))
                    VAR ids := <INT>{5, -2, 5, 9, 1, 0}
                    FOR VAR n := 1 TO ids:Length
                        DbAppend()
                        FieldPut(1, ids[n])
                        FieldPut(2, n)
                        FieldPut(3, SToD("20250601") + ids[n])
                    NEXT
                    DbCommit()
                    Check.True(DbCreateIndex("points.ntx", "id", {|| FieldGet(1)}, FALSE))
                    OrdSetFocus(0)
                    DbGoTo(4)
                    work()
                FINALLY
                    RuntimeState.Optimize := savedOptimize
                    SetDeleted(savedDeleted)
                END TRY
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD VerifyNtx(predicate AS STRING, expected AS System.Collections.Generic.IList<INT>, eligible := TRUE AS LOGIC) AS VOID
            VAR seeks := QueryOptimizerIndexSeekCount()
            VAR position := i"{RecNo()}:{Bof()}:{Eof()}:{Found()}:{OrdName()}"
            __SqlSelect("SELECT seq FROM points WHERE " + predicate + " ORDER BY seq INTO CURSOR matches")
            Check.Equal(expected:Count, (INT)_TALLY)
            FOREACH VAR number IN expected
                Check.Equal(number, (INT)FieldGet(1))
                DbSkip()
            NEXT
            DbCloseArea()
            DbSelectArea("points")
            Check.Equal(position, i"{RecNo()}:{Bof()}:{Eof()}:{Found()}:{OrdName()}")
            Check.Equal(eligible .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), QueryOptimizerIndexSeekCount() > seeks)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD NtxEquality(disabled AS LOGIC) AS VOID
            WithNtx(disabled, { =>
                VerifyNtx("id=5", <INT>{1,3})
                VerifyNtx("id==2", INT[]{0})
                VerifyNtx("id=0", <INT>{6}, FALSE)
                VerifyNtx("id=5.1", INT[]{0}, FALSE)
                VerifyNtx("id=5.0", <INT>{1,3}, FALSE)
                VerifyNtx("seq=2", <INT>{2}, FALSE)
                OrdSetFocus(1)
                Check.True(DbSeek(5))
                VerifyNtx("id=9", <INT>{4})
                OrdScope(0, 5)
                VerifyNtx("id=5", <INT>{1,3}, FALSE)
                Check.Equal(5, (INT)OrdScope(0))
                OrdScope(0, NIL)
                DbGoTo(1)
                DbDelete()
                SetDeleted(TRUE)
                VerifyNtx("id=5", <INT>{3})
                SetDeleted(FALSE)
                DbClearIndex()
                Check.True(DbCreateIndex("dates.ntx", "stamp", {|| FieldGet(3)}, FALSE))
                VerifyNtx("stamp={^2025-06-06}", <INT>{1,3})
                DbClearIndex()
                Check.True(DbCreateIndex("unique.ntx", "id", {|| FieldGet(1)}, TRUE))
                OrdSetFocus(0)
                VerifyNtx("id=5", <INT>{1,3}, FALSE)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD NtxRanges(disabled AS LOGIC) AS VOID
            WithNtx(disabled, { =>
                VerifyNtx("id IN (1,5,5,8)", <INT>{1,3,5})
                VerifyNtx("id IN (0,5)", <INT>{1,3,6}, FALSE)
                VerifyNtx("id BETWEEN 1 AND 5", <INT>{1,3,5})
                VerifyNtx("id>1 AND id<9", <INT>{1,3})
                VerifyNtx("id>=5", <INT>{1,3,4})
                VerifyNtx("id>5", <INT>{4})
                VerifyNtx("id<5", <INT>{2,5,6})
                VerifyNtx("id<=5", <INT>{1,2,3,5,6})
                VerifyNtx("id>4", <INT>{1,3,4})
                VerifyNtx("id<2", <INT>{2,5,6})
                VerifyNtx("id<-3", INT[]{0})
                VerifyNtx("id>10", INT[]{0})
                VerifyNtx("id>5.1", <INT>{4}, FALSE)
                VerifyNtx("id<100000000", <INT>{1,2,3,4,5,6}, FALSE)
                VerifyNtx("id>=-2", <INT>{1,2,3,4,5,6})
                DbClearIndex()
                Check.True(DbCreateIndex("dates.ntx", "stamp", {|| FieldGet(3)}, FALSE))
                VerifyNtx("stamp BETWEEN {^2025-06-02} AND {^2025-06-06}", <INT>{1,3,5})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD NtxJoin(disabled AS LOGIC) AS VOID
            WithNtx(disabled, { =>
                CREATE CURSOR wanted (id N(8))
                INSERT INTO wanted VALUES (5)
                INSERT INTO wanted VALUES (7)
                INSERT INTO wanted VALUES (5)
                INSERT INTO wanted VALUES (0)
                VAR joins := SqlOptimizationCount("IndexJoins")
                SELECT p.seq FROM wanted w JOIN points p ON w.id=p.id ORDER BY p.seq INTO CURSOR hits
                VerifyTable(5, "NTX duplicate join", TRUE, {{1},{1},{3},{3},{6}})
                Check.Equal(!disabled, SqlOptimizationCount("IndexJoins") > joins)
                DbSelectArea("points")
                Check.Equal(4, (INT)RecNo())
                Check.Equal(0, (INT)OrdNumber())
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD NtxCustomDriver(disabled AS LOGIC) AS VOID
            SqlRddDrivers.Register(TYPEOF(TypedNtx), SqlRddCapabilities.StableFields | SqlRddCapabilities.TypedSeek)
            WithNtx(disabled, { =>
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                FOREACH VAR driver IN <Type>{TYPEOF(UnregisteredNtx), TYPEOF(TypedNtx)}
                    DbCloseArea()
                    Check.True(CoreDb.UseArea(TRUE, driver, path, "points", FALSE, FALSE))
                    Check.True(DbSetIndex("points.ntx"))
                    OrdSetFocus(0)
                    DbGoTo(2)
                    VAR area := (TypedNtx)RuntimeState.Workareas:CurrentWorkarea
                    VAR enabled := driver == TYPEOF(TypedNtx)
                    VerifyNtx("id=5", <INT>{1,3}, enabled)
                    Check.Equal(enabled .AND. !disabled, area:Seeks > 0)
                    IF enabled .AND. !disabled
                        area:FailSeek := TRUE
                        VAR failure := Check.ThrowsAny<Exception>({ => __SqlSelect("SELECT seq FROM points WHERE id=5 INTO CURSOR broken") })
                        Check.Contains("Typed seek failure", failure:ToString())
                        Check.False(Used("broken"))
                        Check.Equal(2u, area:RecNo)
                        Check.Equal(0, (INT)OrdNumber())
                    ENDIF
                NEXT
            })
            RETURN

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

        INTERNAL STATIC METHOD WithTypedRows(disabled AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR savedOptimize := RuntimeState.Optimize
                VAR savedDelta := RuntimeState.FloatDelta
                VAR savedDeleted := SetDeleted()
                TRY
                    RuntimeState.FloatDelta := 0
                    SET OPTIMIZE ON
                    SET DELETED OFF
                    CREATE CURSOR range_rows (Id I, Qty N(8,2) NULL, DayVal D NULL)
                    INSERT INTO range_rows VALUES (1, 0, STOD(""))
                    INSERT INTO range_rows VALUES (2, 0, STOD(""))
                    INSERT INTO range_rows VALUES (3, .NULL., .NULL.)
                    INSERT INTO range_rows VALUES (4, -2.50, {^2024-02-28})
                    INSERT INTO range_rows VALUES (5, 1.25, {^2024-02-29})
                    INSERT INTO range_rows VALUES (6, 1.25, {^2024-02-29})
                    INSERT INTO range_rows VALUES (7, 1.26, {^2024-03-01})
                    // Field writes normalize the minimum date and negative zero.
                    DifferentialTests.SetRawValue(1, 13, "00010101")
                    DifferentialTests.SetRawValue(2, 5, "   -0.00")
                    INDEX ON Qty TAG byqty
                    INDEX ON DayVal TAG byday
                    OrdSetFocus(0)
                    DbGoTo(3)
                    work()
                FINALLY
                    SetDeleted(savedDeleted)
                    RuntimeState.FloatDelta := savedDelta
                    RuntimeState.Optimize := savedOptimize
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DateAndNumericRanges(disabled AS LOGIC) AS VOID
            WithTypedRows(disabled, { =>
                FOREACH VAR isDesc IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byqty",, isDesc)
                    OrdDescend("byday",, isDesc)
                    OrdSetFocus(0)
                    DbGoTo(3)
                    Verify("SELECT TOP 1 Id FROM range_rows WHERE -2.50 < Qty AND Qty < +1.251 ORDER BY Qty DESC", ;
                        {{5}, {6}}, "IndexRangeOrderPlans")
                    Verify("SELECT Id FROM range_rows WHERE Qty BETWEEN -2.50 AND 1.259 ORDER BY Qty", ;
                        {{4}, {1}, {2}, {5}, {6}}, "IndexRangeOrderPlans")
                    Verify("SELECT MIN(Qty), MAX(Qty) FROM range_rows WHERE Qty >= -2.50 AND Qty < 1.251", ;
                        {{-2.50, 1.25}}, "IndexRangeMinMaxPlans")
                    Verify("SELECT TOP 1 Id FROM range_rows WHERE DayVal = {^2024-02-29} ORDER BY DayVal DESC", ;
                        {{5}, {6}}, "IndexRangeOrderPlans")
                    Verify("SELECT Id FROM range_rows WHERE DayVal < {^2024-02-29} ORDER BY DayVal", ;
                        {{2}, {1}, {4}}, "IndexRangeOrderPlans")
                    Verify("SELECT MIN(DayVal), MAX(DayVal) FROM range_rows WHERE DayVal BETWEEN {^2024-02-28} AND {^2024-02-29}", ;
                        {{{^2024-02-28}, {^2024-02-29}}}, "IndexRangeMinMaxPlans")
                NEXT

                Verify("SELECT MIN(Qty) FROM range_rows WHERE Qty BETWEEN 1.251 AND 1.259", ;
                    {{NULL}}, "IndexRangeMinMaxPlans")
                Verify("SELECT MIN(Qty) FROM range_rows WHERE Qty > -2.50", {{0}}, "IndexRangeMinMaxPlans", FALSE)
                Verify("SELECT MIN(DayVal) FROM range_rows WHERE DayVal < {^2024-02-28}", ;
                    {{STOD("")}}, "IndexRangeMinMaxPlans", FALSE)
                Verify("SELECT Id FROM range_rows WHERE DayVal > {//} ORDER BY DayVal", ;
                    {{4}, {5}, {6}, {7}}, "IndexRangeOrderPlans", FALSE)
                Verify("SELECT Id FROM range_rows WHERE DayVal >= {^2024-02-29 12:00:00} ORDER BY DayVal", ;
                    {{7}}, "IndexRangeOrderPlans", FALSE)
                Verify("SELECT Id FROM range_rows WHERE Qty <= -0.00 ORDER BY Qty", ;
                    {{4}, {1}, {2}}, "IndexRangeOrderPlans", FALSE)
                DbGoTo(5)
                DbDelete()
                DbGoTo(3)
                SET DELETED ON
                Verify("SELECT TOP 1 Id FROM range_rows WHERE DayVal >= {^2024-02-29} ORDER BY DayVal", ;
                    {{6}}, "IndexRangeOrderPlans")
                Verify("SELECT MAX(Qty) FROM range_rows WHERE Qty <= 1.25", {{1.25}}, "IndexRangeMinMaxPlans")
                RuntimeState.FloatDelta := 0.01
                Verify("SELECT Id FROM range_rows WHERE Qty = 1.255 ORDER BY Qty", {{6}, {7}}, "IndexRangeOrderPlans", FALSE)
                Verify("SELECT MIN(Qty) FROM range_rows WHERE Qty = 1.255", {{1.25}}, "IndexRangeMinMaxPlans", FALSE)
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
                Verify("SELECT MAX(Score) FROM range_rows WHERE Score >= 1", {{9}}, "IndexRangeMinMaxPlans", FALSE)
                DbClearFilter()
                SET OPTIMIZE OFF
                Verify("SELECT TOP 1 Id FROM range_rows WHERE Score >= 1 ORDER BY Score", {{5}, {7}}, "IndexRangeOrderPlans", FALSE)
                Verify("SELECT MIN(Score) FROM range_rows WHERE Id <= 6", {{-3}}, "BitmapIndexMinMaxPlans", FALSE)
            })
            RETURN
    END CLASS
END NAMESPACE
