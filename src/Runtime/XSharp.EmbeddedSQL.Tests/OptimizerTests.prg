// OptimizerTests.prg
USING System
USING System.Diagnostics
USING System.Collections.Generic
USING System.Linq
USING System.Text
USING XSharp.Parsers
USING XSharp.RDD.Enums
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.VFP

#include "FoxProSql.xh"

FUNCTION TestQueryOptimizer() AS VOID

    CREATE CURSOR test_optimizer_table ;
        (Id N(5), Name Character(20), Age N(3), City Character(20))

    IF !Used()
        THROW Exception{"Failed: Failed to create optimizer test table"}
    ENDIF


    INSERT INTO test_optimizer_table VALUES (1, "John Doe", 30, "New York")
    INSERT INTO test_optimizer_table VALUES (2, "Jane Smith", 25, "Boston")
    INSERT INTO test_optimizer_table VALUES (3, "Bob Johnson", 35, "New York")
    INSERT INTO test_optimizer_table VALUES (4, "Alice Brown", 30, "Chicago")
    INSERT INTO test_optimizer_table VALUES (5, "Charlie Wilson", 40, "New York")

    // Test simple WHERE clause first

    SELECT * FROM test_optimizer_table WHERE Age > 25
    VerifyTable(4, "Failed: Expected 4 records from simple WHERE", TRUE)

    // Test complex WHERE clause that would benefit from optimization

    SELECT * FROM test_optimizer_table WHERE Age > 25 .AND. City = "New York"
    VerifyTable(3, "Failed: Expected 3 records from complex WHERE", TRUE)

    // Test with index optimization - create an index on Age field

    DbSelectArea("test_optimizer_table")

    // Create an index on the Age field
    LOCAL lIndexCreated AS LOGIC
    lIndexCreated := DbCreateOrder("AgeIdx",, "Age")

    IF !lIndexCreated
        THROW Exception{"Failed: Failed to create index on Age field"}
    ENDIF

    // Set focus to the new index
    OrdSetFocus("AgeIdx")

    // Test SELECT with WHERE clause that can use the index

    SELECT * FROM test_optimizer_table WHERE Age > 25
    VerifyTable(4, "Failed: Expected 4 records from indexed WHERE", TRUE)

    // Test with equality condition on indexed field

    SELECT * FROM test_optimizer_table WHERE Age = 30
    VerifyTable(2, "Failed: Expected 2 records from equality WHERE", TRUE)

    // Test with multiple conditions where one uses index

    SELECT * FROM test_optimizer_table WHERE Age = 30 .AND. City = "New York"
    VerifyTable(1, "Failed: Expected 1 record from indexed multi-condition WHERE", TRUE)

    // Clear the index and test without optimization for comparison

    DbSetIndex(NULL)

    SELECT * FROM test_optimizer_table WHERE Age > 25
    VerifyTable(4, "Failed: Expected 4 records from simple WHERE (no index)", TRUE)

    USE IN test_optimizer_table

    RETURN

FUNCTION VerifyIndexEqualitySeek(previous AS INT, expected AS LOGIC) AS VOID
    IF (QueryOptimizerIndexSeekCount() > previous) != expected
        THROW Exception{"Indexed equality seek activation did not match expectation; seeks=" + ;
            previous:ToString() + "->" + QueryOptimizerIndexSeekCount():ToString()}
    ENDIF
    RETURN

FUNCTION TestCountStarPlans() AS VOID
    VAR savedOptimize := RuntimeState.Optimize
    VAR savedDeleted := SetDeleted()
    TRY
        SET OPTIMIZE ON
        SET DELETED OFF
        CREATE CURSOR count_src (Id I, Grp I, Qty I NULL)
        VAR records := SqlOptimizationCount("RecordCountPlans")
        SELECT COUNT(*) AS Total FROM count_src INTO CURSOR count_res
        VerifySqlOptimization("RecordCountPlans", records)
        Xunit.Assert.Equal(1, (INT)_TALLY)
        VerifySchemaColumn(DbStruct(), 1, "N", 10, 0, FALSE)
        VerifyTable(1, "Empty COUNT still produces a row", TRUE, {{0}})

        INSERT INTO count_src VALUES (1, 1, 7)
        INSERT INTO count_src VALUES (2, 2, .NULL.)
        INSERT INTO count_src VALUES (3, 1, 2)
        INSERT INTO count_src VALUES (4, 2, 7)
        SELECT count_src
        INDEX ON Grp TAG bygrp
        INDEX ON Qty TAG byqty
        OrdSetFocus(0)
        DbGoTo(3)
        DbDelete()
        records := SqlOptimizationCount("RecordCountPlans")
        SELECT CNT(*) FROM count_src INTO CURSOR count_res
        VerifySqlOptimization("RecordCountPlans", records)
        VerifyTable(1, "CNT includes deleted records when visible", TRUE, {{4}})
        VAR bitmaps := SqlOptimizationCount("BitmapCountPlans")
        SELECT COUNT(*) FROM count_src s WHERE s.Grp = 1 INTO CURSOR count_res
        VerifyTable(1, "Exact equality includes duplicate and deleted keys", TRUE, {{2}})
        SELECT COUNT(*) FROM count_src WHERE Grp = 99 INTO CURSOR count_res
        VerifyTable(1, "No matching keys", TRUE, {{0}})
        SELECT COUNT(*) FROM count_src WHERE Grp > 0 INTO CURSOR count_res
        VerifyTable(1, "All keys match", TRUE, {{4}})
        SELECT COUNT(*) FROM count_src WHERE Qty IS NULL INTO CURSOR count_res
        VerifyTable(1, "Indexed NULL", TRUE, {{1}})
        SELECT COUNT(*) FROM count_src WHERE NOT (Grp = 1) INTO CURSOR count_res
        VerifyTable(1, "Exact nonnullable complement", TRUE, {{2}})
        Xunit.Assert.Equal(IIF(EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), 5, 0), ;
            SqlOptimizationCount("BitmapCountPlans") - bitmaps)
        SELECT count_src
        Xunit.Assert.Equal(3, (INT)RecNo())
        Xunit.Assert.Equal(0, (INT)IndexOrd())

        records := SqlOptimizationCount("RecordCountPlans")
        bitmaps := SqlOptimizationCount("BitmapCountPlans")
        SELECT (SELECT COUNT(*) FROM count_src) AS Total, (SELECT COUNT(*) FROM count_src WHERE Grp = 2) AS Hits ;
            FROM count_src o WHERE o.Id = 1 INTO CURSOR count_res
        VerifySqlOptimization("RecordCountPlans", records)
        VerifySqlOptimization("BitmapCountPlans", bitmaps)
        VerifyTable(1, "Uncorrelated scalar counts", TRUE, {{4, 2}})

        records := SqlOptimizationCount("RecordCountPlans")
        bitmaps := SqlOptimizationCount("BitmapCountPlans")
        SELECT COUNT(Qty), COUNT(DISTINCT Qty), COUNT(*) FROM count_src INTO CURSOR count_res
        VerifyTable(1, "Mixed counts skip NULLs only for fields", TRUE, {{3, 2, 4}})
        SELECT COUNT(*) FROM count_src GROUP BY Grp INTO CURSOR count_res
        VerifyTable(2, "Grouped COUNT", TRUE, {{2}, {2}})
        SELECT COUNT(*) FROM count_src HAVING COUNT(*) > 4 INTO CURSOR count_res
        VerifyTable(0, "HAVING suppresses the aggregate row", TRUE)
        SELECT COUNT(*) FROM count_src WHERE Grp = 1 AND Id > 1 INTO CURSOR count_res
        VerifyTable(1, "Partial bitmap still requires a residual check", TRUE, {{1}})
        SELECT COUNT(*) FROM count_src WHERE NOT (Qty = 7) INTO CURSOR count_res
        VerifyTable(1, "Negating a nullable key still excludes UNKNOWN", TRUE, {{1}})
        SELECT COUNT(*) FROM count_src WHERE Grp = 1 OR Id = 2 INTO CURSOR count_res
        VerifyTable(1, "Indexed OR includes residual matches", TRUE, {{3}})
        SqlExpressionEvaluationCount := 0
        SELECT COUNT(*) FROM count_src WHERE CountSqlExpression(Id) > 1 INTO CURSOR count_res
        Xunit.Assert.Equal(4, SqlExpressionEvaluationCount)
        VerifyTable(1, "Volatile COUNT predicate", TRUE, {{3}})
        SET DELETED ON
        SELECT COUNT(*) FROM count_src INTO CURSOR count_res
        VerifyTable(1, "Hidden deleted record", TRUE, {{3}})
        SELECT COUNT(*) FROM count_src WHERE Grp = 1 INTO CURSOR count_res
        VerifyTable(1, "Hidden deleted index entry", TRUE, {{1}})
        SET DELETED OFF
        SELECT count_src
        DbSetFilter("Id = 4")
        SELECT COUNT(*) FROM count_src INTO CURSOR count_res
        VerifyTable(1, "Filtered count", TRUE, {{1}})
        SELECT count_src
        DbClearFilter()
        OrdSetFocus("bygrp")
        OrdScope(0, 2)
        SELECT COUNT(*) FROM count_src INTO CURSOR count_res
        VerifyTable(1, "Scoped count", TRUE, {{2}})
        SELECT count_src
        OrdScope(0, NIL)
        OrdSetFocus(0)
        SET OPTIMIZE OFF
        SELECT COUNT(*) FROM count_src INTO CURSOR count_res
        VerifyTable(1, "SET OPTIMIZE OFF counts all rows", TRUE, {{4}})
        SELECT COUNT(*) FROM count_src WHERE Grp = 1 INTO CURSOR count_res
        VerifyTable(1, "SET OPTIMIZE OFF", TRUE, {{2}})
        Xunit.Assert.Equal(records, SqlOptimizationCount("RecordCountPlans"))
        Xunit.Assert.Equal(bitmaps, SqlOptimizationCount("BitmapCountPlans"))
    FINALLY
        RuntimeState.Optimize := savedOptimize
        SetDeleted(savedDeleted)
    END TRY
    RETURN

FUNCTION TestIndexMinMax() AS VOID
    VAR savedOptimize := RuntimeState.Optimize
    VAR savedDeleted := SetDeleted()
    VAR savedDelta := RuntimeState.FloatDelta
    TRY
        SET OPTIMIZE ON
        SET DELETED OFF
        CREATE CURSOR edge_src (Id I NULL, DayVal D NULL, Qty N(8,2) NULL, Label C(1))
        INDEX ON Id TAG byid DESCENDING
        OrdSetFocus(0)
        SELECT MIN(Id), MAX(Id) FROM edge_src INTO CURSOR edge_res
        VerifyTable(1, "Empty extrema", TRUE, {{NULL, NULL}})
        INSERT INTO edge_src VALUES (.NULL., .NULL., .NULL., "X")
        SELECT MIN(Id), MAX(Id) FROM edge_src INTO CURSOR edge_res
        VerifyTable(1, "All keys NULL", TRUE, {{NULL, NULL}})

        INSERT INTO edge_src VALUES (5, {^2024-01-02}, 3.25, "B")
        INSERT INTO edge_src VALUES (-4, {^2024-01-03}, 1.25, "C")
        INSERT INTO edge_src VALUES (9, {^2024-01-01}, 7.50, "A")
        INSERT INTO edge_src VALUES (5, {^2024-01-04}, 3.25, "D")
        SELECT edge_src
        INDEX ON Label TAG bylabel
        INDEX ON DayVal TAG partday FOR Label = "A"
        OrdSetFocus(0)
        VAR plans := SqlOptimizationCount("IndexMinMaxPlans")
        SELECT MIN(Label) FROM edge_src INTO CURSOR edge_res
        VerifyTable(1, "Character tag", TRUE, {{"A"}})
        SELECT MAX(DayVal) FROM edge_src INTO CURSOR edge_res
        VerifyTable(1, "Conditional tag omits the maximum", TRUE, {{{^2024-01-04}}})
        SELECT MIN(Qty) FROM edge_src INTO CURSOR edge_res
        VerifyTable(1, "No matching tag", TRUE, {{1.25}})
        Xunit.Assert.Equal(plans, SqlOptimizationCount("IndexMinMaxPlans"))

        SELECT edge_src
        INDEX ON DayVal TAG byday
        INDEX ON Qty TAG byqty
        OrdSetFocus("byid")
        DbGoTo(3)
        DbDelete()
        SET DELETED ON
        plans := SqlOptimizationCount("IndexMinMaxPlans")
        SELECT MAX(s.Id), MIN(s.Id) FROM edge_src s INTO CURSOR edge_res
        VerifySqlOptimization("IndexMinMaxPlans", plans)
        Xunit.Assert.Equal(1, (INT)_TALLY)
        VerifySchemaColumn(DbStruct(), 2, "I", 4, 0, TRUE)
        VerifyTable(1, "Descending extrema skip NULL and deleted keys", TRUE, {{9, 5}})
        SELECT edge_src
        Xunit.Assert.Equal(3, (INT)RecNo())
        Xunit.Assert.True(String.Equals(OrdName(), "byid", StringComparison.OrdinalIgnoreCase))
        OrdSetFocus(0)
        SET DELETED OFF
        DbGoTop()
        DbSkip(-1)
        plans := SqlOptimizationCount("IndexMinMaxPlans")
        SELECT MIN(Qty), MAX(Qty) FROM edge_src INTO CURSOR edge_res
        VerifySqlOptimization("IndexMinMaxPlans", plans)
        VerifyTable(1, "Numeric endpoints include visible deleted rows", TRUE, {{1.25, 7.50}})
        SELECT edge_src
        Xunit.Assert.True(Bof())
        DbGoTo(0)
        plans := SqlOptimizationCount("IndexMinMaxPlans")
        SELECT MAX(DayVal) FROM edge_src INTO CURSOR edge_res
        VerifySqlOptimization("IndexMinMaxPlans", plans)
        VerifyTable(1, "Date endpoint", TRUE, {{{^2024-01-04}}})
        SELECT edge_src
        Xunit.Assert.True(Eof())
        DbGoTo(3)
        plans := SqlOptimizationCount("IndexMinMaxPlans")
        SELECT (SELECT MIN(Id) FROM edge_src) AS LowKey FROM edge_src s WHERE s.Id = 9 INTO CURSOR edge_res
        VerifySqlOptimization("IndexMinMaxPlans", plans)
        VerifyTable(1, "Uncorrelated scalar minimum", TRUE, {{-4}})
        SELECT edge_src
        Xunit.Assert.Equal(0, (INT)IndexOrd())
        Xunit.Assert.Equal(3, (INT)RecNo())

        VAR rangePlans := SqlOptimizationCount("IndexRangeMinMaxPlans")
        SELECT MAX(Id) FROM edge_src WHERE Id < 9 INTO CURSOR edge_res
        VerifySqlOptimization("IndexRangeMinMaxPlans", rangePlans)
        VerifyTable(1, "Filtered extrema", TRUE, {{5}})
        plans := SqlOptimizationCount("IndexMinMaxPlans")
        SELECT MIN(Id), MAX(Qty) FROM edge_src INTO CURSOR edge_res
        VerifySqlOptimization("IndexMinMaxPlans", plans)
        VerifyTable(1, "Mixed keys", TRUE, {{-4, 7.50}})
        plans := SqlOptimizationCount("IndexMinMaxPlans")
        SELECT MIN(Id + 1) FROM edge_src INTO CURSOR edge_res
        VerifyTable(1, "Computed minimum", TRUE, {{-3}})
        SELECT edge_src
        OrdSetFocus("byqty")
        SELECT MIN(Id) FROM edge_src INTO CURSOR edge_res
        VerifyTable(1, "Different active tag", TRUE, {{-4}})
        SELECT edge_src
        OrdSetFocus(0)
        DbSetFilter("Label <> 'A'")
        SELECT MAX(Id) FROM edge_src INTO CURSOR edge_res
        VerifyTable(1, "Active filter", TRUE, {{5}})
        SELECT edge_src
        DbClearFilter()
        RuntimeState.FloatDelta := 0.01
        SELECT MAX(Qty) FROM edge_src INTO CURSOR edge_res
        VerifyTable(1, "Nonzero FLOATDELTA", TRUE, {{7.50}})
        RuntimeState.FloatDelta := 0
        INSERT INTO edge_src VALUES (4, SToD(""), 0, "E")
        SELECT MAX(Qty), MIN(Qty) FROM edge_src INTO CURSOR edge_res
        VerifyTable(1, "Second endpoint needs a scan at zero", TRUE, {{7.50, 0}})
        SELECT MIN(DayVal) FROM edge_src INTO CURSOR edge_res
        VerifyTable(1, "Empty date boundary", TRUE, {{SToD("")}})
        SET OPTIMIZE OFF
        SELECT MIN(Id) FROM edge_src INTO CURSOR edge_res
        VerifyTable(1, "SET OPTIMIZE OFF", TRUE, {{-4}})
        Xunit.Assert.Equal(plans, SqlOptimizationCount("IndexMinMaxPlans"))

        SET OPTIMIZE ON
        DELETE FROM edge_src
        SET DELETED ON
        SELECT MIN(Id), MAX(Id) FROM edge_src INTO CURSOR edge_res
        VerifySqlOptimization("IndexMinMaxPlans", plans)
        VerifyTable(1, "All records hidden by SET DELETED", TRUE, {{NULL, NULL}})
    FINALLY
        RuntimeState.FloatDelta := savedDelta
        RuntimeState.Optimize := savedOptimize
        SetDeleted(savedDeleted)
    END TRY
    RETURN

FUNCTION TestIndexedEqualityOptimizer() AS VOID
    LOCAL optimizationsEnabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled() AS LOGIC
    CREATE CURSOR indexed_equality_table (Id I, Age I, Label C(10))
    TRY
        INSERT INTO indexed_equality_table VALUES (1, 30, "Alpha")
        INSERT INTO indexed_equality_table VALUES (2, 25, "Beta")
        INSERT INTO indexed_equality_table VALUES (3, 40, "Gamma")
        INSERT INTO indexed_equality_table VALUES (4, 30, "Alpha")
        INSERT INTO indexed_equality_table VALUES (5, 20, "Delta")
        INSERT INTO indexed_equality_table VALUES (6, 30, "Alpha")

        DbSelectArea("indexed_equality_table")
        IF !DbCreateOrder("AgeOrder",, "Age") .OR. !DbCreateOrder("IdOrder",, "Id") .OR. ;
           !DbCreateOrder("LabelOrder",, "Label")
            THROW Exception{"Could not create indexed equality test orders"}
        ENDIF
        OrdSetFocus("AgeOrder")

        // Exercise the candidate bitmap directly with a filter and a non-top
        // record position. Candidate generation must match the scan fallback
        // and include all predicate matches, then restore the caller's state.
        IF optimizationsEnabled
            DbSetFilter("Id > 1")
            DbGoto(3)
            LOCAL savedRecord := (LONG)RecNo() AS LONG
            LOCAL savedOrder := (LONG)DbOrderInfo(DBOI_NUMBER) AS LONG
            LOCAL savedFilter := (STRING)DbInfo(DBI_DBFILTER) AS STRING
            LOCAL aliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING,STRING>
            aliases["indexed_equality_table"] := "indexed_equality_table"
            LOCAL previousSeeks := QueryOptimizerIndexSeekCount() AS INT
            VAR candidates := QueryOptimizer.OptimizeQuery( ;
                ParseSqlExpressionForTest("indexed_equality_table.Age = 30"), 6, aliases)
            VerifyIndexEqualitySeek(previousSeeks, TRUE)
            IF candidates:GetMatchState(1) != RecordBitmap.RecordMatchState.Match .OR. ;
               candidates:GetMatchState(4) != RecordBitmap.RecordMatchState.Match .OR. ;
               candidates:GetMatchState(6) != RecordBitmap.RecordMatchState.Match .OR. ;
               candidates:CountMatches() != 3
                THROW Exception{"Indexed equality bitmap omitted duplicate physical rows"}
            ENDIF
            IF RecNo() != savedRecord .OR. (LONG)DbOrderInfo(DBOI_NUMBER) != savedOrder .OR. ;
               !String.Equals((STRING)DbInfo(DBI_DBFILTER), savedFilter, StringComparison.OrdinalIgnoreCase)
                THROW Exception{"Indexed equality candidate construction changed work-area state"}
            ENDIF
            DbSetFilter(NULL)

            // Candidate bits from different key orders must address the same
            // physical rows before bitmap operations combine them.
            VAR ageCandidates := QueryOptimizer.OptimizeQuery( ;
                ParseSqlExpressionForTest("indexed_equality_table.Age <= 30"), 6, aliases)
            OrdSetFocus("LabelOrder")
            VAR labelCandidates := QueryOptimizer.OptimizeQuery( ;
                ParseSqlExpressionForTest("indexed_equality_table.Label = 'Beta'"), 6, aliases)
            ageCandidates:And(labelCandidates)
            IF ageCandidates:CountMatches() != 1 .OR. ;
               ageCandidates:GetMatchState(2) != RecordBitmap.RecordMatchState.Match
                THROW Exception{"Bitmaps from different indexes did not combine by physical record number"}
            ENDIF
            OrdSetFocus("AgeOrder")
        ENDIF

        LOCAL before := QueryOptimizerIndexSeekCount() AS INT
        SELECT Id FROM indexed_equality_table WHERE Age = 30 INTO CURSOR IndexedEqualityResult
        VerifyTable(3, "Indexed equality must return all duplicate key rows", TRUE, {{1}, {4}, {6}})
        VerifyIndexEqualitySeek(before, optimizationsEnabled)

        LOCAL invariantBefore := QueryOptimizerIndexSeekCount() AS INT
        SELECT Id FROM indexed_equality_table WHERE Age = 10 + 20 INTO CURSOR InvariantEqualityResult
        VerifyTable(3, "Literal arithmetic should retain indexed equality candidates", TRUE, {{1}, {4}, {6}})
        VerifyIndexEqualitySeek(invariantBefore, optimizationsEnabled)

        DbSelectArea("indexed_equality_table")
        OrdSetFocus("LabelOrder")
        before := QueryOptimizerIndexSeekCount()
        SELECT Id FROM indexed_equality_table WHERE Label = 'Alpha' INTO CURSOR IndexedCharacterResult
        VerifyTable(3, "Character indexed equality must return duplicate key rows", TRUE, {{1}, {4}, {6}})
        VerifyIndexEqualitySeek(before, optimizationsEnabled)

        // Rushmore multi-tag discovery: with IdOrder active, an Age predicate
        // discovers and uses AgeOrder, then restores IdOrder afterward.
        DbSelectArea("indexed_equality_table")
        OrdSetFocus("IdOrder")
        LOCAL activeOrderBefore := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) AS LONG
        before := QueryOptimizerIndexSeekCount()
        SELECT Id FROM indexed_equality_table WHERE Age = 30 INTO CURSOR MismatchedOrderResult
        VerifyTable(3, "Multi-tag discovery must preserve equality results", TRUE, {{1}, {4}, {6}})
        VerifyIndexEqualitySeek(before, optimizationsEnabled)
        DbSelectArea("indexed_equality_table")
        IF (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != activeOrderBefore
            THROW Exception{"Multi-tag discovery must restore the caller's active order"}
        ENDIF

        // Range membership follows index key order; bitmap bits still use
        // physical record numbers so other index predicates can combine.
        DbSelectArea("indexed_equality_table")
        OrdSetFocus("AgeOrder")
        before := QueryOptimizerIndexSeekCount()
        SELECT Id FROM indexed_equality_table WHERE Age > 25 INTO CURSOR RangeFallbackResult
        VerifyTable(4, "Range fallback must preserve matches", TRUE)
        VerifyIndexEqualitySeek(before, optimizationsEnabled)

        before := QueryOptimizerIndexSeekCount()
        SELECT Id FROM indexed_equality_table WHERE 25 < Age INTO CURSOR ConstantLeftRangeResult
        VerifyTable(4, "Constant-left range must reverse its comparison", TRUE)
        VerifyIndexEqualitySeek(before, optimizationsEnabled)

        before := QueryOptimizerIndexSeekCount()
        SELECT Id FROM indexed_equality_table WHERE Age < 30 INTO CURSOR LessThanRangeResult
        VerifyTable(2, "Less-than range must stop before the boundary", TRUE)
        VerifyIndexEqualitySeek(before, optimizationsEnabled)

        before := QueryOptimizerIndexSeekCount()
        SELECT Id FROM indexed_equality_table WHERE Age <= 30 INTO CURSOR InclusiveRangeResult
        VerifyTable(5, "Inclusive range must include all duplicates", TRUE)
        VerifyIndexEqualitySeek(before, optimizationsEnabled)

        before := QueryOptimizerIndexSeekCount()
        SELECT Id FROM indexed_equality_table WHERE Age >= 30 INTO CURSOR GreaterEqualRangeResult
        VerifyTable(4, "Greater-or-equal range must include boundary duplicates", TRUE)
        VerifyIndexEqualitySeek(before, optimizationsEnabled)

        before := QueryOptimizerIndexSeekCount()
        SELECT Id FROM indexed_equality_table WHERE Age > 35 INTO CURSOR MissingBoundaryRangeResult
        VerifyTable(1, "Strict range must handle a missing boundary key", TRUE)
        VerifyIndexEqualitySeek(before, optimizationsEnabled)

        DbSelectArea("indexed_equality_table")
        OrdDescend("AgeOrder",, TRUE)
        before := QueryOptimizerIndexSeekCount()
        SELECT Id FROM indexed_equality_table WHERE Age > 25 INTO CURSOR DescendingRangeResult
        VerifyTable(4, "Descending index range must preserve greater-than matches", TRUE)
        VerifyIndexEqualitySeek(before, optimizationsEnabled)
        before := QueryOptimizerIndexSeekCount()
        SELECT Id FROM indexed_equality_table WHERE Age = 30 INTO CURSOR DescendingEqualityResult
        VerifyTable(3, "Descending equality must include duplicate keys", TRUE, {{6}, {4}, {1}})
        VerifyIndexEqualitySeek(before, optimizationsEnabled)
        before := QueryOptimizerIndexSeekCount()
        SELECT TOP 1 Id FROM indexed_equality_table WHERE Age = 30 INTO CURSOR DescendingTopResult
        VerifyTable(1, "TOP must retain the first duplicate in descending index order", TRUE, {{6}})
        VerifyIndexEqualitySeek(before, optimizationsEnabled)
        DbSelectArea("indexed_equality_table")
        IF RecNo() != 6
            THROW Exception{"TOP must leave the source on the returned physical record"}
        ENDIF
        OrdDescend("AgeOrder",, FALSE)

        before := QueryOptimizerIndexSeekCount()
        SELECT Id FROM indexed_equality_table WHERE Age = 999 INTO CURSOR MissingKeyResult
        VerifyTable(0, "Indexed equality with no matching key must return no rows", TRUE)
        VerifyIndexEqualitySeek(before, optimizationsEnabled)
    FINALLY
        IF Used("IndexedEqualityResult")
            USE IN IndexedEqualityResult
        ENDIF
        IF Used("MismatchedOrderResult")
            USE IN MismatchedOrderResult
        ENDIF
        IF Used("IndexedCharacterResult")
            USE IN IndexedCharacterResult
        ENDIF
        IF Used("RangeFallbackResult")
            USE IN RangeFallbackResult
        ENDIF
        IF Used("ConstantLeftRangeResult")
            USE IN ConstantLeftRangeResult
        ENDIF
        IF Used("LessThanRangeResult")
            USE IN LessThanRangeResult
        ENDIF
        IF Used("InclusiveRangeResult")
            USE IN InclusiveRangeResult
        ENDIF
        IF Used("GreaterEqualRangeResult")
            USE IN GreaterEqualRangeResult
        ENDIF
        IF Used("MissingBoundaryRangeResult")
            USE IN MissingBoundaryRangeResult
        ENDIF
        IF Used("DescendingRangeResult")
            USE IN DescendingRangeResult
        ENDIF
        IF Used("DescendingEqualityResult")
            USE IN DescendingEqualityResult
        ENDIF
        IF Used("MissingKeyResult")
            USE IN MissingKeyResult
        ENDIF
        IF Used("indexed_equality_table")
            DbSelectArea("indexed_equality_table")
            DbSetFilter(NULL)
            USE IN indexed_equality_table
        ENDIF
    END TRY
    RETURN

FUNCTION TestOptimizerBitmap() AS VOID
    CREATE CURSOR optimizer_bitmap_table (Age N(3), City C(20))
    INSERT INTO optimizer_bitmap_table VALUES (30, "New York")
    INSERT INTO optimizer_bitmap_table VALUES (25, "Boston")
    INSERT INTO optimizer_bitmap_table VALUES (35, "New York")
    INSERT INTO optimizer_bitmap_table VALUES (30, "Chicago")
    INSERT INTO optimizer_bitmap_table VALUES (40, "New York")

    CREATE CURSOR optimizer_bitmap_other (Age N(3))
    INSERT INTO optimizer_bitmap_other VALUES (30)

    LOCAL tableAliases := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING, STRING>
    tableAliases["optimizer_bitmap_table"] := "optimizer_bitmap_table"
    tableAliases["optimizer_bitmap_other"] := "optimizer_bitmap_other"

    VAR andBitmap := QueryOptimizer.OptimizeQuery( ;
        ParseSqlExpressionForTest("optimizer_bitmap_table.Age > 25 AND optimizer_bitmap_table.City = 'New York'"), ;
        5, tableAliases)
    IF andBitmap:IsAllMatch() .OR. andBitmap:CountMatches() != 3
        THROW Exception{"Single-table AND bitmap should match exactly 3 rows"}
    ENDIF
    IF andBitmap:GetMatchState(1) != RecordBitmap.RecordMatchState.Match .OR. ;
       andBitmap:GetMatchState(2) != RecordBitmap.RecordMatchState.NoMatch .OR. ;
       andBitmap:GetMatchState(3) != RecordBitmap.RecordMatchState.Match .OR. ;
       andBitmap:GetMatchState(4) != RecordBitmap.RecordMatchState.NoMatch .OR. ;
       andBitmap:GetMatchState(5) != RecordBitmap.RecordMatchState.Match
        THROW Exception{"Single-table AND bitmap contains incorrect record numbers"}
    ENDIF

    VAR reversedRangeBitmap := QueryOptimizer.OptimizeQuery( ;
        ParseSqlExpressionForTest("25 < optimizer_bitmap_table.Age"), 5, tableAliases)
    IF reversedRangeBitmap:CountMatches() != 4 .OR. ;
       reversedRangeBitmap:GetMatchState(1) != RecordBitmap.RecordMatchState.Match .OR. ;
       reversedRangeBitmap:GetMatchState(2) != RecordBitmap.RecordMatchState.NoMatch .OR. ;
       reversedRangeBitmap:GetMatchState(3) != RecordBitmap.RecordMatchState.Match .OR. ;
       reversedRangeBitmap:GetMatchState(4) != RecordBitmap.RecordMatchState.Match .OR. ;
       reversedRangeBitmap:GetMatchState(5) != RecordBitmap.RecordMatchState.Match
        THROW Exception{"Constant-on-left range bitmap contains incorrect record numbers"}
    ENDIF

    VAR orBitmap := QueryOptimizer.OptimizeQuery( ;
        ParseSqlExpressionForTest("optimizer_bitmap_table.Age = 25 OR optimizer_bitmap_table.City = 'Chicago'"), ;
        5, tableAliases)
    IF orBitmap:IsAllMatch() .OR. orBitmap:CountMatches() != 2
        THROW Exception{"Single-table OR bitmap should match exactly 2 rows"}
    ENDIF
    IF orBitmap:GetMatchState(2) != RecordBitmap.RecordMatchState.Match .OR. ;
       orBitmap:GetMatchState(4) != RecordBitmap.RecordMatchState.Match
        THROW Exception{"Single-table OR bitmap omitted an expected record"}
    ENDIF

    VAR multiTableBitmap := QueryOptimizer.OptimizeQuery( ;
        ParseSqlExpressionForTest("optimizer_bitmap_table.Age = optimizer_bitmap_other.Age"), ;
        5, tableAliases)
    IF !multiTableBitmap:IsAllMatch()
        THROW Exception{"Multi-table predicate must fall back instead of combining unrelated record domains"}
    ENDIF

    LOCAL tableRecordCounts := Dictionary<STRING, LONG>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING, LONG>
    tableRecordCounts["optimizer_bitmap_table"] := 5
    tableRecordCounts["optimizer_bitmap_other"] := 1
    VAR candidatePlan := QueryOptimizer.OptimizeMultiTableQuery( ;
        ParseSqlExpressionForTest("optimizer_bitmap_table.Age > 25 AND optimizer_bitmap_table.City = 'New York' AND optimizer_bitmap_other.Age = 30"), ;
        tableAliases, tableRecordCounts)
    IF candidatePlan:CandidateBitmaps:Count != 2
        THROW Exception{"Independent AND predicates should produce one candidate bitmap per table"}
    ENDIF
    IF candidatePlan:CandidateBitmaps["optimizer_bitmap_table"]:CountMatches() != 3 .OR. ;
       candidatePlan:CandidateBitmaps["optimizer_bitmap_other"]:CountMatches() != 1
        THROW Exception{"Per-table candidate bitmaps contain incorrect matches"}
    ENDIF
    IF candidatePlan:CandidateBitmaps["optimizer_bitmap_table"]:GetMatchState(1) != RecordBitmap.RecordMatchState.Match .OR. ;
       candidatePlan:CandidateBitmaps["optimizer_bitmap_table"]:GetMatchState(2) != RecordBitmap.RecordMatchState.NoMatch .OR. ;
       candidatePlan:CandidateBitmaps["optimizer_bitmap_table"]:GetMatchState(3) != RecordBitmap.RecordMatchState.Match .OR. ;
       candidatePlan:CandidateBitmaps["optimizer_bitmap_table"]:GetMatchState(4) != RecordBitmap.RecordMatchState.NoMatch .OR. ;
       candidatePlan:CandidateBitmaps["optimizer_bitmap_table"]:GetMatchState(5) != RecordBitmap.RecordMatchState.Match .OR. ;
       candidatePlan:CandidateBitmaps["optimizer_bitmap_other"]:GetMatchState(1) != RecordBitmap.RecordMatchState.Match
        THROW Exception{"Per-table candidate bitmap has incorrect physical record matches"}
    ENDIF

    VAR orCandidatePlan := QueryOptimizer.OptimizeMultiTableQuery( ;
        ParseSqlExpressionForTest("optimizer_bitmap_table.Age = 30 OR optimizer_bitmap_other.Age = 30"), ;
        tableAliases, tableRecordCounts)
    IF orCandidatePlan:CandidateBitmaps:Count != 0
        THROW Exception{"Cross-table OR must remain on the full WHERE evaluation path"}
    ENDIF

    DbCloseArea("optimizer_bitmap_other")
    DbCloseArea("optimizer_bitmap_table")
    RETURN


STATIC FUNCTION VerifyIndependentOr(predicate AS STRING, expected AS ARRAY, eligible := TRUE AS LOGIC) AS VOID
    VAR before := QueryOptimizerDiagnostic("IndependentCrossTableOrPlans")
    __SqlSelect("SELECT l.Lid, r.Rid FROM or_left l, or_right r WHERE " + predicate + " INTO CURSOR or_pairs")
    VAR plans := QueryOptimizerDiagnostic("IndependentCrossTableOrPlans") - before
    Xunit.Assert.True(plans == IIF(eligible .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), 1, 0), predicate)
    Xunit.Assert.Equal((INT)expected:Count, (INT)_TALLY)
    VerifyTable((DWORD)expected:Count, predicate, TRUE, expected)
    RETURN

FUNCTION TestIndexedCrossTableOr() AS VOID
    VAR enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
    VAR savedOptimize := RuntimeState.Optimize
    TRY
        SET OPTIMIZE ON
        CREATE CURSOR or_left (Lid I, Grp I NULL)
        INSERT INTO or_left VALUES (1, 10)
        INSERT INTO or_left VALUES (2, 20)
        INSERT INTO or_left VALUES (3, 10)
        INSERT INTO or_left VALUES (4, .NULL.)
        CREATE CURSOR or_right (Rid I, Flag I NULL)
        INSERT INTO or_right VALUES (11, 1)
        INSERT INTO or_right VALUES (12, 2)
        INSERT INTO or_right VALUES (13, 1)
        INSERT INTO or_right VALUES (14, .NULL.)
        DbSelectArea("or_left")
        Xunit.Assert.True(DbCreateOrder("GrpTag",, "Grp"))
        OrdSetFocus(0)
        DbSelectArea("or_right")
        Xunit.Assert.True(DbCreateOrder("FlagTag",, "Flag"))
        OrdSetFocus(0)

        VAR before := QueryOptimizerDiagnostic("CrossTableOrCandidatePlans")
        SELECT l.Lid, r.Rid FROM or_left l, or_right r ;
            WHERE (l.Grp = 10 AND r.Flag = 1) OR (l.Grp = 20 AND r.Flag = 2) ;
            ORDER BY l.Lid, r.Rid INTO CURSOR or_pairs
        VerifyTable(5, "Full WHERE eliminates mismatched candidate pairs", TRUE, ;
            {{1, 11}, {1, 13}, {2, 12}, {3, 11}, {3, 13}})
        Xunit.Assert.Equal(enabled, QueryOptimizerDiagnostic("CrossTableOrCandidatePlans") > before)

        before := QueryOptimizerDiagnostic("CrossTableOrCandidatePlans")
        SELECT l.Lid, r.Rid FROM or_left l, or_right r ;
            WHERE ((l.Grp = 10 AND r.Flag = 1) OR (l.Grp IS NULL AND r.Rid = 12) OR ;
                   (l.Grp = 99 AND r.Flag = 1) OR (l.Grp = 10 AND r.Rid = 11)) AND r.Rid < 14 ;
            ORDER BY l.Lid, r.Rid INTO CURSOR or_pairs
        VerifyTable(5, "Only the left source has an index restriction in every arm", TRUE, ;
            {{1, 11}, {1, 13}, {3, 11}, {3, 13}, {4, 12}})
        Xunit.Assert.Equal(enabled, QueryOptimizerDiagnostic("CrossTableOrCandidatePlans") > before)

        before := QueryOptimizerDiagnostic("CrossTableOrCandidatePlans")
        VAR independentBefore := QueryOptimizerDiagnostic("IndependentCrossTableOrPlans")
        DbSelectArea("or_left")
        DbGoTo(3)
        DbSelectArea("or_right")
        DbGoTo(3)
        SELECT l.Lid, r.Rid FROM or_left l, or_right r WHERE l.Grp = 20 OR r.Flag = 2 ;
            ORDER BY l.Lid, r.Rid INTO CURSOR or_pairs
        Xunit.Assert.Equal(7, (INT)_TALLY)
        Xunit.Assert.Equal(Select("or_pairs"), Select())
        Xunit.Assert.Equal((DWORD)3, XSharp.RT.Functions.RecNo("or_left"))
        Xunit.Assert.Equal((DWORD)3, XSharp.RT.Functions.RecNo("or_right"))
        VerifyTable(7, "Independent indexed arms emit overlapping pairs once", TRUE, ;
            {{1, 12}, {2, 11}, {2, 12}, {2, 13}, {2, 14}, {3, 12}, {4, 12}})
        Xunit.Assert.Equal(enabled, QueryOptimizerDiagnostic("IndependentCrossTableOrPlans") > independentBefore)

        independentBefore := QueryOptimizerDiagnostic("IndependentCrossTableOrPlans")
        SELECT l.Lid, r.Rid FROM or_left l, or_right r WHERE r.Flag = 99 OR l.Grp = 10 ;
            INTO CURSOR or_pairs
        VerifyTable(8, "An empty inner candidate list preserves outer duplicates and traversal order", TRUE, ;
            {{1, 11}, {1, 12}, {1, 13}, {1, 14}, {3, 11}, {3, 12}, {3, 13}, {3, 14}})
        Xunit.Assert.Equal(enabled, QueryOptimizerDiagnostic("IndependentCrossTableOrPlans") > independentBefore)

        independentBefore := QueryOptimizerDiagnostic("IndependentCrossTableOrPlans")
        SELECT l.Lid, r.Rid FROM or_left l, or_right r WHERE l.Grp = 99 OR r.Flag = 99 INTO CURSOR or_pairs
        VerifyTable(0, "Both arms have empty candidate bitmaps", TRUE)
        Xunit.Assert.Equal(enabled, QueryOptimizerDiagnostic("IndependentCrossTableOrPlans") > independentBefore)

        CREATE CURSOR or_empty (Rid I, Flag I, Notes M NOT NULL)
        Xunit.Assert.True(DbCreateOrder("EmptyFlag",, "Flag"))
        OrdSetFocus(0)
        SELECT l.Lid, r.Rid FROM or_left l, or_empty r WHERE l.Grp = 20 OR r.Flag = 2 INTO CURSOR or_pairs
        VerifyTable(0, "An empty source produces no candidate pairs", TRUE)

        independentBefore := QueryOptimizerDiagnostic("IndependentCrossTableOrPlans")
        INSERT INTO or_empty VALUES (1, 1, "memo")
        SELECT l.Lid, r.Rid FROM or_left l, or_empty r ;
            WHERE l.Grp = 99 OR r.Flag = 99 OR r.Notes IS NULL INTO CURSOR or_pairs
        VerifyTable(0, "A non-nullable memo still requires a field read", TRUE)
        Xunit.Assert.Equal(independentBefore, QueryOptimizerDiagnostic("IndependentCrossTableOrPlans"))
        SELECT l.Lid, r.Rid FROM or_left l, or_right r WHERE l.Grp = 10 OR r.Flag = 1 INTO CURSOR or_pairs
        VerifyTable(12, "Dense arms use the normal scan", TRUE)
        SELECT l.Lid, r.Rid FROM or_left l, or_right r WHERE l.Lid = 2 OR r.Flag = 2 INTO CURSOR or_pairs
        VerifyTable(7, "An unindexed arm uses the normal scan", TRUE)
        DbSelectArea("or_right")
        OrdSetFocus("FlagTag")
        SELECT l.Lid, r.Rid FROM or_left l, or_right r WHERE l.Grp = 20 OR r.Flag = 2 INTO CURSOR or_pairs
        VerifyTable(7, "An active order uses the normal scan", TRUE)
        DbSelectArea("or_right")
        OrdSetFocus(0)
        DbSetFilter("Rid >= 12")
        SELECT l.Lid, r.Rid FROM or_left l, or_right r WHERE l.Grp = 20 OR r.Flag = 2 INTO CURSOR or_pairs
        VerifyTable(6, "An active filter uses the normal scan", TRUE)
        DbSelectArea("or_right")
        DbClearFilter()
        Xunit.Assert.Equal(independentBefore, QueryOptimizerDiagnostic("IndependentCrossTableOrPlans"))
        SELECT l.Lid, r.Rid FROM or_left l LEFT JOIN or_right r ON l.Lid = r.Rid ;
            WHERE l.Grp = 20 OR r.Flag = 2 INTO CURSOR or_pairs
        VerifyTable(1, "Outer join keeps its NULL-extended match", TRUE)
        Xunit.Assert.Equal(independentBefore, QueryOptimizerDiagnostic("IndependentCrossTableOrPlans"))

        VAR previousDeleted := SetDeleted()
        TRY
            DbSelectArea("or_right")
            DbGoTo(2)
            Xunit.Assert.True(RLock())
            DbDelete()
            DbUnlock()
            SetDeleted(FALSE)
            SELECT l.Lid, r.Rid FROM or_left l, or_right r WHERE l.Grp = 20 OR r.Flag = 2 ;
                ORDER BY 1, 2 INTO CURSOR or_pairs
            VerifyTable(7, "SET DELETED OFF includes deleted candidate rows", TRUE)

            SetDeleted(TRUE)
            SELECT l.Lid, r.Rid FROM or_left l, or_right r WHERE l.Grp = 20 OR r.Flag = 2 ;
                ORDER BY 1, 2 INTO CURSOR or_pairs
            Xunit.Assert.Equal(3, (INT)_TALLY)
            VerifyTable(3, "SET DELETED ON excludes deleted rows from both scan paths", TRUE, ;
                {{2, 11}, {2, 13}, {2, 14}})
            Xunit.Assert.Equal(IIF(enabled, 2, 0), QueryOptimizerDiagnostic("IndependentCrossTableOrPlans") - independentBefore)
            VerifyIndependentOr("r.Flag = 2 OR l.Grp = 20 OR r.Flag = 2", {{2, 11}, {2, 13}, {2, 14}})
            DbSelectArea("or_right")
            DbGoTo(2)
            Xunit.Assert.True(RLock())
            DbRecall()
            DbUnlock()
        FINALLY
            SetDeleted(previousDeleted)
        END TRY

        Xunit.Assert.Equal(before, QueryOptimizerDiagnostic("CrossTableOrCandidatePlans"))

        before := QueryOptimizerDiagnostic("CrossTableOrCandidatePlans")
        SELECT l.Lid, r.Lid AS Rid FROM or_left l INNER JOIN or_left r ON l.Lid != r.Lid ;
            WHERE (l.Grp = 20 AND r.Grp = 10) OR (l.Grp = 10 AND r.Grp = 20) ;
            ORDER BY 1, 2 INTO CURSOR or_pairs
        VerifyTable(4, "Self-join candidate record domains remain separate", TRUE, ;
            {{1, 2}, {2, 1}, {2, 3}, {3, 2}})
        Xunit.Assert.Equal(enabled, QueryOptimizerDiagnostic("CrossTableOrCandidatePlans") > before)

        INSERT INTO or_right VALUES (15, 3)
        INSERT INTO or_right VALUES (16, 4)
        // Exactly half the pairs survive. Overlaps and repeated arms must keep physical pair order.
        VerifyIndependentOr("r.Flag = 2 OR (l.Grp = 20 OR r.Flag IS NULL) OR l.Grp = 20", ;
            {{1,12}, {1,14}, {2,11}, {2,12}, {2,13}, {2,14}, {2,15}, {2,16}, {3,12}, {3,14}, {4,12}, {4,14}})
        // The base restrictions leave 3 x 4 pairs. Tightening the right side to 3 makes the OR dense.
        VAR arms := "(l.Grp = 20 OR r.Flag = 2 OR l.Grp IS NULL)"
        VerifyIndependentOr("l.Grp >= 10 AND " + arms + " AND r.Flag <= 3", ;
            {{1,12}, {2,11}, {2,12}, {2,13}, {2,15}, {3,12}})
        VerifyIndependentOr("l.Grp >= 10 AND " + arms + " AND r.Flag <= 2", ;
            {{1,12}, {2,11}, {2,12}, {2,13}, {3,12}}, FALSE)
        VerifyIndependentOr("(l.Grp = 20 OR r.Flag = 4) AND r.Flag <= 3 AND r.Rid < 13", {{2,11}, {2,12}})
        VerifyIndependentOr("l.Grp = 10 AND (r.Flag = 2 OR l.Grp = 20)", {{1,12}, {3,12}})
        LOCAL secondRow := {{2,11}, {2,12}, {2,13}, {2,14}, {2,15}, {2,16}} AS ARRAY
        VerifyIndependentOr("(l.Grp = 20 AND l.Grp >= 20) OR r.Flag = 99 OR l.Grp = 99", secondRow)
        VerifyIndependentOr("((l.Grp = 20 AND l.Lid = 2) OR l.Grp = 99) OR r.Flag = 99", secondRow)

        VAR seeks := QueryOptimizerDiagnostic("IndexEqualitySeeks")
        VerifyIndependentOr("l.Grp = 20 OR l.Grp = 99", secondRow, FALSE)
        Xunit.Assert.Equal(IIF(enabled, 2, 0), QueryOptimizerDiagnostic("IndexEqualitySeeks") - seeks)
        VerifyIndependentOr("l.Grp = 99 OR r.Flag = 99 OR l.Lid = 99", {}, FALSE)
        VerifyIndependentOr("(l.Grp = 20 AND l.Lid = 1) OR r.Flag = 99 OR l.Grp = 99", {}, FALSE)
        VerifyIndependentOr("(l.Grp = 20 AND r.Flag = 2) OR r.Flag = 99 OR l.Grp = 99", {{2,12}}, FALSE)
        VerifyIndependentOr("(l.Grp = 20 OR r.Flag = 2) AND (l.Grp = 99 OR r.Flag = 99)", {}, FALSE)
        // Empty candidate sets must not suppress a failing predicate, including UNKNOWN AND CAST.
        independentBefore := QueryOptimizerDiagnostic("IndependentCrossTableOrPlans")
        FOREACH VAR predicate IN <STRING>{"CAST(l.Grp AS I NOT NULL) > 0 AND (l.Grp = 99 OR r.Flag = 99)", ;
                "(l.Grp = 99 AND CAST(l.Grp AS I NOT NULL) > 0) OR r.Flag = 99 OR l.Grp = 98"}
            VAR failure := Xunit.Assert.ThrowsAny<Exception>({ =>
                __SqlSelect("SELECT l.Lid FROM or_left l, or_right r WHERE " + predicate + " INTO CURSOR or_pairs")
            })
            Xunit.Assert.Contains("CAST expression does not accept NULL", failure:ToString())
            Xunit.Assert.False(Used("or_pairs"))
            Xunit.Assert.Equal(independentBefore, QueryOptimizerDiagnostic("IndependentCrossTableOrPlans"))
        NEXT
        SET OPTIMIZE OFF
        VerifyIndependentOr("l.Grp = 99 OR r.Flag = 99 OR l.Grp = 98", {}, FALSE)
    FINALLY
        RuntimeState.Optimize := savedOptimize
        IF Used("or_pairs")
            USE IN or_pairs
        ENDIF
        IF Used("or_empty")
            USE IN or_empty
        ENDIF
        IF Used("or_left")
            USE IN or_left
        ENDIF
        IF Used("or_right")
            USE IN or_right
        ENDIF
    END TRY
    RETURN

FUNCTION TestMultiTableOptimizer() AS VOID STRICT

    CREATE CURSOR TableA (ID N(5), Value C(10))
    CREATE CURSOR TableB (SKU N(5), Price N(8,2))


    INSERT INTO TableA VALUES (1, "Item A1")
    INSERT INTO TableA VALUES (2, "Item A2")
    INSERT INTO TableA VALUES (3, "Item A3")

    INSERT INTO TableB VALUES (103, 9.99)
    INSERT INTO TableB VALUES (105, 19.99)
    INSERT INTO TableB VALUES (403, 29.99)
    INSERT INTO TableB VALUES (1, 39.99)
    INSERT INTO TableB VALUES (2, 49.99)


    // Test 1: Single-table WHERE (baseline)
    SELECT * FROM TableA WHERE ID = 2
    VerifyTable(1, "Test 1 failed", FALSE)

    // Test 2: Unindexed SQL predicates must fall back to residual evaluation.
    LOCAL multiTablePlansBefore := SqlOptimizationCount("MultiTableCandidatePlans") AS INT
    LOCAL disabledFallbacksBefore := SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") AS INT
    SELECT * FROM TableA, TableB WHERE TableA.ID = 2 .AND. TableB.SKU = 103
    Xunit.Assert.Equal(multiTablePlansBefore, SqlOptimizationCount("MultiTableCandidatePlans"))
    AppContext.TryGetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, OUT VAR optimizationsDisabled)
    IF (SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") > disabledFallbacksBefore) != optimizationsDisabled
        THROW Exception{"Unexpected optimization-disabled fallback classification"}
    ENDIF
    VerifyTable(1, "Test 2 failed", FALSE)

    // Test 3: OR of independent single-table conditions
    // Explanation: Cross join creates 15 rows. TableA.ID=1 matches 5 rows, TableB.SKU=105 matches 3 rows, overlap is 1 row
    // Total matching = 5 + 3 - 1 (overlap) = 7 unique rows
    SELECT * FROM TableA, TableB WHERE TableA.ID = 1 .OR. TableB.SKU = 105
    VerifyTable(7, "Test 3 failed", FALSE)

    // Test 4: Multiple AND conditions across tables
    SELECT * FROM TableA, TableB WHERE TableA.ID = 2 .AND. TableA.Value = "Item A2" .AND. TableB.SKU = 103
    VerifyTable(1, "Test 4 failed", FALSE)

    // Test 5: Cross-table comparison using a pure function (INT) has no single-table selective candidates
    LOCAL noCandidateFallbacksBefore := SqlOptimizationCount("AccessPlanFallbackNoSelectiveCandidates") AS INT
    disabledFallbacksBefore := SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled")
    SELECT * FROM TableA, TableB WHERE TableA.ID = INT(TableB.SKU / 100)
    IF optimizationsDisabled
        IF SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") <= disabledFallbacksBefore .OR. ;
           SqlOptimizationCount("AccessPlanFallbackNoSelectiveCandidates") != noCandidateFallbacksBefore
            THROW Exception{"Unexpected fallback classification with optimizations disabled"}
        ENDIF
    ELSE
        IF SqlOptimizationCount("AccessPlanFallbackNoSelectiveCandidates") <= noCandidateFallbacksBefore .OR. ;
           SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") != disabledFallbacksBefore
            THROW Exception{"Pure function cross-table comparison should report NoSelectiveCandidates fallback"}
        ENDIF
    ENDIF
    VerifyTable(2, "Test 5 failed", FALSE)

    // Test 5b: A bare non-equality cross-table comparison has no single-table or join-key candidates.
    noCandidateFallbacksBefore := SqlOptimizationCount("AccessPlanFallbackNoSelectiveCandidates")
    disabledFallbacksBefore := SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled")
    SELECT * FROM TableA, TableB WHERE TableA.ID < TableB.SKU
    IF optimizationsDisabled
        IF SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") <= disabledFallbacksBefore .OR. ;
           SqlOptimizationCount("AccessPlanFallbackNoSelectiveCandidates") != noCandidateFallbacksBefore
            THROW Exception{"Unexpected fallback classification with optimizations disabled"}
        ENDIF
    ELSE
        IF SqlOptimizationCount("AccessPlanFallbackNoSelectiveCandidates") <= noCandidateFallbacksBefore .OR. ;
           SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") != disabledFallbacksBefore
            THROW Exception{"Unselective non-equi cross-table comparison should report a safe fallback"}
        ENDIF
    ENDIF
    VerifyTable(10, "Test 5b failed", FALSE)

    // Test 5c: A tiny comma equi-join uses the nested-loop path.
    LOCAL commaHashBefore := SqlOptimizationCount("HashJoins") AS INT
    SELECT * FROM TableA, TableB WHERE TableA.ID = TableB.SKU
    Xunit.Assert.Equal(commaHashBefore, SqlOptimizationCount("HashJoins"))
    VerifyTable(2, "Test 5c failed", FALSE)

    // Test 5d: A genuinely volatile function (UDF / RECNO) still uses the safe volatile fallback.
    LOCAL volatileFallbacksBefore := SqlOptimizationCount("AccessPlanFallbackVolatilePredicate") AS INT
    disabledFallbacksBefore := SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled")
    SELECT * FROM TableA, TableB WHERE TableA.ID = SqlVolatileProbe(INT(TableB.SKU / 100))
    IF optimizationsDisabled
        IF SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") <= disabledFallbacksBefore .OR. ;
           SqlOptimizationCount("AccessPlanFallbackVolatilePredicate") != volatileFallbacksBefore
            THROW Exception{"Unexpected fallback classification with optimizations disabled"}
        ENDIF
    ELSE
        IF SqlOptimizationCount("AccessPlanFallbackVolatilePredicate") <= volatileFallbacksBefore .OR. ;
           SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") != disabledFallbacksBefore
            THROW Exception{"UDF multi-table predicate should use the safe volatile fallback"}
        ENDIF
    ENDIF
    VerifyTable(2, "Test 5d failed", FALSE)

    // Test 6: Complex nested conditions
    SELECT * FROM TableA, TableB WHERE (TableA.ID = 1 .OR. TableA.ID = 2) .AND. TableB.SKU >= 103
    VerifyTable(6, "Test 6 failed", FALSE)

    // Test 7: Range operators with independent tables
    SELECT * FROM TableA, TableB WHERE TableA.ID > 1 .AND. TableB.Price < 25
    VerifyTable(4, "Test 7 failed", FALSE)


    DbCloseAll()
RETURN

FUNCTION TestMembershipBitmap() AS VOID
    CREATE CURSOR bitmap_outer (Id I NULL, Flag I)
    CREATE CURSOR bitmap_currency_outer (Id I NULL, Amount Y)
    CREATE CURSOR bitmap_double_outer (Id B)
    CREATE CURSOR bitmap_double_inner (Id B)
    CREATE CURSOR bitmap_float_outer (Id F(10,2))
    CREATE CURSOR bitmap_float_inner (Id F(12,3))
    CREATE CURSOR bitmap_numeric_cross_outer (Id N(10,4))
    CREATE CURSOR bitmap_numeric_cross_inner (Id Y)
    CREATE CURSOR bitmap_temporal_outer (Id I NULL, Dte D, Stamp T, Active L NULL)
    CREATE CURSOR bitmap_temporal_inner (Id I NULL, Dte D, Stamp T, Active L NULL)
    CREATE CURSOR bitmap_inner (Id I NULL)
    CREATE CURSOR bitmap_empty (Id I NULL)
    INSERT INTO bitmap_outer VALUES (4, 4)
    INSERT INTO bitmap_outer VALUES (1, 1)
    INSERT INTO bitmap_outer VALUES (3, 3)
    INSERT INTO bitmap_outer VALUES (2, 2)
    INSERT INTO bitmap_outer VALUES (NULL, 5)
    INSERT INTO bitmap_currency_outer VALUES (4, 2.5)
    INSERT INTO bitmap_currency_outer VALUES (2, 3.0)
    INSERT INTO bitmap_double_outer VALUES (1.25)
    INSERT INTO bitmap_double_outer VALUES (-2.5)
    INSERT INTO bitmap_double_outer VALUES (3.75)
    INSERT INTO bitmap_double_inner VALUES (1.25)
    INSERT INTO bitmap_double_inner VALUES (-2.5)
    INSERT INTO bitmap_float_outer VALUES (1.25)
    INSERT INTO bitmap_float_outer VALUES (-2.5)
    INSERT INTO bitmap_float_outer VALUES (3.75)
    INSERT INTO bitmap_float_inner VALUES (1.25)
    INSERT INTO bitmap_float_inner VALUES (-2.5)
    INSERT INTO bitmap_numeric_cross_outer VALUES (1.25)
    INSERT INTO bitmap_numeric_cross_outer VALUES (-2.5)
    INSERT INTO bitmap_numeric_cross_outer VALUES (3.75)
    INSERT INTO bitmap_numeric_cross_inner VALUES (1.25)
    INSERT INTO bitmap_numeric_cross_inner VALUES (-2.5)
    InsertTemporalKeyRow("bitmap_temporal_outer", 4, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, TRUE)
    InsertTemporalKeyRow("bitmap_temporal_outer", 2, DateTime{2024, 1, 3}, DateTime{2024, 1, 3, 12, 34, 56}, FALSE)
    InsertTemporalKeyRow("bitmap_temporal_outer", 7, DateTime{2024, 1, 4}, DateTime{2024, 1, 4, 12, 34, 56}, TRUE)
    InsertTemporalKeyRow("bitmap_temporal_inner", 4, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, TRUE)
    InsertTemporalKeyRow("bitmap_temporal_inner", 2, DateTime{2024, 1, 3}, DateTime{2024, 1, 3, 12, 34, 56}, FALSE)
    InsertTemporalKeyRow("bitmap_temporal_inner", 7, DateTime{2024, 1, 4}, DateTime{2024, 1, 4, 12, 34, 56}, TRUE)
    INSERT INTO bitmap_inner VALUES (2)
    INSERT INTO bitmap_inner VALUES (2)
    INSERT INTO bitmap_inner VALUES (4)
    INSERT INTO bitmap_inner VALUES (NULL)

    LOCAL oldDeleted := SetDeleted() AS LOGIC
    AppContext.TryGetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, OUT VAR disabled)
    TRY
        LOCAL before := SqlOptimizationCount("MembershipBitmaps") AS INT
        SELECT p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(2, "Membership bitmap should preserve outer order and duplicate semantics", TRUE, {{4}, {2}})
        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT TOP 1 p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(1, "TOP should retain the first matching candidate", TRUE, {{4}})

        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE p.Id NOT IN (SELECT i.Id FROM bitmap_inner i WHERE i.Id > 0)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(2, "NOT IN candidates should exclude NULL outer values", TRUE, {{1}, {3}})
        DbSelectArea("bitmap_outer")
        IF RecNo() != 1
            THROW Exception{"Membership candidate traversal should leave the same source position as baseline"}
        ENDIF

        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE p.Id NOT IN (SELECT i.Id FROM bitmap_inner i)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(0, "NOT IN with NULL should have no matching candidates", TRUE)

        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_empty i)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(0, "Empty IN should have no candidates", TRUE)
        DbSelectArea("bitmap_outer")
        IF RecNo() != 1
            THROW Exception{"Empty candidates should leave the same source position as baseline"}
        ENDIF
        INSERT INTO bitmap_empty VALUES (1)
        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_empty i)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(1, "Membership bitmap should be rebuilt after inner data changes", TRUE, {{1}})

        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i) AND p.Flag = 3
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(0, "The complete WHERE predicate must filter candidates", TRUE)

        LOCAL existsBefore := SqlOptimizationCount("ExistsExecutions") AS INT
        LOCAL existsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans") AS INT
        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i) AND EXISTS (SELECT e.Id FROM bitmap_inner e WHERE e.Id = p.Id)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifySqlOptimization("CorrelatedExistsPlans", existsPlansBefore)
        VerifyTable(2, "Membership bitmap should retain the complete correlated WHERE", TRUE, {{4}, {2}})
        IF SqlOptimizationCount("ExistsExecutions") - existsBefore != IIF(disabled, 5, 0)
            THROW Exception{"Equality-correlated EXISTS should decorrelate alongside membership bitmaps"}
        ENDIF

        existsBefore := SqlOptimizationCount("ExistsExecutions")
        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i) AND EXISTS (SELECT e.Id FROM bitmap_inner e WHERE e.Id >= p.Id)
        VerifyTable(2, "Membership bitmap with inequality EXISTS should retain all matches", TRUE, {{4}, {2}})
        IF SqlOptimizationCount("ExistsExecutions") - existsBefore != 5
            THROW Exception{"Inequality-correlated EXISTS should stay on safe per-row evaluation"}
        ENDIF

        LOCAL scalarBefore := SqlOptimizationCount("ScalarExecutions") AS INT
        LOCAL scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans") AS INT
        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i WHERE i.Id = 4) AND 1 = (SELECT COUNT(*) FROM bitmap_inner e WHERE e.Id = p.Id)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifySqlOptimization("CorrelatedScalarPlans", scalarPlansBefore)
        VerifyTable(1, "Membership candidates should retain the correlated scalar predicate", TRUE, {{4}})
        IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(disabled, 5, 0)
            THROW Exception{"Precomputed correlated scalar should eliminate per-row scalar executions alongside membership bitmaps"}
        ENDIF

        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_currency_outer p ;
            WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i) AND p.Amount = 2.5 AND ;
                  1 = (SELECT COUNT(*) FROM bitmap_inner e WHERE e.Id = p.Id)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(1, "Currency comparisons should remain eligible for safe membership pruning", TRUE, {{4}})

        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_double_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_double_inner i) ORDER BY p.Id
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(2, "Double membership should retain only exact numeric candidates", TRUE, {{-2.5}, {1.25}})

        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_float_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_float_inner i) ORDER BY p.Id
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(2, "Float membership should handle differing precision and negative values", TRUE, {{-2.5}, {1.25}})

        LOCAL savedFloatDelta := RuntimeState.FloatDelta AS REAL8
        TRY
            RuntimeState.FloatDelta := 0
            before := SqlOptimizationCount("MembershipBitmaps")
            SELECT p.Id FROM bitmap_numeric_cross_outer p ;
                WHERE p.Id IN (SELECT i.Id FROM bitmap_numeric_cross_inner i) ORDER BY p.Id
            VerifySqlOptimization("MembershipBitmaps", before)
            VerifyTable(2, "Membership bitmaps should compare across numeric DBF types", TRUE, {{-2.5}, {1.25}})
        FINALLY
            RuntimeState.FloatDelta := savedFloatDelta
        END TRY

        LOCAL savedMembershipFloatDelta := RuntimeState.FloatDelta AS REAL8
        TRY
            RuntimeState.FloatDelta := 0.01
            before := SqlOptimizationCount("MembershipBitmaps")
            SELECT p.Id FROM bitmap_float_outer p WHERE p.Id IN ;
                (SELECT i.Id FROM bitmap_float_inner i WHERE i.Id = 1.255)
            VerifySqlOptimization("MembershipBitmaps", before)
        FINALLY
            RuntimeState.FloatDelta := savedMembershipFloatDelta
        END TRY
        VerifyTable(1, "FLOATDELTA membership bitmap should preserve the baseline predicate result", TRUE, {{1.25}})

        LOCAL temporalExistsBefore := SqlOptimizationCount("ExistsExecutions") AS INT
        LOCAL temporalExistsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans") AS INT
        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_temporal_outer p ;
            WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i) AND ;
                  EXISTS (SELECT e.Id FROM bitmap_temporal_inner e WHERE e.Id = p.Id AND ;
                      e.Dte = p.Dte AND e.Stamp = p.Stamp AND e.Active = p.Active)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifySqlOptimization("CorrelatedExistsPlans", temporalExistsPlansBefore)
        VerifyTable(2, "Date/datetime/logical correlated EXISTS should stay eligible for membership pruning", TRUE, ;
            {{4}, {2}})
        IF SqlOptimizationCount("ExistsExecutions") - temporalExistsBefore != IIF(disabled, 3, 0)
            THROW Exception{"Composite temporal EXISTS should decorrelate when optimized"}
        ENDIF

        before := SqlOptimizationCount("MembershipBitmaps")
        LOCAL cardinalityRejected := FALSE AS LOGIC
        TRY
            SELECT p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i WHERE i.Id = 4) AND p.Id = (SELECT e.Id FROM bitmap_inner e WHERE e.Id = p.Id)
        CATCH ex AS Exception
            cardinalityRejected := ex:Message:Contains("more than one record")
        END TRY
        IF !cardinalityRejected .OR. SqlOptimizationCount("MembershipBitmaps") != before
            THROW Exception{"Bitmap must not hide correlated scalar cardinality errors"}
        ENDIF

        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i) OR p.Flag = 1
        IF SqlOptimizationCount("MembershipBitmaps") != before
            THROW Exception{"OR predicates should not build a membership bitmap"}
        ENDIF
        VerifyTable(3, "OR fallback should preserve all rows", TRUE, {{4}, {1}, {2}})

        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE NOT (p.Id IN (SELECT i.Id FROM bitmap_inner i))
        IF SqlOptimizationCount("MembershipBitmaps") != before
            THROW Exception{"NOT around IN should not build a membership bitmap"}
        ENDIF
        VerifyTable(0, "NOT IN fallback should preserve NULL semantics", TRUE)

        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT Id FROM bitmap_outer p WHERE Id IN (SELECT i.Id FROM bitmap_inner i)
        IF SqlOptimizationCount("MembershipBitmaps") != before
            THROW Exception{"Unqualified membership values should use the fallback"}
        ENDIF
        VerifyTable(2, "Unqualified membership fallback should retain matches", TRUE, {{4}, {2}})

        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE (p.Id + 0) IN (SELECT i.Id FROM bitmap_inner i)
        IF SqlOptimizationCount("MembershipBitmaps") != before
            THROW Exception{"Membership value expressions should use the fallback"}
        ENDIF
        VerifyTable(2, "Membership expression fallback should retain matches", TRUE, {{4}, {2}})

        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i WHERE i.Id = p.Id AND i.Id = 4)
        IF SqlOptimizationCount("MembershipBitmaps") != before
            THROW Exception{"Correlated IN should not use membership candidate bitmaps"}
        ENDIF
        VerifyTable(1, "Correlated IN fallback should retain matches", TRUE, {{4}})

        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p CROSS JOIN bitmap_inner b WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i) AND b.Id > 0
        IF SqlOptimizationCount("MembershipBitmaps") != before
            THROW Exception{"Joins should not use single-table membership candidates"}
        ENDIF
        VerifyTable(6, "Join fallback should retain row combinations", TRUE)

        DbSelectArea("bitmap_outer")
        IF !DbCreateOrder("BMFlag",, "Flag")
            THROW Exception{"Could not create membership bitmap index"}
        ENDIF
        OrdSetFocus("BMFlag")
        DbSetFilter("Id >= 2")
        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(2, "Bitmap candidates should preserve filter and index traversal", TRUE, {{2}, {4}})
        DbSelectArea("bitmap_outer")
        IF String.IsNullOrWhiteSpace((STRING)DbInfo(DBI_DBFILTER))
            THROW Exception{"Membership scan cleared the source filter"}
        ENDIF
        DbSetFilter(NULL)
        OrdSetFocus(0)
        GO 1
        __DbDelete()
        SetDeleted(TRUE)
        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(1, "Membership scan should respect SET DELETED", TRUE, {{2}})
    FINALLY
        SetDeleted(oldDeleted)
        IF Used("bitmap_outer")
            DbSelectArea("bitmap_outer")
            DbSetFilter(NULL)
            USE IN bitmap_outer
        ENDIF
        IF Used("bitmap_inner")
            USE IN bitmap_inner
        ENDIF
        IF Used("bitmap_currency_outer")
            USE IN bitmap_currency_outer
        ENDIF
        IF Used("bitmap_double_outer")
            USE IN bitmap_double_outer
        ENDIF
        IF Used("bitmap_double_inner")
            USE IN bitmap_double_inner
        ENDIF
        IF Used("bitmap_float_outer")
            USE IN bitmap_float_outer
        ENDIF
        IF Used("bitmap_float_inner")
            USE IN bitmap_float_inner
        ENDIF
        IF Used("bitmap_numeric_cross_outer")
            USE IN bitmap_numeric_cross_outer
        ENDIF
        IF Used("bitmap_numeric_cross_inner")
            USE IN bitmap_numeric_cross_inner
        ENDIF
        IF Used("bitmap_temporal_outer")
            USE IN bitmap_temporal_outer
        ENDIF
        IF Used("bitmap_temporal_inner")
            USE IN bitmap_temporal_inner
        ENDIF
        IF Used("bitmap_empty")
            USE IN bitmap_empty
        ENDIF
    END TRY
    RETURN

FUNCTION TestIndexedOrPredicate() AS VOID
    LOCAL enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled() AS LOGIC
    LOCAL oldDeleted := SetDeleted() AS LOGIC
    CREATE CURSOR indexed_or_rows (Id I, Grp I NULL, Units I NULL)
    TRY
        SELECT Id FROM indexed_or_rows WHERE Grp = 42 OR Units = 1 INTO CURSOR indexed_or_empty
        VerifyTable(0, "An empty source has no OR matches", TRUE)
        INSERT INTO indexed_or_rows VALUES (1, 42, .NULL.)
        INSERT INTO indexed_or_rows VALUES (2, 42, 1)
        INSERT INTO indexed_or_rows VALUES (3, .NULL., 1)
        INSERT INTO indexed_or_rows VALUES (4, .NULL., .NULL.)
        INSERT INTO indexed_or_rows VALUES (5, 43, 0)
        INSERT INTO indexed_or_rows VALUES (6, 42, 0)
        DbSelectArea("indexed_or_rows")
        IF !DbCreateOrder("GrpTag",, "Grp")
            THROW Exception{"Could not create the OR test order"}
        ENDIF
        OrdSetFocus(0)
        DbGoTop()
        LOCAL plans := SqlOptimizationCount("IndexedOrPlans") AS INT
        LOCAL evaluations := SqlOptimizationCount("IndexedOrResidualEvaluations") AS INT
        SELECT Id FROM indexed_or_rows WHERE Grp = 42 OR Units = 1 INTO CURSOR indexed_or_result
        VerifyTable(4, "Indexed OR includes exact and residual matches once", TRUE, {{1}, {2}, {3}, {6}})
        VerifySqlOptimization("IndexedOrPlans", plans)
        IF SqlOptimizationCount("IndexedOrResidualEvaluations") - evaluations != IIF(enabled, 3, 0)
            THROW Exception{"Indexed OR evaluated its residual outside the expected rows"}
        ENDIF

        DbSelectArea("indexed_or_rows")
        DbGoto(2)
        __DbDelete()
        SetDeleted(TRUE)
        DbGoTop()
        SELECT TOP 2 Id FROM indexed_or_rows WHERE Grp = 42 OR Units = 1 INTO CURSOR indexed_or_top
        VerifyTable(2, "Indexed OR preserves visible row order for TOP", TRUE, {{1}, {3}})
        SELECT Id FROM indexed_or_rows WHERE Grp = 42 OR Units = 1 INTO CURSOR indexed_or_visible
        VerifyTable(3, "Indexed OR honors SET DELETED", TRUE, {{1}, {3}, {6}})

        plans := SqlOptimizationCount("IndexedOrPlans")
        SELECT Id FROM indexed_or_rows WHERE Grp = 99 OR Units = 1 INTO CURSOR indexed_or_miss
        VerifyTable(1, "An indexed miss cannot rule out the other OR branch", TRUE, {{3}})
        IF SqlOptimizationCount("IndexedOrPlans") != plans
            THROW Exception{"Indexed OR should fall back on an empty seed"}
        ENDIF
        SELECT Id FROM indexed_or_rows WHERE Grp = 42 OR ABS(Id) = 3 INTO CURSOR indexed_or_function
        VerifyTable(3, "Indexed OR preserves results for a pure function in the residual", TRUE, {{1}, {3}, {6}})
        VerifySqlOptimization("IndexedOrPlans", plans)
        plans := SqlOptimizationCount("IndexedOrPlans")
        SELECT Id FROM indexed_or_rows WHERE Grp = 42 OR SqlVolatileProbe(Id) = 3 INTO CURSOR indexed_or_volatile
        VerifyTable(3, "Indexed OR preserves results for a volatile function in the residual", TRUE, {{1}, {3}, {6}})
        IF SqlOptimizationCount("IndexedOrPlans") != plans
            THROW Exception{"Indexed OR should leave volatile function calls to ordinary WHERE evaluation"}
        ENDIF
        DbSelectArea("indexed_or_rows")
        OrdSetFocus("GrpTag")
        SELECT Id FROM indexed_or_rows WHERE Grp = 42 OR Units = 1 INTO CURSOR indexed_or_ordered
        VerifyTable(3, "The active order determines the OR result order", TRUE, {{3}, {1}, {6}})
        IF SqlOptimizationCount("IndexedOrPlans") != plans
            THROW Exception{"Indexed OR should preserve the active order through the ordinary scan"}
        ENDIF
    FINALLY
        SetDeleted(oldDeleted)
        FOREACH VAR areaName IN <STRING>{"indexed_or_result", "indexed_or_top", "indexed_or_visible", ;
            "indexed_or_miss", "indexed_or_function", "indexed_or_volatile", "indexed_or_empty", "indexed_or_ordered", "indexed_or_rows"}
            IF Used(areaName)
                (areaName)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestTypedEqualityBitmaps() AS VOID
    LOCAL enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled() AS LOGIC
    LOCAL savedAnsi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) AS LOGIC
    LOCAL savedDelta := RuntimeState.FloatDelta AS REAL8
    CREATE CURSOR typed_bitmap_rows (Id I, Qty N(8,2) NULL, DayVal D NULL, Label C(2), Flag L, Units I)
    TRY
        RuntimeState.SetValue(Set.SqlAnsi, TRUE)
        INSERT INTO typed_bitmap_rows VALUES (1, 1.25, {^2024-01-02}, "AB", .T., 0)
        INSERT INTO typed_bitmap_rows VALUES (2, 1.25, {^2024-01-02}, "AB", .T., 1)
        INSERT INTO typed_bitmap_rows VALUES (3, .NULL., .NULL., "AC", .F., 1)
        INSERT INTO typed_bitmap_rows VALUES (4, 2.5, SToD(""), "AC", .F., 0)
        DbSelectArea("typed_bitmap_rows")
        IF !DbCreateOrder("QtyTag",, "Qty") .OR. !DbCreateOrder("DayTag",, "DayVal") .OR. ;
           !DbCreateOrder("LabelTag",, "Label") .OR. !DbCreateOrder("FlagTag",, "Flag")
            THROW Exception{"Could not create typed equality orders"}
        ENDIF
        OrdSetFocus(0)
        DbGoTop()

        FOREACH VAR predicate IN <STRING>{"Qty = 1.25", "DayVal = {^2024-01-02}", "Label = 'AB'"}
            LOCAL plans := SqlOptimizationCount("IndexedOrPlans") AS INT
            SELECT Id FROM typed_bitmap_rows WHERE &predicate OR Units = 1 ORDER BY Id INTO CURSOR typed_bitmap_result
            VerifyTable(3, predicate + " OR residual", TRUE, {{1}, {2}, {3}})
            IF (SqlOptimizationCount("IndexedOrPlans") > plans) != enabled
                THROW Exception{"Unexpected indexed OR selection for " + predicate}
            ENDIF
        NEXT

        LOCAL negated := SqlOptimizationCount("NegatedBitmapPlans") AS INT
        SELECT Id FROM typed_bitmap_rows WHERE NOT (Qty = 1.25 AND DayVal = {^2024-01-02} AND Units = 1) ;
            ORDER BY Id INTO CURSOR typed_bitmap_result
        VerifyTable(2, "NOT rechecks nullable numeric and date operands", TRUE, {{1}, {4}})
        VerifySqlOptimization("NegatedBitmapPlans", negated)

        LOCAL before := SqlOptimizationCount("IndexedOrPlans") AS INT
        SELECT Id FROM typed_bitmap_rows WHERE Flag = .T. OR Units = 1 ORDER BY Id INTO CURSOR typed_bitmap_result
        VerifyTable(3, "Logical predicates use ordinary SQL comparison", TRUE, {{1}, {2}, {3}})
        RuntimeState.SetValue(Set.SqlAnsi, FALSE)
        SELECT Id FROM typed_bitmap_rows WHERE Label = 'A' OR Units = 1 ORDER BY Id INTO CURSOR typed_bitmap_result
        VerifyTable(4, "ANSI OFF preserves prefix matches", TRUE, {{1}, {2}, {3}, {4}})
        RuntimeState.FloatDelta := 0.02
        SELECT Id FROM typed_bitmap_rows WHERE Qty = 1.26 OR Units = 1 ORDER BY Id INTO CURSOR typed_bitmap_result
        VerifyTable(3, "Approximate numeric equality falls back", TRUE, {{1}, {2}, {3}})
        IF SqlOptimizationCount("IndexedOrPlans") != before
            THROW Exception{"Unsupported equality settings should use ordinary WHERE evaluation"}
        ENDIF
    FINALLY
        RuntimeState.FloatDelta := savedDelta
        RuntimeState.SetValue(Set.SqlAnsi, savedAnsi)
        IF Used("typed_bitmap_result")
            USE IN typed_bitmap_result
        ENDIF
        IF Used("typed_bitmap_rows")
            USE IN typed_bitmap_rows
        ENDIF
    END TRY
    RETURN

FUNCTION TestNegatedBitmapPredicate() AS VOID
    LOCAL optimizationsEnabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled() AS LOGIC
    LOCAL expectedSeeks := IIF(optimizationsEnabled, 1, 0) AS INT
    CREATE CURSOR negated_rows (Id I, Grp I NULL, Units I)
    VerifyNegatedBitmapQuery({}, FALSE, 0)

    // VFP9 returns IDs 1, 3 and 5 with SET OPTIMIZE ON and OFF.
    INSERT INTO negated_rows VALUES (1, 42, 0)
    INSERT INTO negated_rows VALUES (2, 42, 1)
    INSERT INTO negated_rows VALUES (3, 43, 1)
    INSERT INTO negated_rows VALUES (4, .NULL., 1)
    INSERT INTO negated_rows VALUES (5, .NULL., 0)
    INSERT INTO negated_rows VALUES (6, 42, 1)
    VerifyNegatedBitmapQuery({{1}, {3}, {5}}, FALSE, 0)

    DbSelectArea("negated_rows")
    IF !DbCreateOrder("GrpTag",, "Grp")
        THROW Exception{"Failed to create the negated predicate test index"}
    ENDIF
    OrdSetFocus("GrpTag")
    VerifyNegatedBitmapQuery({{1}, {3}, {5}}, FALSE, 0)
    DbSelectArea("negated_rows")
    OrdSetFocus(0)
    DbGoTop()
    VerifyNegatedBitmapQuery({{1}, {3}, {5}}, optimizationsEnabled, expectedSeeks)

    LOCAL completedBefore := SqlOptimizationCount("NegatedBitmapPlans") AS INT
    LOCAL seeksBefore := QueryOptimizerIndexSeekCount() AS INT
    SELECT n.Id FROM negated_rows n WHERE (NOT (42 = n.Grp AND n.Units = 1)) ;
        ORDER BY n.Id INTO CURSOR negated_result
    VerifyTable(3, "Qualified negated conjunction should preserve the same rows", TRUE, {{1}, {3}, {5}})
    VerifySqlOptimization("NegatedBitmapPlans", completedBefore)
    VerifyIndexEqualitySeek(seeksBefore, optimizationsEnabled)

    completedBefore := SqlOptimizationCount("NegatedBitmapPlans")
    seeksBefore := QueryOptimizerIndexSeekCount()
    SELECT Id FROM negated_rows WHERE NOT (Grp = 99 AND Units = 1) ORDER BY Id INTO CURSOR negated_result
    VerifyTable(5, "A seek miss must still allow SQL NULL evaluation", TRUE, {{1}, {2}, {3}, {5}, {6}})
    VerifyIndexEqualitySeek(seeksBefore, optimizationsEnabled)
    IF SqlOptimizationCount("NegatedBitmapPlans") != completedBefore
        THROW Exception{"A seek miss should leave the negated predicate to the SQL evaluator"}
    ENDIF

    seeksBefore := QueryOptimizerIndexSeekCount()
    SELECT Id FROM negated_rows WHERE Grp > 42.6 ORDER BY Id INTO CURSOR negated_result
    VerifyTable(1, "A nullable integer tag must preserve a fractional range boundary", TRUE, {{3}})
    VerifyIndexEqualitySeek(seeksBefore, FALSE)

    SELECT TOP 1 Id FROM negated_rows WHERE NOT (Grp = 42 AND Units = 1) ORDER BY Id INTO CURSOR negated_result
    VerifyTable(1, "TOP on a negated predicate", TRUE, {{1}})
    SELECT Id FROM negated_rows WHERE Grp = 43 OR NOT (Grp = 42 AND Units = 1) ;
        ORDER BY Id INTO CURSOR negated_result
    VerifyTable(3, "OR must preserve rows from the negated branch", TRUE, {{1}, {3}, {5}})

    seeksBefore := QueryOptimizerIndexSeekCount()
    SELECT Id FROM negated_rows WHERE Grp = 42 AND NOT (Grp = 42 AND Units = 1) ;
        ORDER BY Id INTO CURSOR negated_result
    VerifyTable(1, "Indexed AND must preserve matches from the negated residual", TRUE, {{1}})
    IF QueryOptimizerIndexSeekCount() - seeksBefore != expectedSeeks
        THROW Exception{"Only the positive indexed conjunct is eligible for a seek"}
    ENDIF

    CREATE CURSOR negated_marker (Id I)
    INSERT INTO negated_marker VALUES (1)
    seeksBefore := QueryOptimizerIndexSeekCount()
    SELECT r.Id FROM negated_rows r, negated_marker m WHERE m.Id = 1 AND NOT (r.Grp = 42 AND r.Units = 1) ;
        ORDER BY r.Id INTO CURSOR negated_result
    VerifyTable(3, "Multi-table candidates must leave the negated conjunction to the evaluator", TRUE, {{1}, {3}, {5}})
    VerifyIndexEqualitySeek(seeksBefore, FALSE)
    IF SqlOptimizationCount("NegatedBitmapPlans") != completedBefore
        THROW Exception{"Only the standalone NOT predicate should build a negated bitmap"}
    ENDIF

    DbSelectArea("negated_rows")
    DbSetFilter({ => (INT)FieldGet(1) != 1 }, "Id != 1")
    TRY
        VerifyNegatedBitmapQuery({{3}, {5}}, FALSE, 0)
    FINALLY
        DbSelectArea("negated_rows")
        DbSetFilter(NULL)
    END TRY

    LOCAL oldDeleted := SetDeleted() AS LOGIC
    TRY
        DbSelectArea("negated_rows")
        GO 1
        __DbDelete()
        GO 2
        __DbDelete()
        SetDeleted(TRUE)
        VerifyNegatedBitmapQuery({{3}, {5}}, optimizationsEnabled, expectedSeeks)
    FINALLY
        SetDeleted(oldDeleted)
    END TRY
    RETURN

FUNCTION VerifyNegatedBitmapQuery(expectedRows AS ARRAY, expectPlan AS LOGIC, expectedSeeks AS INT) AS VOID
    LOCAL seeksBefore := QueryOptimizerIndexSeekCount() AS INT
    LOCAL plansBefore := SqlOptimizationCount("NegatedBitmapPlans") AS INT
    SELECT Id FROM negated_rows WHERE NOT (Grp = 42 AND Units = 1) ;
        ORDER BY Id INTO CURSOR negated_result
    VerifyTable(ALen(expectedRows), "Negated conjunction must preserve matching rows", TRUE, expectedRows)
    IF QueryOptimizerIndexSeekCount() - seeksBefore != expectedSeeks
        THROW Exception{"Unexpected seek count for the negated conjunction"}
    ENDIF
    IF (SqlOptimizationCount("NegatedBitmapPlans") > plansBefore) != expectPlan
        THROW Exception{"Unexpected negated bitmap plan"}
    ENDIF
    RETURN

FUNCTION TestRushmoreAndPerfUpgrades() AS VOID
    LOCAL optimizationsEnabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled() AS LOGIC
    LOCAL oldDeleted := SetDeleted() AS LOGIC
    TRY
        // 1. RecordBitmap logical length & NextMatch / Not() without phantom bits.
        VAR bm := RecordBitmap{}
        bm:Length := 10
        bm:SetMatchState(2, RecordBitmap.RecordMatchState.Match)
        bm:SetMatchState(7, RecordBitmap.RecordMatchState.Match)
        IF bm:NextMatch(1) != 2 .OR. bm:NextMatch(3) != 7 .OR. bm:NextMatch(8) != 0
            THROW Exception{"RecordBitmap.NextMatch did not return exact matching record numbers"}
        ENDIF
        bm:Not()
        IF bm:CountMatches() != 8 .OR. bm:GetMatchState(11) != RecordBitmap.RecordMatchState.NoMatch
            THROW Exception{"RecordBitmap.Not should invert only logical Length bits"}
        ENDIF

        // 2. Range seeks (<, <=, >, >=) on exact hits, duplicates, misses (below/between/above)
        //    on BOTH ascending and descending indexes.
        CREATE CURSOR rm_range (Id I, KeyVal I, Note C(10))
        INSERT INTO rm_range VALUES (1, 10, "a")
        INSERT INTO rm_range VALUES (2, 20, "b")
        INSERT INTO rm_range VALUES (3, 20, "c")
        INSERT INTO rm_range VALUES (4, 30, "d")
        DbSelectArea("rm_range")
        IF !DbCreateOrder("KeyTag",, "KeyVal") .OR. !DbCreateOrder("IdTag",, "Id")
            THROW Exception{"Failed to create range test orders"}
        ENDIF

        FOR LOCAL pass := 1 AS INT TO 2
            LOCAL isDesc := (pass == 2) AS LOGIC
            DbSelectArea("rm_range")
            OrdSetFocus("KeyTag")
            OrdDescend("KeyTag",, isDesc)

            // Miss between keys: KeyVal > 15 must NOT drop 20!
            SELECT Id FROM rm_range WHERE KeyVal > 15 ORDER BY Id INTO CURSOR rm_gt_miss
            VerifyTable(3, "Range > miss between keys (desc=" + isDesc:ToString() + ")", TRUE, {{2}, {3}, {4}})

            // Miss between keys: KeyVal <= 15 must NOT include 20!
            SELECT Id FROM rm_range WHERE KeyVal <= 15 ORDER BY Id INTO CURSOR rm_lte_miss
            VerifyTable(1, "Range <= miss between keys (desc=" + isDesc:ToString() + ")", TRUE, {{1}})

            // Miss above max: KeyVal <= 99 and KeyVal < 99 must return ALL 4 rows!
            SELECT Id FROM rm_range WHERE KeyVal <= 99 ORDER BY Id INTO CURSOR rm_lte_above
            VerifyTable(4, "Range <= above max key (desc=" + isDesc:ToString() + ")", TRUE, {{1}, {2}, {3}, {4}})

            SELECT Id FROM rm_range WHERE KeyVal < 99 ORDER BY Id INTO CURSOR rm_lt_above
            VerifyTable(4, "Range < above max key (desc=" + isDesc:ToString() + ")", TRUE, {{1}, {2}, {3}, {4}})

            // Miss below min: KeyVal >= 5 and KeyVal > 5 must return ALL 4 rows; KeyVal <= 5 returns 0!
            SELECT Id FROM rm_range WHERE KeyVal >= 5 ORDER BY Id INTO CURSOR rm_gte_below
            VerifyTable(4, "Range >= below min key (desc=" + isDesc:ToString() + ")", TRUE, {{1}, {2}, {3}, {4}})

            SELECT Id FROM rm_range WHERE KeyVal <= 5 ORDER BY Id INTO CURSOR rm_lte_below
            VerifyTable(0, "Range <= below min key (desc=" + isDesc:ToString() + ")", TRUE)

            // Exact duplicate boundary: <= 20, < 20, >= 20, > 20
            SELECT Id FROM rm_range WHERE KeyVal <= 20 ORDER BY Id INTO CURSOR rm_lte_dup
            VerifyTable(3, "Range <= duplicate key (desc=" + isDesc:ToString() + ")", TRUE, {{1}, {2}, {3}})

            SELECT Id FROM rm_range WHERE KeyVal < 20 ORDER BY Id INTO CURSOR rm_lt_dup
            VerifyTable(1, "Range < duplicate key (desc=" + isDesc:ToString() + ")", TRUE, {{1}})

            SELECT Id FROM rm_range WHERE KeyVal >= 20 ORDER BY Id INTO CURSOR rm_gte_dup
            VerifyTable(3, "Range >= duplicate key (desc=" + isDesc:ToString() + ")", TRUE, {{2}, {3}, {4}})

            SELECT Id FROM rm_range WHERE KeyVal > 20 ORDER BY Id INTO CURSOR rm_gt_dup
            VerifyTable(1, "Range > duplicate key (desc=" + isDesc:ToString() + ")", TRUE, {{4}})
        NEXT

        // 3. Multi-tag discovery with SET ORDER TO 0 (direct bitmap DbGoto skip) + SET DELETED + partial AND.
        DbSelectArea("rm_range")
        OrdDescend("KeyTag",, FALSE)
        OrdSetFocus(0)
        LOCAL seeksBefore := QueryOptimizerIndexSeekCount() AS INT
        SELECT Id FROM rm_range WHERE KeyVal = 20 AND UPPER(Note) = 'C' INTO CURSOR rm_partial_and
        VerifyIndexEqualitySeek(seeksBefore, optimizationsEnabled)
        VerifyTable(1, "Partial AND with non-active tag should seek KeyTag and recheck residual", TRUE, {{3}})

        // Unindexed column must NOT perform an index seek.
        seeksBefore := QueryOptimizerIndexSeekCount()
        SELECT Id FROM rm_range WHERE Note = 'b' INTO CURSOR rm_unindexed
        VerifyIndexEqualitySeek(seeksBefore, FALSE)
        VerifyTable(1, "Unindexed column should return exact row without index seek", TRUE, {{2}})

        // Direct bitmap DbGoto skip must honor SET DELETED ON.
        DbSelectArea("rm_range")
        GO 2
        __DbDelete()
        SetDeleted(TRUE)
        SELECT Id FROM rm_range WHERE KeyVal = 20 INTO CURSOR rm_del_skip
        VerifyTable(1, "Direct bitmap DbGoto scan must respect SET DELETED ON", TRUE, {{3}})
        SetDeleted(oldDeleted)

        // 4. UNIQUE index must be rejected by SqlIndexHelper so duplicates are never dropped.
        CREATE CURSOR rm_uniq (Id I, DupKey I)
        INSERT INTO rm_uniq VALUES (1, 10)
        INSERT INTO rm_uniq VALUES (2, 10)
        INSERT INTO rm_uniq VALUES (3, 20)
        DbSelectArea("rm_uniq")
        IF !DbCreateOrder("UniqTag",, "DupKey", NIL, TRUE)
            THROW Exception{"Failed to create UNIQUE index"}
        ENDIF
        OrdSetFocus("UniqTag")
        IF SqlIndexHelper.FindSimpleFieldOrder("rm_uniq", "DupKey", FALSE) != 0
            THROW Exception{"SqlIndexHelper must reject UNIQUE indexes"}
        ENDIF
        OrdSetFocus(0)
        SELECT Id FROM rm_uniq WHERE DupKey = 10 ORDER BY Id INTO CURSOR rm_uniq_res
        VerifyTable(2, "UNIQUE index rejection must preserve all duplicate rows", TRUE, {{1}, {2}})

        // 5. INTEGER AUTOINC primary keys must be eligible for hash joins.
        CREATE CURSOR rm_auto_parent (Id I AUTOINC, Name C(10), Tag C(4))
        CREATE CURSOR rm_auto_child (ParentId I, Val I)
        INSERT INTO rm_auto_parent(Name, Tag) VALUES ("P1", "A")
        INSERT INTO rm_auto_parent(Name, Tag) VALUES ("P2", "B")
        INSERT INTO rm_auto_child VALUES (1, 100)
        INSERT INTO rm_auto_child VALUES (2, 200)
        FOR VAR extra := 10 TO 16
            INSERT INTO rm_auto_child VALUES (extra, 0)
        NEXT
        LOCAL hashBefore := SqlOptimizationCount("HashJoins") AS INT
        SELECT p.Name, c.Val FROM rm_auto_parent p INNER JOIN rm_auto_child c ON p.Id = c.ParentId ORDER BY p.Id INTO CURSOR rm_auto_join
        VerifySqlOptimization("HashJoins", hashBefore)
        VerifyTable(2, "INTEGER AUTOINC primary keys should participate in hash joins", TRUE, {{"P1", 100}, {"P2", 200}})

        // 6. Single-compile grouped expression evaluation over 150 distinct groups (including apostrophes).
        CREATE CURSOR rm_grp_perf (GrpKey C(15), Val I)
        FOR LOCAL g := 1 AS INT TO 150
            LOCAL lbl := IIF(g % 2 == 0, "O'Grp" + AllTrim(Str(g)), "Grp" + AllTrim(Str(g))) AS STRING
            INSERT INTO rm_grp_perf VALUES (lbl, g)
            INSERT INTO rm_grp_perf VALUES (lbl, g * 2)
        NEXT
        SELECT GrpKey, SUM(Val) AS TotalVal, COUNT(*) AS Cnt ;
            FROM rm_grp_perf GROUP BY GrpKey HAVING SUM(Val) >= 30 ORDER BY TotalVal DESC INTO CURSOR rm_grp_res
        VerifyTable(141, "Single-compile grouped evaluation should handle 150 groups with apostrophes accurately", TRUE)
    FINALLY
        SetDeleted(oldDeleted)
        FOREACH VAR a IN <STRING>{"rm_range", "rm_uniq", "rm_auto_parent", "rm_auto_child", "rm_grp_perf"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestIndexedCurrencyAndDateTimeKeys() AS VOID
    CREATE CURSOR SqlTypedKeys (Id I, Amount Y NULL, Moment T NULL)
    INDEX ON Amount TAG SqlAmount
    INSERT INTO SqlTypedKeys VALUES (1, 1.125, DATETIME(2024, 1, 2, 0, 0, 0))
    INSERT INTO SqlTypedKeys VALUES (2, 1.125, DATETIME(2024, 1, 2, 12, 0, 0))
    INSERT INTO SqlTypedKeys VALUES (3, 1.125, DATETIME(2024, 1, 2, 12, 0, 0))
    INSERT INTO SqlTypedKeys VALUES (4, NULL, NULL)
    INSERT INTO SqlTypedKeys VALUES (5, 1.1251, DATETIME(2024, 1, 2, 12, 0, 1))
    SELECT SqlTypedKeys
    INDEX ON Moment TAG SqlMoment
    INSERT INTO SqlTypedKeys VALUES (6, -1.125, DATETIME(2024, 1, 1, 23, 59, 59))
    SELECT SqlTypedKeys
    REINDEX

    VAR tablePath := (STRING)DbInfo(DBI_FULLPATH)
    DbInfo(DBI_ISTEMPORARY, FALSE)
    USE IN SqlTypedKeys
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "SqlTypedKeys", FALSE, FALSE))
    DbInfo(DBI_ISTEMPORARY, TRUE)

    SET ORDER TO TAG SqlAmount
    DbGoTop()
    Xunit.Assert.Equal(4, (INT)FieldGet(1))
    DbSkip()
    Xunit.Assert.Equal(6, (INT)FieldGet(1))
    Xunit.Assert.Equal(-1.125m, (System.Decimal)FieldGet(2))
    Xunit.Assert.True(DbSeek(-1.125m))
    Xunit.Assert.Equal(6, (INT)FieldGet(1))
    Xunit.Assert.True(DbSeek(1.125m))
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    DbSkip()
    Xunit.Assert.Equal(2, (INT)FieldGet(1))
    Xunit.Assert.False(DbSeek(1.0m, TRUE))
    Xunit.Assert.Equal(1, (INT)FieldGet(1))

    SET ORDER TO TAG SqlMoment
    Xunit.Assert.True(DbSeek(DateTime{2024, 1, 2, 12, 0, 0}))
    Xunit.Assert.Equal(2, (INT)FieldGet(1))
    DbSkip()
    Xunit.Assert.Equal(3, (INT)FieldGet(1))
    Xunit.Assert.False(DbSeek(DateTime{2024, 1, 2, 11, 59, 59}, TRUE))
    Xunit.Assert.Equal(2, (INT)FieldGet(1))

    DbGoTo(6)
    FieldPut(2, -1.1251m)
    FieldPut(3, DateTime{2024, 1, 1, 23, 59, 58})
    SET ORDER TO TAG SqlAmount
    Xunit.Assert.False(DbSeek(-1.125m))
    Xunit.Assert.True(DbSeek(-1.1251m))
    Xunit.Assert.Equal(6, (INT)FieldGet(1))
    SET ORDER TO TAG SqlMoment
    Xunit.Assert.True(DbSeek(DateTime{2024, 1, 1, 23, 59, 58}))
    Xunit.Assert.Equal(6, (INT)FieldGet(1))

    SELECT Id FROM SqlTypedKeys WHERE Amount = 1.125 ORDER BY Id
    VerifyTable(3, "Currency index candidates preserve duplicates and exact fractions", TRUE, {{1}, {2}, {3}})
    SELECT Id FROM SqlTypedKeys WHERE Moment = DATETIME(2024, 1, 2, 12, 0, 0) ORDER BY Id
    VerifyTable(2, "DateTime index candidates preserve duplicate timestamps and time of day", TRUE, {{2}, {3}})
    SELECT Id FROM SqlTypedKeys WHERE Amount IS NULL AND Moment IS NULL ORDER BY Id
    VerifyTable(1, "Nullable index keys preserve the SQL NULL row", TRUE, {{4}})
    RETURN

FUNCTION TestDateIndexWithDateTimeBounds() AS VOID
    VAR enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
    VAR savedDeleted := SetDeleted()
    TRY
        CREATE CURSOR date_bounds (Id I, DayVal D NULL, Marked L)
        INSERT INTO date_bounds VALUES (1, {^2024-01-01}, .F.)
        INSERT INTO date_bounds VALUES (2, {^2024-01-02}, .F.)
        INSERT INTO date_bounds VALUES (3, {^2024-01-02}, .F.)
        INSERT INTO date_bounds VALUES (4, {^2024-01-03}, .F.)
        INSERT INTO date_bounds VALUES (5, SToD(""), .F.)
        INSERT INTO date_bounds VALUES (6, .NULL., .F.)
        INSERT INTO date_bounds VALUES (7, {^2024-01-02}, .F.)
        DELETE FROM date_bounds WHERE Id = 7
        Xunit.Assert.Equal(1, (INT)_TALLY)
        DbSelectArea("date_bounds")
        SetDeleted(TRUE)
        IF !DbCreateOrder("DayTag",, "DayVal")
            THROW Exception{"Failed to create Date boundary order"}
        ENDIF

        FOR LOCAL pass := 1 AS INT TO 2
            DbSelectArea("date_bounds")
            OrdDescend("DayTag",, pass == 2)
            OrdSetFocus(0)

            FOREACH VAR predicate IN <STRING>{ ;
                "DayVal <= {^2024-01-02} AND DayVal < {^2024-01-02 12:00:00}", ;
                "DayVal < {^2024-01-02 12:00:00} AND DayVal <= {^2024-01-02}"}
                VAR before := QueryOptimizerDiagnostic("IndexEqualitySeeks")
                SELECT Id FROM date_bounds WHERE &predicate ORDER BY Id INTO CURSOR date_bounds_res
                VerifyTable(4, predicate, TRUE, {{1}, {2}, {3}, {5}})
                VerifyIndexEqualitySeek(before, enabled)
            NEXT

            VAR boundedBefore := QueryOptimizerDiagnostic("BoundedRangeScans")
            SELECT Id FROM date_bounds WHERE DayVal BETWEEN {^2024-01-02 12:00:00} AND {^2024-01-03} ;
                ORDER BY Id INTO CURSOR date_bounds_res
            VerifyTable(1, "BETWEEN excludes midnight below the lower bound", TRUE, {{4}})
            Xunit.Assert.Equal(enabled, QueryOptimizerDiagnostic("BoundedRangeScans") > boundedBefore)

            VAR seekBefore := QueryOptimizerDiagnostic("IndexEqualitySeeks")
            SELECT Id FROM date_bounds WHERE {^2024-01-02 12:00:00} <= DayVal INTO CURSOR date_bounds_res
            VerifyTable(1, "Reversed lower bound excludes the boundary date", TRUE, {{4}})
            VerifyIndexEqualitySeek(seekBefore, enabled)

            SELECT Id FROM date_bounds WHERE DayVal == {^2024-01-02 12:00:00} INTO CURSOR date_bounds_res
            VerifyTable(0, "A Date cannot equal noon", TRUE)
            VAR inBefore := QueryOptimizerDiagnostic("InListSeeks")
            SELECT Id FROM date_bounds WHERE DayVal IN ({^2024-01-02 00:00:00}, {^2024-01-03 12:00:00}, .NULL.) ;
                ORDER BY Id INTO CURSOR date_bounds_res
            VerifyTable(2, "IN skips noon keys and keeps both midnight duplicates", TRUE, {{2}, {3}})
            Xunit.Assert.Equal(enabled, QueryOptimizerDiagnostic("InListSeeks") > inBefore)
        NEXT

        UPDATE date_bounds SET Marked = .T. WHERE DayVal >= {^2024-01-02} AND DayVal < {^2024-01-02 12:00:00}
        Xunit.Assert.Equal(2, (INT)_TALLY)
        SELECT Id FROM date_bounds WHERE Marked ORDER BY Id INTO CURSOR date_bounds_res
        VerifyTable(2, "UPDATE marks the two visible boundary rows", TRUE, {{2}, {3}})
    FINALLY
        IF Used("date_bounds_res")
            USE IN date_bounds_res
        ENDIF
        IF Used("date_bounds")
            USE IN date_bounds
        ENDIF
        SetDeleted(savedDeleted)
    END TRY
    RETURN

FUNCTION TestBetweenAndBoundedRangeOptimization() AS VOID
    LOCAL enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled() AS LOGIC
    LOCAL savedAnsi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) AS LOGIC
    LOCAL oldDeleted := SetDeleted() AS LOGIC
    CREATE CURSOR rm_between (Id I, Score I NULL, Amount N(8,2) NULL, DayVal D NULL, Name C(8))
    TRY
        RuntimeState.SetValue(Set.SqlAnsi, TRUE)
        INSERT INTO rm_between VALUES (1, 10, 10.50, {^2024-01-01}, "Alpha")
        INSERT INTO rm_between VALUES (2, 20, 20.50, {^2024-01-05}, "Beta")
        INSERT INTO rm_between VALUES (3, 20, 20.50, {^2024-01-05}, "Beta")
        INSERT INTO rm_between VALUES (4, 30, 30.50, {^2024-01-10}, "Gamma")
        INSERT INTO rm_between VALUES (5, 40, 40.50, {^2024-01-15}, "Delta")
        INSERT INTO rm_between VALUES (6, .NULL., .NULL., .NULL., "Epsilon")

        DbSelectArea("rm_between")
        IF !DbCreateOrder("ScoreTag",, "Score") .OR. !DbCreateOrder("AmtTag",, "Amount") .OR. ;
           !DbCreateOrder("DayTag",, "DayVal") .OR. !DbCreateOrder("NameTag",, "Name")
            THROW Exception{"Failed to create BETWEEN test orders"}
        ENDIF

        FOR LOCAL pass := 1 AS INT TO 2
            LOCAL isDesc := (pass == 2) AS LOGIC
            DbSelectArea("rm_between")
            OrdDescend("ScoreTag",, isDesc)
            OrdDescend("AmtTag",, isDesc)
            OrdDescend("DayTag",, isDesc)
            OrdDescend("NameTag",, isDesc)
            OrdSetFocus(0)

            // Inclusive BETWEEN across duplicate boundary (Score 20..30).
            LOCAL boundedBefore := QueryOptimizerDiagnostic("BoundedRangeScans") AS INT
            SELECT Id FROM rm_between WHERE Score BETWEEN 20 AND 30 ORDER BY Id INTO CURSOR rm_bt_res
            VerifyTable(3, "BETWEEN Score 20..30 (desc=" + isDesc:ToString() + ")", TRUE, {{2}, {3}, {4}})
            IF (QueryOptimizerDiagnostic("BoundedRangeScans") > boundedBefore) != enabled
                THROW Exception{"Expected BoundedRangeScans activation for BETWEEN Score"}
            ENDIF

            boundedBefore := QueryOptimizerDiagnostic("BoundedRangeScans")
            sElEcT Id fRoM rm_between wHeRe bEtWeEn(Score, 20, 30) aNd Id <> 3 ORDER BY Id INTO CURSOR rm_bt_res
            VerifyTable(2, "BETWEEN() shares the bounded range and rechecks the predicate", TRUE, {{2}, {4}})
            IF (QueryOptimizerDiagnostic("BoundedRangeScans") > boundedBefore) != enabled
                THROW Exception{"Expected BoundedRangeScans activation for BETWEEN()"}
            ENDIF

            // Inverted BETWEEN returns 0 rows without scanning index entries.
            boundedBefore := QueryOptimizerDiagnostic("BoundedRangeScans")
            LOCAL scannedBefore := QueryOptimizerDiagnostic("IndexRangeEntriesScanned") AS INT
            SELECT Id FROM rm_between WHERE Score BETWEEN 40 AND 10 ORDER BY Id INTO CURSOR rm_bt_res
            VerifyTable(0, "Inverted BETWEEN must return 0 rows (desc=" + isDesc:ToString() + ")", TRUE)
            IF enabled .AND. (QueryOptimizerDiagnostic("BoundedRangeScans") <= boundedBefore .OR. ;
                QueryOptimizerDiagnostic("IndexRangeEntriesScanned") != scannedBefore)
                THROW Exception{"Inverted BETWEEN should short-circuit with 0 scanned entries"}
            ENDIF

            // Degenerate point BETWEEN (20..20) uses equality seek.
            boundedBefore := QueryOptimizerDiagnostic("BoundedRangeScans")
            SELECT Id FROM rm_between WHERE Score BETWEEN 20 AND 20 ORDER BY Id INTO CURSOR rm_bt_res
            VerifyTable(2, "Point BETWEEN 20..20 (desc=" + isDesc:ToString() + ")", TRUE, {{2}, {3}})
            IF (QueryOptimizerDiagnostic("BoundedRangeScans") > boundedBefore) != enabled
                THROW Exception{"Expected BoundedRangeScans for point BETWEEN"}
            ENDIF

            // BETWEEN on Numeric, Date, and Character columns.
            SELECT Id FROM rm_between WHERE Amount BETWEEN 15.00 AND 35.00 ORDER BY Id INTO CURSOR rm_bt_res
            VerifyTable(3, "BETWEEN Numeric (desc=" + isDesc:ToString() + ")", TRUE, {{2}, {3}, {4}})

            SELECT Id FROM rm_between WHERE DayVal BETWEEN {^2024-01-04} AND {^2024-01-12} ORDER BY Id INTO CURSOR rm_bt_res
            VerifyTable(3, "BETWEEN Date (desc=" + isDesc:ToString() + ")", TRUE, {{2}, {3}, {4}})

            RuntimeState.SetValue(Set.SqlAnsi, TRUE)
            SELECT Id FROM rm_between WHERE Name BETWEEN 'Beta' AND 'Delta' ORDER BY Id INTO CURSOR rm_bt_res
            VerifyTable(3, "BETWEEN Character ANSI ON (desc=" + isDesc:ToString() + ")", TRUE, {{2}, {3}, {5}})

            RuntimeState.SetValue(Set.SqlAnsi, FALSE)
            SELECT Id FROM rm_between WHERE Name BETWEEN 'Beta' AND 'Gamma' ORDER BY Id INTO CURSOR rm_bt_res
            VerifyTable(5, "BETWEEN Character ANSI OFF (desc=" + isDesc:ToString() + ")", TRUE, {{2}, {3}, {4}, {5}, {6}})
            RuntimeState.SetValue(Set.SqlAnsi, TRUE)

            // NOT BETWEEN and NULL bounds must preserve exact 3-valued SQL semantics.
            SELECT Id FROM rm_between WHERE Score NOT BETWEEN 20 AND 30 ORDER BY Id INTO CURSOR rm_bt_res
            VerifyTable(2, "NOT BETWEEN excludes NULLs (desc=" + isDesc:ToString() + ")", TRUE, {{1}, {5}})

            SELECT Id FROM rm_between WHERE Score BETWEEN .NULL. AND 30 ORDER BY Id INTO CURSOR rm_bt_res
            VerifyTable(0, "BETWEEN with NULL bound must return 0 rows", TRUE)
        NEXT

        SELECT BETWEEN(Score, .NULL., 20) AS InRange FROM rm_between WHERE Id IN (1, 4, 6) ORDER BY Id INTO CURSOR rm_bt_res
        VerifyTable(3, "BETWEEN() projection preserves false and NULL", TRUE, {{.NULL.}, {FALSE}, {.NULL.}})
        SELECT Id FROM rm_between WHERE NOT BETWEEN(Score, 20, 30) ORDER BY Id INTO CURSOR rm_bt_res
        VerifyTable(2, "NOT BETWEEN() excludes unknown comparisons", TRUE, {{1}, {5}})

        FOR LOCAL ansiMode := 0 AS INT TO 1
            VAR expected := IIF(ansiMode == 0, 6, 0)
            RuntimeState.SetValue(Set.SqlAnsi, ansiMode == 1)
            SELECT Id FROM rm_between WHERE BETWEEN('abc', 'a', 'ab') INTO CURSOR rm_bt_res
            VerifyTable(expected, "BETWEEN() uses SQL ANSI character comparison", TRUE)
            SELECT Id FROM rm_between WHERE 'abc' BETWEEN 'a' AND 'ab' INTO CURSOR rm_bt_res
            VerifyTable(expected, "BETWEEN clause shares SQL ANSI character comparison", TRUE)
        NEXT
        SELECT Id FROM rm_between WHERE BETWEEN(DayVal, {^2024-01-05 00:00:00}, {^2024-01-05 23:59:59}) ;
            ORDER BY Id INTO CURSOR rm_bt_res
        VerifyTable(2, "BETWEEN() compares Date to DateTime", TRUE, {{2}, {3}})

        SELECT 'MiXeD' AS Label FROM rm_between WHERE bEtWeEn(Id, 1, 1) INTO CURSOR rm_bt_res
        VerifyTable(1, "Mixed-case function lookup leaves literal contents intact", TRUE, {{"MiXeD"}})
        FOREACH VAR invalidPredicate IN <STRING>{"BETWEEN(1, '0', '2')", "1 BETWEEN '0' AND '2'"}
            LOCAL rejected := FALSE AS LOGIC
            TRY
                SELECT Id FROM rm_between WHERE &invalidPredicate INTO CURSOR rm_bt_res
            CATCH
                rejected := TRUE
            END TRY
            Xunit.Assert.True(rejected)
        NEXT

        CREATE CURSOR between_update (Id I, Qty I NULL, InRange L NULL)
        INSERT INTO between_update VALUES (1, 3, .NULL.)
        INSERT INTO between_update VALUES (2, 1, .NULL.)
        UPDATE between_update SET InRange = bEtWeEn(Qty, .NULL., 2) WHERE BETWEEN(Id, 1, 2)
        Xunit.Assert.Equal(2, (INT)_TALLY)
        SELECT InRange FROM between_update ORDER BY Id INTO CURSOR rm_bt_res
        VerifyTable(2, "UPDATE SET BETWEEN() keeps false and NULL", TRUE, {{FALSE}, {.NULL.}})

        // Bounded AND range collapse: verify O(log N + K) entry count on a 1000-row table.
        CREATE CURSOR rm_bound_big (Id I, Cat I, Score I)
        FOR LOCAL r := 1 AS INT TO 1000
            INSERT INTO rm_bound_big VALUES (r, r % 10, r)
        NEXT
        DbSelectArea("rm_bound_big")
        IF !DbCreateOrder("CatTag",, "Cat") .OR. !DbCreateOrder("ScoreTag",, "Score")
            THROW Exception{"Failed to create bounded AND test orders"}
        ENDIF
        OrdSetFocus(0)

        LOCAL bounded := QueryOptimizerDiagnostic("BoundedRangeScans") AS INT
        LOCAL scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned") AS INT
        LOCAL seeks := QueryOptimizerIndexSeekCount() AS INT
        SELECT Id FROM rm_bound_big WHERE Score >= 500 AND Score <= 509 ORDER BY Id INTO CURSOR rm_bt_res
        VerifyTable(10, "Bounded AND >= AND <= must return 10 rows", TRUE)
        IF enabled
            IF QueryOptimizerDiagnostic("BoundedRangeScans") - bounded != 1
                THROW Exception{"Score >= 500 AND Score <= 509 must collapse into 1 bounded range scan"}
            ENDIF
            IF QueryOptimizerIndexSeekCount() - seeks != 1
                THROW Exception{"Collapsed bounded AND range must execute 1 seek, not 2"}
            ENDIF
            LOCAL deltaScanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned") - scanned AS INT
            IF deltaScanned > 12
                THROW Exception{i"Bounded range scanned too many entries ({deltaScanned}); expected O(K)"}
            ENDIF
        ENDIF

        // Strict exclusive bounds (> AND <) and 3-way AND with another indexed column.
        bounded := QueryOptimizerDiagnostic("BoundedRangeScans")
        scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
        SELECT Id FROM rm_bound_big WHERE Cat = 2 AND Score > 500 AND Score < 515 ORDER BY Id INTO CURSOR rm_bt_res
        VerifyTable(2, "3-way AND with collapsed strict bounded range", TRUE, {{502}, {512}})
        IF enabled
            IF QueryOptimizerDiagnostic("BoundedRangeScans") - bounded != 1
                THROW Exception{"3-way AND must collapse Score > 500 AND Score < 515 into 1 bounded scan"}
            ENDIF
            IF QueryOptimizerDiagnostic("IndexRangeEntriesScanned") - scanned > 16
                THROW Exception{"3-way bounded range scanned too many entries"}
            ENDIF
        ENDIF

        // SET DELETED ON with BETWEEN.
        DbSelectArea("rm_between")
        OrdDescend("ScoreTag",, FALSE)
        GO 2
        __DbDelete()
        SetDeleted(TRUE)
        SELECT Id FROM rm_between WHERE Score BETWEEN 20 AND 30 ORDER BY Id INTO CURSOR rm_bt_res
        VerifyTable(2, "BETWEEN must honor SET DELETED ON", TRUE, {{3}, {4}})
        SetDeleted(oldDeleted)

        // Multi-table interleaved AND range collapsing.
        CREATE CURSOR rm_bt_other (TagId I)
        INSERT INTO rm_bt_other VALUES (1)
        SELECT b.Id FROM rm_between b, rm_bt_other o WHERE b.Score >= 20 AND o.TagId = 1 AND b.Score <= 30 ORDER BY b.Id INTO CURSOR rm_bt_res
        VerifyTable(3, "Multi-table interleaved bounded range", TRUE, {{2}, {3}, {4}})
    FINALLY
        SetDeleted(oldDeleted)
        RuntimeState.SetValue(Set.SqlAnsi, savedAnsi)
        FOREACH VAR a IN <STRING>{"rm_bt_res", "rm_between", "rm_bound_big", "rm_bt_other"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestExactBitmapPlans() AS VOID
    VAR savedOptimize := RuntimeState.Optimize
    VAR savedDeleted := SetDeleted()
    VAR expected := IIF(EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), 1, 0)
    CREATE CURSOR exact_rows (Id I, Units I NULL, Extra I, Label C(3))
    TRY
        SET OPTIMIZE ON
        SetDeleted(FALSE)
        IF !DbCreateOrder("IdTag",, "Id") .OR. !DbCreateOrder("UnitsTag",, "Units") .OR. !DbCreateOrder("LblTag",, "Label")
            THROW Exception{"Could not create exact bitmap test orders"}
        ENDIF
        OrdSetFocus(0)
        VAR plans := SqlOptimizationCount("ExactBitmapPlans")
        SELECT Id FROM exact_rows WHERE Id = 1 INTO CURSOR exact_result
        VerifyTable(0, "Empty indexed source", TRUE)
        Xunit.Assert.Equal(expected, SqlOptimizationCount("ExactBitmapPlans") - plans)

        INSERT INTO exact_rows VALUES (1, 30, 0, "BCD")
        INSERT INTO exact_rows VALUES (2, 20, 0, "ABD")
        INSERT INTO exact_rows VALUES (3, 20, 1, "ABC")
        INSERT INTO exact_rows VALUES (4, .NULL., 1, "BCD")
        INSERT INTO exact_rows VALUES (5, 10, 0, "BCD")
        DbSelectArea("exact_rows")
        DbGoTop()
        FOREACH VAR predicate IN <STRING>{"Units = 20", "20 == Units", "10 < Units AND 30 > Units", ;
            "Units >= 10 AND Units >= 20 AND Units < 30", "Units BETWEEN 20 AND 20", ;
            "Units IN (20, 20, .NULL.)", "Units BETWEEN 10 AND 20 AND Id <= 3"}
            VAR before := SqlOptimizationCount("ExactBitmapPlans")
            SELECT Id FROM exact_rows WHERE &predicate INTO CURSOR exact_result
            VerifyTable(2, predicate, TRUE, {{2}, {3}})
            Xunit.Assert.Equal(expected, SqlOptimizationCount("ExactBitmapPlans") - before)
        NEXT

        plans := SqlOptimizationCount("ExactBitmapPlans")
        SELECT Id FROM exact_rows WHERE Units IS NULL OR Units <= 10 INTO CURSOR exact_result
        VerifyTable(2, "Both OR arms have exact bitmaps", TRUE, {{4}, {5}})
        SELECT Id FROM exact_rows WHERE Units = 99 INTO CURSOR exact_result
        VerifyTable(0, "An indexed miss is exact", TRUE)
        SELECT Id FROM exact_rows WHERE Id > 0 INTO CURSOR exact_result
        VerifyTable(5, "An exact predicate may match every row", TRUE, {{1}, {2}, {3}, {4}, {5}})
        Xunit.Assert.Equal(3 * expected, SqlOptimizationCount("ExactBitmapPlans") - plans)

        VAR ordered := SqlOptimizationCount("IndexOrderedPlans")
        SELECT Id FROM exact_rows WHERE Id > 0 ORDER BY Units DESC INTO CURSOR exact_result
        VerifySqlOptimization("IndexOrderedPlans", ordered)
        VerifyTable(5, "All-match bitmap preserves ordered traversal", TRUE, {{1}, {2}, {3}, {5}, {4}})
        VAR topPlans := SqlOptimizationCount("IndexOrderedTopPlans")
        VAR visits := SqlOptimizationCount("IndexOrderedTopRows")
        SELECT TOP 1 Id FROM exact_rows WHERE Id > 0 ORDER BY Id INTO CURSOR exact_result
        VerifySqlOptimization("IndexOrderedTopPlans", topPlans)
        VerifyTable(1, "All-match bitmap preserves indexed TOP", TRUE, {{1}})
        Xunit.Assert.Equal(2 * expected, SqlOptimizationCount("IndexOrderedTopRows") - visits)
        SELECT TOP 2 Id FROM exact_rows WHERE Id > 0 ORDER BY Units DESC INTO CURSOR exact_result
        VerifyTable(3, "All-match bitmap preserves cutoff ties", TRUE, {{1}, {2}, {3}})
        Xunit.Assert.Equal(2 * expected, SqlOptimizationCount("IndexOrderedTopPlans") - topPlans)

        plans := SqlOptimizationCount("ExactBitmapPlans")
        FOREACH VAR predicate IN <STRING>{"Units = 20 AND Extra = 1", "Extra = 1 AND Units = 20", ;
            "(Units = 20 AND Extra = 1) OR Id > 9", "Label LIKE 'A_C'"}
            SELECT Id FROM exact_rows WHERE &predicate INTO CURSOR exact_result
            VerifyTable(1, predicate, TRUE, {{3}})
        NEXT
        VAR partial := SqlOptimizationCount("PartialBitmapPlans")
        SELECT COUNT(*) FROM exact_rows WHERE Units >= 10 AND Extra = 1 AND Units < 30 INTO CURSOR exact_result
        VerifyTable(1, "Merged exact bounds with a residual", TRUE, {{1}})
        SELECT Id FROM exact_rows WHERE (Units = 20 AND Extra = 1 OR Units = 10) AND Id <= 4 INTO CURSOR exact_result
        VerifyTable(1, "Partially covered OR remains intact", TRUE, {{3}})
        SELECT Id FROM exact_rows WHERE (Units IS NULL OR Units = 20) AND Extra = 1 INTO CURSOR exact_result
        VerifyTable(2, "Fully covered OR inside AND", TRUE, {{3}, {4}})
        SELECT Id FROM exact_rows WHERE Id >= 2 AND (Extra = 1 AND (Units = 20 AND Label LIKE "A_C")) INTO CURSOR exact_result
        VerifyTable(1, "Multiple residual terms", TRUE, {{3}})
        SELECT (SELECT COUNT(*) FROM exact_rows WHERE Units = 20 AND Extra = 1) AS Hits ;
            FROM exact_rows s WHERE s.Extra = 0 AND s.Label = "BCD" INTO CURSOR exact_result
        VerifyTable(2, "Partial scalar COUNT keeps the residual", TRUE, {{1}, {1}})
        SELECT Id FROM exact_rows WHERE Extra = 0 AND Id IN (SELECT Id FROM exact_rows WHERE Id > 0 AND Units + 1 <= 21) ;
            INTO CURSOR exact_result
        VerifyTable(2, "All-match candidates keep the nullable IN subquery residual", TRUE, {{2}, {5}})
        Xunit.Assert.Equal(6 * expected, SqlOptimizationCount("PartialBitmapPlans") - partial)

        partial := SqlOptimizationCount("PartialBitmapPlans")
        SELECT Id FROM exact_rows WHERE Units >= ABS(10) AND Units >= 20 AND Units < 30 INTO CURSOR exact_result
        VerifyTable(2, "Even a discarded range bound must be safe", TRUE, {{2}, {3}})
        SELECT Id FROM exact_rows WHERE Units = 20 AND SqlVolatileProbe(Extra) = 1 INTO CURSOR exact_result
        VerifyTable(1, "Volatile residual", TRUE, {{3}})
        Xunit.Assert.Equal(partial, SqlOptimizationCount("PartialBitmapPlans"))
        SELECT SqlVolatileProbe(Id) AS RowId FROM exact_rows WHERE Units = 20 INTO CURSOR exact_result
        VerifyTable(2, "Volatile projections require a residual check", TRUE, {{2}, {3}})
        SELECT TOP (SqlVolatileProbe(1)) Id FROM exact_rows WHERE Units = 20 ORDER BY Id INTO CURSOR exact_result
        VerifyTable(1, "Volatile TOP requires a residual check", TRUE, {{2}})
        SET OPTIMIZE OFF
        SELECT Id FROM exact_rows WHERE Units = 20 INTO CURSOR exact_result
        VerifyTable(2, "SET OPTIMIZE OFF retains WHERE evaluation", TRUE, {{2}, {3}})
        SET OPTIMIZE ON
        DbSelectArea("exact_rows")
        OrdSetFocus("UnitsTag")
        SELECT Id FROM exact_rows WHERE Id >= 2 INTO CURSOR exact_result
        VerifyTable(4, "Active order controls traversal", TRUE, {{4}, {5}, {2}, {3}})
        DbSelectArea("exact_rows")
        OrdSetFocus(0)
        DbSetFilter("Id >= 3")
        SELECT Id FROM exact_rows WHERE Units = 20 INTO CURSOR exact_result
        VerifyTable(1, "Active filter controls visibility", TRUE, {{3}})
        Xunit.Assert.Equal(plans, SqlOptimizationCount("ExactBitmapPlans"))

        DbSelectArea("exact_rows")
        DbClearFilter()
        DbGoto(2)
        __DbDelete()
        SetDeleted(TRUE)
        SELECT Id FROM exact_rows WHERE Units = 20 INTO CURSOR exact_result
        VerifyTable(1, "An exact bitmap respects SET DELETED ON", TRUE, {{3}})
        SetDeleted(FALSE)
        SELECT Id FROM exact_rows WHERE Units = 20 INTO CURSOR exact_result
        VerifyTable(2, "SET DELETED OFF restores deleted matches", TRUE, {{2}, {3}})
        Xunit.Assert.Equal(2 * expected, SqlOptimizationCount("ExactBitmapPlans") - plans)
    FINALLY
        RuntimeState.Optimize := savedOptimize
        SetDeleted(savedDeleted)
        IF Used("exact_result")
            USE IN exact_result
        ENDIF
        IF Used("exact_rows")
            USE IN exact_rows
        ENDIF
    END TRY
    RETURN

FUNCTION TestInListAndExactEqualityOptimization() AS VOID
    LOCAL enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled() AS LOGIC
    LOCAL savedAnsi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) AS LOGIC
    LOCAL oldDeleted := SetDeleted() AS LOGIC
    CREATE CURSOR rm_in_tbl (Id I, Cat I NULL, Amt N(8,2) NULL, DayVal D NULL, Label C(6))
    TRY
        RuntimeState.SetValue(Set.SqlAnsi, TRUE)
        INSERT INTO rm_in_tbl VALUES (1, 10, 1.50, {^2024-02-01}, "AB    ")
        INSERT INTO rm_in_tbl VALUES (2, 20, 2.50, {^2024-02-02}, "ABC   ")
        INSERT INTO rm_in_tbl VALUES (3, 20, 2.50, {^2024-02-02}, "AB    ")
        INSERT INTO rm_in_tbl VALUES (4, 30, 3.50, {^2024-02-03}, "XYZ   ")
        INSERT INTO rm_in_tbl VALUES (5, .NULL., .NULL., .NULL., "ZZZ   ")

        DbSelectArea("rm_in_tbl")
        IF !DbCreateOrder("CatTag",, "Cat") .OR. !DbCreateOrder("AmtTag",, "Amt") .OR. ;
           !DbCreateOrder("DayTag",, "DayVal") .OR. !DbCreateOrder("LblTag",, "Label")
            THROW Exception{"Failed to create IN / == test orders"}
        ENDIF
        OrdSetFocus(0)

        // Integer IN list with duplicates and NULL item: deduplicates seeks (only 2 seeks for 10, 20).
        LOCAL inBefore := QueryOptimizerDiagnostic("InListSeeks") AS INT
        LOCAL seeksBefore := QueryOptimizerIndexSeekCount() AS INT
        SELECT Id FROM rm_in_tbl WHERE Cat IN (10, 20, 20, .NULL.) ORDER BY Id INTO CURSOR rm_in_res
        VerifyTable(3, "Integer IN list with duplicate and NULL item", TRUE, {{1}, {2}, {3}})
        IF enabled
            IF QueryOptimizerDiagnostic("InListSeeks") - inBefore != 1
                THROW Exception{"Expected InListSeeks activation for Cat IN (...)"}
            ENDIF
            IF QueryOptimizerIndexSeekCount() - seeksBefore != 2
                THROW Exception{"Duplicate/NULL items in IN list should deduplicate to 2 seeks"}
            ENDIF
        ENDIF

        // All-NULL IN list returns 0 rows.
        inBefore := QueryOptimizerDiagnostic("InListSeeks")
        SELECT Id FROM rm_in_tbl WHERE Cat IN (.NULL.) ORDER BY Id INTO CURSOR rm_in_res
        VerifyTable(0, "All-NULL IN list must return 0 rows", TRUE)
        IF (QueryOptimizerDiagnostic("InListSeeks") > inBefore) != enabled
            THROW Exception{"Expected InListSeeks for all-NULL IN list"}
        ENDIF

        // NOT IN preserves 3-valued NULL semantics (falls back safely).
        SELECT Id FROM rm_in_tbl WHERE Cat NOT IN (10, 20) ORDER BY Id INTO CURSOR rm_in_res
        VerifyTable(1, "NOT IN excludes NULLs", TRUE, {{4}})
        SELECT Id FROM rm_in_tbl WHERE Cat NOT IN (10, .NULL.) ORDER BY Id INTO CURSOR rm_in_res
        VerifyTable(0, "NOT IN with NULL list entry returns 0 rows", TRUE)

        // Numeric and Date IN lists.
        inBefore := QueryOptimizerDiagnostic("InListSeeks")
        SELECT Id FROM rm_in_tbl WHERE Amt IN (1.50, 3.50) ORDER BY Id INTO CURSOR rm_in_res
        VerifyTable(2, "Numeric IN list", TRUE, {{1}, {4}})
        IF (QueryOptimizerDiagnostic("InListSeeks") > inBefore) != enabled
            THROW Exception{"Expected InListSeeks for numeric IN list"}
        ENDIF

        inBefore := QueryOptimizerDiagnostic("InListSeeks")
        SELECT Id FROM rm_in_tbl WHERE DayVal IN ({^2024-02-01}, {^2024-02-03}) ORDER BY Id INTO CURSOR rm_in_res
        VerifyTable(2, "Date IN list", TRUE, {{1}, {4}})
        IF (QueryOptimizerDiagnostic("InListSeeks") > inBefore) != enabled
            THROW Exception{"Expected InListSeeks for date IN list"}
        ENDIF

        // Character IN list under SET ANSI ON and OFF.
        RuntimeState.SetValue(Set.SqlAnsi, TRUE)
        inBefore := QueryOptimizerDiagnostic("InListSeeks")
        SELECT Id FROM rm_in_tbl WHERE Label IN ('AB', 'XYZ', 'TOOLONGVALUE') ORDER BY Id INTO CURSOR rm_in_res
        VerifyTable(3, "Character IN list under SET ANSI ON", TRUE, {{1}, {3}, {4}})
        IF (QueryOptimizerDiagnostic("InListSeeks") > inBefore) != enabled
            THROW Exception{"Expected InListSeeks for character IN list (ANSI ON)"}
        ENDIF

        RuntimeState.SetValue(Set.SqlAnsi, FALSE)
        inBefore := QueryOptimizerDiagnostic("InListSeeks")
        SELECT Id FROM rm_in_tbl WHERE Label IN ('AB') ORDER BY Id INTO CURSOR rm_in_res
        VerifyTable(3, "Character IN list under SET ANSI OFF preserves prefix matches", TRUE, {{1}, {2}, {3}})
        IF (QueryOptimizerDiagnostic("InListSeeks") > inBefore) != enabled
            THROW Exception{"Expected InListSeeks for character IN list (ANSI OFF)"}
        ENDIF

        // Exact equality (==) optimization on integer and character (including length mismatch).
        seeksBefore := QueryOptimizerIndexSeekCount()
        SELECT Id FROM rm_in_tbl WHERE Cat == 20 ORDER BY Id INTO CURSOR rm_in_res
        VerifyTable(2, "Exact equality == on integer", TRUE, {{2}, {3}})
        VerifyIndexEqualitySeek(seeksBefore, enabled)

        seeksBefore := QueryOptimizerIndexSeekCount()
        SELECT Id FROM rm_in_tbl WHERE Label == 'AB    ' ORDER BY Id INTO CURSOR rm_in_res
        VerifyTable(2, "Exact equality == on full-width character", TRUE, {{1}, {3}})
        VerifyIndexEqualitySeek(seeksBefore, enabled)

        SELECT Id FROM rm_in_tbl WHERE Label == 'AB' ORDER BY Id INTO CURSOR rm_in_res
        VerifyTable(2, "SQL == pads the shorter literal to C(6)", TRUE, {{1}, {3}})

        // Descending tag with IN list + SET DELETED ON.
        DbSelectArea("rm_in_tbl")
        OrdDescend("CatTag",, TRUE)
        GO 3
        __DbDelete()
        SetDeleted(TRUE)
        SELECT Id FROM rm_in_tbl WHERE Cat IN (10, 20) ORDER BY Id INTO CURSOR rm_in_res
        VerifyTable(2, "Descending IN list with SET DELETED ON", TRUE, {{1}, {2}})
    FINALLY
        SetDeleted(oldDeleted)
        RuntimeState.SetValue(Set.SqlAnsi, savedAnsi)
        FOREACH VAR a IN <STRING>{"rm_in_res", "rm_in_tbl"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestLikePrefixOptimization() AS VOID
    LOCAL enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled() AS LOGIC
    LOCAL oldDeleted := SetDeleted() AS LOGIC
    CREATE CURSOR rm_like_tbl (Id I, Code C(8))
    TRY
        INSERT INTO rm_like_tbl VALUES (1, "AAA100  ")
        INSERT INTO rm_like_tbl VALUES (2, "ABC001  ")
        INSERT INTO rm_like_tbl VALUES (3, "ABC002  ")
        INSERT INTO rm_like_tbl VALUES (4, "ABCZ99  ")
        INSERT INTO rm_like_tbl VALUES (5, "ABD001  ")
        INSERT INTO rm_like_tbl VALUES (6, "ZZZ001  ")

        DbSelectArea("rm_like_tbl")
        IF !DbCreateOrder("CodeTag",, "Code")
            THROW Exception{"Failed to create LIKE prefix test order"}
        ENDIF

        FOR LOCAL pass := 1 AS INT TO 2
            LOCAL isDesc := (pass == 2) AS LOGIC
            DbSelectArea("rm_like_tbl")
            OrdDescend("CodeTag",, isDesc)
            OrdSetFocus(0)

            LOCAL likeBefore := QueryOptimizerDiagnostic("LikePrefixSeeks") AS INT
            SELECT Id FROM rm_like_tbl WHERE Code LIKE 'ABC%' ORDER BY Id INTO CURSOR rm_like_res
            VerifyTable(3, "LIKE 'ABC%' prefix seek (desc=" + isDesc:ToString() + ")", TRUE, {{2}, {3}, {4}})
            IF (QueryOptimizerDiagnostic("LikePrefixSeeks") > likeBefore) != enabled
                THROW Exception{"Expected LikePrefixSeeks for LIKE 'ABC%'"}
            ENDIF

            // Prefix with additional wildcard/suffix rechecked by ThreeValueWhere.
            likeBefore := QueryOptimizerDiagnostic("LikePrefixSeeks")
            SELECT Id FROM rm_like_tbl WHERE Code LIKE 'ABC%99%' ORDER BY Id INTO CURSOR rm_like_res
            VerifyTable(1, "LIKE 'ABC%99%' prefix candidates + full recheck (desc=" + isDesc:ToString() + ")", TRUE, {{4}})
            IF (QueryOptimizerDiagnostic("LikePrefixSeeks") > likeBefore) != enabled
                THROW Exception{"Expected LikePrefixSeeks for LIKE 'ABC%99%'"}
            ENDIF

            // Prefix followed by single-char wildcard '_'.
            likeBefore := QueryOptimizerDiagnostic("LikePrefixSeeks")
            SELECT Id FROM rm_like_tbl WHERE Code LIKE 'ABC00_  ' ORDER BY Id INTO CURSOR rm_like_res
            VerifyTable(2, "LIKE 'ABC00_  ' (desc=" + isDesc:ToString() + ")", TRUE, {{2}, {3}})
            IF (QueryOptimizerDiagnostic("LikePrefixSeeks") > likeBefore) != enabled
                THROW Exception{"Expected LikePrefixSeeks for LIKE 'ABC00_  '"}
            ENDIF

            // Exact full-width LIKE without wildcards.
            likeBefore := QueryOptimizerDiagnostic("LikePrefixSeeks")
            SELECT Id FROM rm_like_tbl WHERE Code LIKE 'ABC001  ' ORDER BY Id INTO CURSOR rm_like_res
            VerifyTable(1, "Exact full-width LIKE (desc=" + isDesc:ToString() + ")", TRUE, {{2}})
            IF (QueryOptimizerDiagnostic("LikePrefixSeeks") > likeBefore) != enabled
                THROW Exception{"Expected LikePrefixSeeks for exact full-width LIKE"}
            ENDIF

            // Prefix miss (no matching keys).
            SELECT Id FROM rm_like_tbl WHERE Code LIKE 'ABM%' ORDER BY Id INTO CURSOR rm_like_res
            VerifyTable(0, "LIKE prefix miss (desc=" + isDesc:ToString() + ")", TRUE)

            // Prefix longer than field length returns 0 rows.
            likeBefore := QueryOptimizerDiagnostic("LikePrefixSeeks")
            SELECT Id FROM rm_like_tbl WHERE Code LIKE 'ABCDEFGHI%' ORDER BY Id INTO CURSOR rm_like_res
            VerifyTable(0, "LIKE prefix longer than C(8) returns 0 rows (desc=" + isDesc:ToString() + ")", TRUE)
            IF (QueryOptimizerDiagnostic("LikePrefixSeeks") > likeBefore) != enabled
                THROW Exception{"Expected LikePrefixSeeks short-circuit for overlong prefix"}
            ENDIF

            // Leading wildcard and NOT LIKE must fall back cleanly without using prefix seek.
            likeBefore := QueryOptimizerDiagnostic("LikePrefixSeeks")
            SELECT Id FROM rm_like_tbl WHERE Code LIKE '%001  ' ORDER BY Id INTO CURSOR rm_like_res
            VerifyTable(3, "Leading wildcard LIKE '%001  ' (desc=" + isDesc:ToString() + ")", TRUE, {{2}, {5}, {6}})
            SELECT Id FROM rm_like_tbl WHERE Code LIKE '_BC%' ORDER BY Id INTO CURSOR rm_like_res
            VerifyTable(3, "Leading underscore LIKE '_BC%' (desc=" + isDesc:ToString() + ")", TRUE, {{2}, {3}, {4}})
            SELECT Id FROM rm_like_tbl WHERE Code NOT LIKE 'ABC%' ORDER BY Id INTO CURSOR rm_like_res
            VerifyTable(3, "NOT LIKE 'ABC%' (desc=" + isDesc:ToString() + ")", TRUE, {{1}, {5}, {6}})
            IF QueryOptimizerDiagnostic("LikePrefixSeeks") != likeBefore
                THROW Exception{"Leading-wildcard and NOT LIKE must not invoke LikePrefixSeeks"}
            ENDIF
        NEXT

        // SET DELETED ON with LIKE prefix seek.
        DbSelectArea("rm_like_tbl")
        OrdDescend("CodeTag",, FALSE)
        GO 3
        __DbDelete()
        SetDeleted(TRUE)
        SELECT Id FROM rm_like_tbl WHERE Code LIKE 'ABC%' ORDER BY Id INTO CURSOR rm_like_res
        VerifyTable(2, "LIKE prefix must honor SET DELETED ON", TRUE, {{2}, {4}})
    FINALLY
        SetDeleted(oldDeleted)
        FOREACH VAR a IN <STRING>{"rm_like_res", "rm_like_tbl"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestIndexSafetyAndCoverageGuards() AS VOID
    TestIndexOrderFallbacks()
    LOCAL savedAnsi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) AS LOGIC
    TRY
        // 1. Custom index tag (DBOI_CUSTOM) must be rejected so unindexed rows are never dropped.
        CREATE CURSOR rm_custom_tbl (Id I, KeyVal I)
        INSERT INTO rm_custom_tbl VALUES (1, 10)
        INSERT INTO rm_custom_tbl VALUES (2, 20)
        DbSelectArea("rm_custom_tbl")
        IF !DbCreateOrder("CustomTag",, "KeyVal")
            THROW Exception{"Failed to create custom-tag test order"}
        ENDIF
        DbOrderInfo(DBOI_CUSTOM, "", 1, TRUE)
        IF SqlIndexHelper.FindSimpleFieldOrder("rm_custom_tbl", "KeyVal", FALSE) != 0
            THROW Exception{"SqlIndexHelper must reject custom (DBOI_CUSTOM) index tags"}
        ENDIF
        INSERT INTO rm_custom_tbl VALUES (3, 10)
        OrdSetFocus(0)
        LOCAL seeksBefore := QueryOptimizerIndexSeekCount() AS INT
        SELECT Id FROM rm_custom_tbl WHERE KeyVal = 10 ORDER BY Id INTO CURSOR rm_guard_res
        VerifyTable(2, "Custom tag fallback must not drop rows added after marking custom", TRUE, {{1}, {3}})
        VerifyIndexEqualitySeek(seeksBefore, FALSE)

        // 2. Non-nullable integer tag must NOT round fractional range boundary (Id > 42.6 must include 43!).
        CREATE CURSOR rm_int_frac (Id I)
        INSERT INTO rm_int_frac VALUES (42)
        INSERT INTO rm_int_frac VALUES (43)
        INSERT INTO rm_int_frac VALUES (44)
        DbSelectArea("rm_int_frac")
        IF !DbCreateOrder("IdTag",, "Id")
            THROW Exception{"Failed to create non-nullable integer test order"}
        ENDIF
        OrdSetFocus(0)
        seeksBefore := QueryOptimizerIndexSeekCount()
        SELECT Id FROM rm_int_frac WHERE Id > 42.6 ORDER BY Id INTO CURSOR rm_guard_res
        VerifyTable(2, "Non-nullable integer > 42.6 must include 43", TRUE, {{43}, {44}})
        VerifyIndexEqualitySeek(seeksBefore, FALSE)

        // 3. SET ANSI OFF empty-string equality must return every non-NULL row.
        CREATE CURSOR rm_ansi_empty (Id I, Label C(6))
        INSERT INTO rm_ansi_empty VALUES (1, "Alpha ")
        INSERT INTO rm_ansi_empty VALUES (2, "Beta  ")
        INSERT INTO rm_ansi_empty VALUES (3, "      ")
        DbSelectArea("rm_ansi_empty")
        IF !DbCreateOrder("LblTag",, "Label")
            THROW Exception{"Failed to create ANSI empty-string test order"}
        ENDIF
        OrdSetFocus(0)
        RuntimeState.SetValue(Set.SqlAnsi, FALSE)
        seeksBefore := QueryOptimizerIndexSeekCount()
        SELECT Id FROM rm_ansi_empty WHERE Label = '' ORDER BY Id INTO CURSOR rm_guard_res
        VerifyTable(3, "SET ANSI OFF Label = '' must return all non-NULL rows", TRUE, {{1}, {2}, {3}})
        VerifyIndexEqualitySeek(seeksBefore, FALSE)

        // 4. Unsupported indexed field types (Logical, nullable Character) and nonzero FLOATDELTA must fall back safely.
        LOCAL savedDelta := RuntimeState.FloatDelta AS REAL8
        CREATE CURSOR rm_guard_types (Id I, Flag L, NullLabel C(6) NULL, Qty N(8,2))
        TRY
            INSERT INTO rm_guard_types VALUES (1, .T., "Alpha ", 1.25)
            INSERT INTO rm_guard_types VALUES (2, .F., .NULL., 1.26)
            INSERT INTO rm_guard_types VALUES (3, .T., "Beta  ", 2.50)
            DbSelectArea("rm_guard_types")
            IF !DbCreateOrder("FlagTag",, "Flag") .OR. !DbCreateOrder("NullLblTag",, "NullLabel") .OR. ;
               !DbCreateOrder("QtyTag",, "Qty")
                THROW Exception{"Failed to create unsupported-type guard orders"}
            ENDIF
            OrdSetFocus(0)

            seeksBefore := QueryOptimizerIndexSeekCount()
            SELECT Id FROM rm_guard_types WHERE Flag = .T. ORDER BY Id INTO CURSOR rm_guard_res
            VerifyTable(2, "Logical indexed tag falls back safely", TRUE, {{1}, {3}})
            VerifyIndexEqualitySeek(seeksBefore, FALSE)

            seeksBefore := QueryOptimizerIndexSeekCount()
            SELECT Id FROM rm_guard_types WHERE NullLabel LIKE 'Alpha%' ORDER BY Id INTO CURSOR rm_guard_res
            VerifyTable(1, "Nullable Character LIKE falls back safely", TRUE, {{1}})
            VerifyIndexEqualitySeek(seeksBefore, FALSE)

            RuntimeState.FloatDelta := 0.02
            seeksBefore := QueryOptimizerIndexSeekCount()
            SELECT Id FROM rm_guard_types WHERE Qty BETWEEN 1.25 AND 1.25 ORDER BY Id INTO CURSOR rm_guard_res
            VerifyTable(2, "Nonzero FLOATDELTA BETWEEN falls back safely", TRUE, {{1}, {2}})
            VerifyIndexEqualitySeek(seeksBefore, FALSE)
        FINALLY
            RuntimeState.FloatDelta := savedDelta
        END TRY
    FINALLY
        RuntimeState.SetValue(Set.SqlAnsi, savedAnsi)
        FOREACH VAR a IN <STRING>{"rm_guard_res", "rm_custom_tbl", "rm_int_frac", "rm_ansi_empty", "rm_guard_types"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestIndexOrderFallbacks() AS VOID
    VAR plans := SqlOptimizationCount("IndexOrderedTopPlans")
    VAR orderedPlans := SqlOptimizationCount("IndexOrderedPlans")
    LOCAL sortedIds := {{1}, {2}, {3}, {4}, {5}} AS ARRAY
    VAR savedOptimize := RuntimeState.Optimize
    VAR savedDelta := RuntimeState.FloatDelta
    TRY
        SET OPTIMIZE ON
        CREATE CURSOR top_guard (Id I, Grp I, Label C(1), Qty N(6,2), Notes M NULL)
        INSERT INTO top_guard VALUES (3, 1, 'C', 3, .NULL.)
        INSERT INTO top_guard VALUES (1, 1, 'A', 1, 'first')
        INSERT INTO top_guard VALUES (2, 2, 'B', 2, .NULL.)
        INSERT INTO top_guard VALUES (4, 3, 'D', 4, .NULL.)
        INSERT INTO top_guard VALUES (5, 4, 'E', 5, .NULL.)
        SELECT top_guard
        INDEX ON Id TAG someids FOR Id > 1
        INDEX ON Grp TAG onegrp UNIQUE
        OrdSetFocus(0)
        SELECT TOP 1 Id FROM top_guard ORDER BY Id INTO CURSOR best
        VerifyTable(1, "Conditional tag omits the first row", TRUE, {{1}})
        SELECT TOP 1 Id FROM top_guard ORDER BY Grp INTO CURSOR best
        VerifyTable(2, "Unique tag omits ties", TRUE, {{3}, {1}})
        SELECT Id FROM top_guard ORDER BY Id INTO CURSOR best
        VerifyTable(5, "Conditional order", TRUE, sortedIds)
        SELECT Id FROM top_guard ORDER BY Grp INTO CURSOR best
        VerifyTable(5, "Unique order", TRUE, {{3}, {1}, {2}, {4}, {5}})

        SELECT top_guard
        INDEX ON Label TAG bylabel
        INDEX ON Qty TAG byqty
        INDEX ON Grp TAG bygrp
        INDEX ON Id TAG byid
        DbGoTo(4)
        SELECT TOP 1 Id FROM top_guard ORDER BY Grp INTO CURSOR best
        VerifyTable(2, "Active Id order determines the tie sequence", TRUE, {{1}, {3}})
        SELECT Id FROM top_guard ORDER BY Grp INTO CURSOR best
        VerifyTable(5, "Preserve the active order within ties", TRUE, {{1}, {3}, {2}, {4}, {5}})
        SELECT top_guard
        Xunit.Assert.Equal(4, (INT)RecNo())
        Xunit.Assert.True(String.Equals(OrdName(), "byid", StringComparison.OrdinalIgnoreCase))
        OrdScope(0, 3)
        SELECT TOP 1 Id FROM top_guard ORDER BY Id INTO CURSOR best
        VerifyTable(1, "Scoped order", TRUE, {{3}})
        SELECT Id FROM top_guard ORDER BY Id INTO CURSOR best
        VerifyTable(3, "Preserve scope", TRUE, {{3}, {4}, {5}})
        SELECT top_guard
        Xunit.Assert.Equal(3, (INT)OrdScope(0))
        OrdScope(0, NIL)
        OrdSetFocus(0)
        DbSetFilter("Id > 2")
        SELECT TOP 1 Id FROM top_guard ORDER BY Id INTO CURSOR best
        VerifyTable(1, "Filtered source", TRUE, {{3}})
        SELECT Id FROM top_guard ORDER BY Id INTO CURSOR best
        VerifyTable(3, "Preserve filter", TRUE, {{3}, {4}, {5}})
        SELECT top_guard
        DbClearFilter()

        VAR seeks := QueryOptimizerIndexSeekCount()
        SELECT TOP 1 Id FROM top_guard WHERE Id = 4 ORDER BY Grp INTO CURSOR best
        VerifyTable(1, "Keep selective bitmap", TRUE, {{4}})
        VerifyIndexEqualitySeek(seeks, EmbeddedSqlRuntimeOptions.OptimizationsEnabled())
        seeks := QueryOptimizerIndexSeekCount()
        SELECT Id FROM top_guard WHERE Id = 4 ORDER BY Grp INTO CURSOR best
        VerifyTable(1, "Keep selective bitmap without TOP", TRUE, {{4}})
        VerifyIndexEqualitySeek(seeks, EmbeddedSqlRuntimeOptions.OptimizationsEnabled())
        SELECT TOP 1 Id FROM top_guard ORDER BY Label INTO CURSOR best
        VerifyTable(1, "Character key", TRUE, {{1}})
        SELECT Id FROM top_guard ORDER BY Label INTO CURSOR best
        VerifyTable(5, "Character order", TRUE, sortedIds)
        SELECT TOP 1 Notes FROM top_guard ORDER BY Id INTO CURSOR best
        VerifyTable(1, "Memo projection", TRUE, {{"first"}})
        SELECT TOP 1 Id FROM top_guard WHERE Notes IS NULL ORDER BY Id INTO CURSOR best
        VerifyTable(1, "Memo predicate", TRUE, {{2}})
        SELECT Id FROM top_guard WHERE Notes IS NULL ORDER BY Id INTO CURSOR best
        VerifyTable(4, "Memo predicate without TOP", TRUE, {{2}, {3}, {4}, {5}})
        RuntimeState.FloatDelta := 0.02
        SELECT TOP 1 Id FROM top_guard ORDER BY Qty INTO CURSOR best
        VerifyTable(1, "Approximate comparison", TRUE, {{1}})
        SELECT Id FROM top_guard ORDER BY Qty INTO CURSOR best
        VerifyTable(5, "Approximate numeric order", TRUE, sortedIds)
        RuntimeState.FloatDelta := savedDelta
        SELECT DISTINCT TOP 1 Grp FROM top_guard ORDER BY Grp INTO CURSOR best
        VerifyTable(1, "DISTINCT", TRUE, {{1}})
        SELECT DISTINCT Grp FROM top_guard ORDER BY Grp INTO CURSOR best
        VerifyTable(4, "DISTINCT without TOP", TRUE, {{1}, {2}, {3}, {4}})
        SELECT TOP 20 PERCENT Id FROM top_guard ORDER BY Id INTO CURSOR best
        VerifyTable(1, "Percentage", TRUE, {{1}})
        SELECT TOP 1 Grp, COUNT(*) AS Total FROM top_guard GROUP BY Grp ORDER BY Grp INTO CURSOR best
        VerifyTable(1, "Aggregate", TRUE, {{1, 2}})
        SELECT Grp, COUNT(*) AS Total FROM top_guard GROUP BY Grp ORDER BY Grp INTO CURSOR best
        VerifyTable(4, "Ordered groups", TRUE, {{1,2}, {2,1}, {3,1}, {4,1}})
        SELECT TOP 1 Id FROM top_guard ORDER BY Grp, Id INTO CURSOR best
        VerifyTable(1, "Multiple keys", TRUE, {{1}})
        SELECT Id FROM top_guard ORDER BY Grp, Id INTO CURSOR best
        VerifyTable(5, "Second ordering key breaks ties", TRUE, {{1}, {3}, {2}, {4}, {5}})
        SELECT TOP 6 Id FROM top_guard ORDER BY Id INTO CURSOR best
        VerifyTable(5, "Limit exceeds row count", TRUE, sortedIds)

        VAR failure := Xunit.Assert.ThrowsAny<Error>({ =>
            SELECT TOP 1 CAST(SqlTopSortProbe(Id) AS I) AS Seen FROM top_guard ORDER BY Id INTO CURSOR best
        })
        Xunit.Assert.Contains("Sort error on row 5", failure:Message)
        Xunit.Assert.False(Used("best"))
        failure := Xunit.Assert.ThrowsAny<Error>({ =>
            SELECT TOP 1 Id FROM top_guard WHERE SqlTopSortProbe(Id) > 0 ORDER BY Id INTO CURSOR best
        })
        Xunit.Assert.Contains("Sort error on row 5", failure:Message)
        Xunit.Assert.False(Used("best"))
        failure := Xunit.Assert.ThrowsAny<Error>({ =>
            SELECT CAST(SqlTopSortProbe(Id) AS I) AS Seen FROM top_guard ORDER BY Id INTO CURSOR best
        })
        Xunit.Assert.Contains("Sort error on row 5", failure:Message)
        Xunit.Assert.False(Used("best"))
        failure := Xunit.Assert.ThrowsAny<Error>({ =>
            SELECT Id FROM top_guard ORDER BY 2 INTO CURSOR best
        })
        Xunit.Assert.Contains("ORDER BY ordinal", failure:Message)
        Xunit.Assert.False(Used("best"))
        SET OPTIMIZE OFF
        SELECT TOP 1 Id FROM top_guard ORDER BY Id INTO CURSOR best
        VerifyTable(1, "SET OPTIMIZE OFF", TRUE, {{1}})
        SELECT Id FROM top_guard ORDER BY Id INTO CURSOR best
        VerifyTable(5, "SET OPTIMIZE OFF without TOP", TRUE, sortedIds)
        Xunit.Assert.Equal(plans, SqlOptimizationCount("IndexOrderedTopPlans"))
        Xunit.Assert.Equal(orderedPlans, SqlOptimizationCount("IndexOrderedPlans"))
    FINALLY
        RuntimeState.FloatDelta := savedDelta
        RuntimeState.Optimize := savedOptimize
        USE IN top_guard
    END TRY
    RETURN

FUNCTION TestJoinWhereBitmapIntegration() AS VOID
    LOCAL enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled() AS LOGIC
    LOCAL oldDeleted := SetDeleted() AS LOGIC
    CREATE CURSOR jw_orders (Id I, CustId I, Score I, Tag C(6))
    CREATE CURSOR jw_customers (Id I, Tier I, Name C(10))
    TRY
        FOR LOCAL i := 1 AS INT TO 200
            INSERT INTO jw_orders VALUES (i, (i % 100) + 1, i, IIF(i <= 20, "VIP001", "REG001"))
        NEXT
        FOR LOCAL c := 1 AS INT TO 100
            INSERT INTO jw_customers VALUES (c, IIF(c <= 10, 1, 2), "Cust" + AllTrim(Str(c)))
        NEXT
        DbSelectArea("jw_orders")
        IF !DbCreateOrder("ScoreTag",, "Score") .OR. !DbCreateOrder("TagIdx",, "Tag")
            THROW Exception{"Failed to create jw_orders indexes"}
        ENDIF
        OrdSetFocus(0)
        DbSelectArea("jw_customers")
        IF !DbCreateOrder("IdTag",, "Id") .OR. !DbCreateOrder("TierTag",, "Tier")
            THROW Exception{"Failed to create jw_customers indexes"}
        ENDIF
        OrdSetFocus(0)

        // 1. Selective outer BETWEEN narrows 200 -> 5 rows (<= 100 inner), selecting multi-tag IndexJoin + WherePrefilteredJoins.
        LOCAL preBefore := SqlOptimizationCount("WherePrefilteredJoins") AS INT
        LOCAL idxBefore := SqlOptimizationCount("IndexJoins") AS INT
        SELECT o.Id, c.Name FROM jw_orders o INNER JOIN jw_customers c ON o.CustId = c.Id ;
            WHERE o.Score BETWEEN 10 AND 14 ORDER BY o.Id INTO CURSOR jw_res
        VerifyTable(5, "Outer BETWEEN + INNER JOIN with multi-tag IndexJoin", TRUE, ;
            {{10, "Cust11"}, {11, "Cust12"}, {12, "Cust13"}, {13, "Cust14"}, {14, "Cust15"}})
        VerifySqlOptimization("WherePrefilteredJoins", preBefore)
        VerifySqlOptimization("IndexJoins", idxBefore)

        // 2. Selective inner WHERE (10 rows < 200 outer) selects HashJoin + WherePrefilteredJoins.
        preBefore := SqlOptimizationCount("WherePrefilteredJoins")
        LOCAL hashBefore := SqlOptimizationCount("HashJoins") AS INT
        SELECT o.Id, c.Id FROM jw_orders o INNER JOIN jw_customers c ON o.CustId = c.Id ;
            WHERE c.Tier = 1 ORDER BY o.Id INTO CURSOR jw_res
        VerifyTable(20, "Inner WHERE narrows build side for HashJoin", TRUE)
        VerifySqlOptimization("WherePrefilteredJoins", preBefore)
        VerifySqlOptimization("HashJoins", hashBefore)

        // 3. Both outer (LIKE prefix) and inner (IN list) WHERE bitmaps combined with join.
        preBefore := SqlOptimizationCount("WherePrefilteredJoins")
        SELECT o.Id, c.Id FROM jw_orders o INNER JOIN jw_customers c ON o.CustId = c.Id ;
            WHERE o.Tag LIKE 'VIP%' AND c.Id IN (2, 5, 9) ORDER BY o.Id INTO CURSOR jw_res
        VerifyTable(3, "Combined outer LIKE + inner IN with INNER JOIN", TRUE, {{1, 2}, {4, 5}, {8, 9}})
        VerifySqlOptimization("WherePrefilteredJoins", preBefore)

        // 4. Empty WHERE short-circuit on outer and inner sides returns 0 rows without building join lookups.
        idxBefore := SqlOptimizationCount("IndexJoins")
        hashBefore := SqlOptimizationCount("HashJoins")
        SELECT o.Id FROM jw_orders o INNER JOIN jw_customers c ON o.CustId = c.Id ;
            WHERE o.Score BETWEEN 900 AND 950 INTO CURSOR jw_res
        VerifyTable(0, "Empty outer WHERE short-circuits INNER JOIN", TRUE)
        SELECT o.Id FROM jw_orders o INNER JOIN jw_customers c ON o.CustId = c.Id ;
            WHERE c.Tier = 99 INTO CURSOR jw_res
        VerifyTable(0, "Empty inner WHERE short-circuits INNER JOIN", TRUE)
        IF enabled .AND. (SqlOptimizationCount("IndexJoins") != idxBefore .OR. SqlOptimizationCount("HashJoins") != hashBefore)
            THROW Exception{"Empty WHERE candidate set should short-circuit before building hash/index join"}
        ENDIF

        // 5. SET DELETED ON parity with zero-prescan IndexJoin and prefiltered HashJoin.
        DbSelectArea("jw_customers")
        GO 11
        __DbDelete()
        DbSelectArea("jw_orders")
        GO 12
        __DbDelete()
        SetDeleted(TRUE)
        SELECT o.Id, c.Id FROM jw_orders o INNER JOIN jw_customers c ON o.CustId = c.Id ;
            WHERE o.Score BETWEEN 10 AND 14 ORDER BY o.Id INTO CURSOR jw_res
        VerifyTable(3, "Prefiltered IndexJoin honors SET DELETED ON", TRUE, {{11, 12}, {13, 14}, {14, 15}})
        SetDeleted(oldDeleted)

        // 6. LEFT JOIN: preserved left-side WHERE prefiltering works, while right-side IS NULL preserves unmatched rows.
        CREATE CURSOR jw_left (Id I, Grp I)
        CREATE CURSOR jw_right (Id I, Flag I)
        INSERT INTO jw_left VALUES (1, 10)
        INSERT INTO jw_left VALUES (2, 10)
        INSERT INTO jw_left VALUES (3, 20)
        INSERT INTO jw_right VALUES (1, 1)
        DbSelectArea("jw_left")
        IF !DbCreateOrder("GrpTag",, "Grp")
            THROW Exception{"Failed to create jw_left index"}
        ENDIF
        OrdSetFocus(0)

        preBefore := SqlOptimizationCount("WherePrefilteredJoins")
        SELECT l.Id, r.Flag FROM jw_left l LEFT JOIN jw_right r ON l.Id = r.Id ;
            WHERE l.Grp = 10 ORDER BY l.Id INTO CURSOR jw_res
        VerifyTable(2, "LEFT JOIN preserves unmatched rows with left-side WHERE prefilter", TRUE, ;
            {{1, 1}, {2, NULL}})
        VerifySqlOptimization("WherePrefilteredJoins", preBefore)

        SELECT l.Id FROM jw_left l LEFT JOIN jw_right r ON l.Id = r.Id ;
            WHERE r.Flag IS NULL ORDER BY l.Id INTO CURSOR jw_res
        VerifyTable(2, "LEFT JOIN with right-side IS NULL must not drop unmatched rows", TRUE, {{2}, {3}})
    FINALLY
        SetDeleted(oldDeleted)
        FOREACH VAR a IN <STRING>{"jw_res", "jw_orders", "jw_customers", "jw_left", "jw_right"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestCommaAndMultiwayJoinOptimization() AS VOID
    LOCAL enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled() AS LOGIC
    CREATE CURSOR cm_a (Id I, Score I, Label C(6))
    CREATE CURSOR cm_b (AId I, BId I, Val I)
    CREATE CURSOR cm_c (BId I, Info C(8))
    TRY
        FOR LOCAL i := 1 AS INT TO 50
            INSERT INTO cm_a VALUES (i, i * 10, "A" + AllTrim(Str(i)))
            INSERT INTO cm_b VALUES (i, i + 100, i * 2)
            INSERT INTO cm_c VALUES (i + 100, "C" + AllTrim(Str(i)))
        NEXT
        DbSelectArea("cm_a")
        IF !DbCreateOrder("ScoreTag",, "Score")
            THROW Exception{"Failed to create cm_a index"}
        ENDIF
        OrdSetFocus(0)

        // 1. 2-table SQL-89 comma join with WHERE equi-join key + Rushmore range.
        LOCAL hashBefore := SqlOptimizationCount("HashJoins") AS INT
        LOCAL preBefore := SqlOptimizationCount("WherePrefilteredJoins") AS INT
        SELECT a.Id, b.Val FROM cm_a a, cm_b b ;
            WHERE a.Id = b.AId AND a.Score BETWEEN 100 AND 120 ORDER BY a.Id INTO CURSOR cm_res
        VerifyTable(3, "2-table comma join with WHERE equi-join + BETWEEN", TRUE, {{10, 20}, {11, 22}, {12, 24}})
        VerifySqlOptimization("HashJoins", hashBefore)
        VerifySqlOptimization("WherePrefilteredJoins", preBefore)

        // 2. 2-table CROSS JOIN with WHERE equi-join key.
        hashBefore := SqlOptimizationCount("HashJoins")
        SELECT a.Id, b.Val FROM cm_a a CROSS JOIN cm_b b ;
            WHERE a.Id = b.AId AND a.Id = 5 INTO CURSOR cm_res
        VerifyTable(1, "CROSS JOIN with WHERE equi-join", TRUE, {{5, 10}})
        VerifySqlOptimization("HashJoins", hashBefore)

        // 3. 3-table comma join with WHERE equi-join keys and Rushmore prefiltering.
        hashBefore := SqlOptimizationCount("HashJoins")
        preBefore := SqlOptimizationCount("WherePrefilteredJoins")
        VAR streams := SqlOptimizationCount("StreamingMultiTableJoins")
        SELECT a.Id, b.Val, c.Info FROM cm_a a, cm_b b, cm_c c ;
            WHERE a.Id = b.AId AND b.BId = c.BId AND a.Score BETWEEN 200 AND 220 ;
            ORDER BY a.Id INTO CURSOR cm_res
        VerifyTable(3, "3-table comma join with WHERE equi-join + Rushmore BETWEEN", TRUE, ;
            {{20, 40, "C20"}, {21, 42, "C21"}, {22, 44, "C22"}})
        Xunit.Assert.Equal(IIF(enabled, 1, 0), SqlOptimizationCount("StreamingMultiTableJoins") - streams)
        VerifySqlOptimization("HashJoins", hashBefore)
        VerifySqlOptimization("WherePrefilteredJoins", preBefore)

        // 4. 3-table flat INNER join with a materialized derived table.
        hashBefore := SqlOptimizationCount("HashJoins")
        SELECT d.Id, b.Val, c.Info ;
            FROM (SELECT Id FROM cm_a WHERE Score BETWEEN 300 AND 310) d ;
            INNER JOIN cm_b b ON d.Id = b.AId ;
            INNER JOIN cm_c c ON b.BId = c.BId ;
            ORDER BY d.Id INTO CURSOR cm_res
        VerifyTable(2, "3-table flat hash join with derived table", TRUE, {{30, 60, "C30"}, {31, 62, "C31"}})
        VerifySqlOptimization("HashJoins", hashBefore)

        // 5. Disjunctive OR in WHERE must NOT use equi-join hash lookup.
        CREATE CURSOR cm_or_l (Id I, Flag I)
        CREATE CURSOR cm_or_r (Id I)
        INSERT INTO cm_or_l VALUES (1, 1)
        INSERT INTO cm_or_l VALUES (2, 0)
        INSERT INTO cm_or_r VALUES (2)
        INSERT INTO cm_or_r VALUES (3)
        hashBefore := SqlOptimizationCount("HashJoins")
        SELECT l.Id, r.Id FROM cm_or_l l, cm_or_r r WHERE l.Id = r.Id OR l.Flag = 1 ORDER BY l.Id, r.Id INTO CURSOR cm_res
        VerifyTable(3, "Comma join with OR in WHERE preserves all matching pairs", TRUE, {{1, 2}, {1, 3}, {2, 2}})
        IF enabled .AND. SqlOptimizationCount("HashJoins") != hashBefore
            THROW Exception{"Disjunctive OR in WHERE must not extract mandatory equi-join keys"}
        ENDIF
    FINALLY
        FOREACH VAR a IN <STRING>{"cm_res", "cm_a", "cm_b", "cm_c", "cm_or_l", "cm_or_r"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestMultiTagAndCostBasedIndexJoin() AS VOID
    LOCAL enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled() AS LOGIC
    CREATE CURSOR mc_small (Id I, JoinKey I)
    CREATE CURSOR mc_large (Id I, JoinKey I, OtherKey I)
    TRY
        FOR LOCAL i := 1 AS INT TO 20
            INSERT INTO mc_small VALUES (i, i * 10)
        NEXT
        FOR LOCAL i := 1 AS INT TO 400
            INSERT INTO mc_large VALUES (i, i, 500 - i)
        NEXT
        DbSelectArea("mc_small")
        IF !DbCreateOrder("KeyTag",, "JoinKey")
            THROW Exception{"Failed to create mc_small index"}
        ENDIF
        OrdSetFocus(0)
        DbSelectArea("mc_large")
        IF !DbCreateOrder("KeyTag",, "JoinKey") .OR. !DbCreateOrder("OtherTag",, "OtherKey")
            THROW Exception{"Failed to create mc_large indexes"}
        ENDIF

        // 1. Multi-tag discovery with SET ORDER TO 0 and with a different active tag (OtherTag),
        //    verifying caller's active order is restored even after TOP 1 early exit.
        DbSelectArea("mc_large")
        OrdSetFocus(0)
        LOCAL idxBefore := SqlOptimizationCount("IndexJoins") AS INT
        SELECT s.Id, l.Id FROM mc_small s INNER JOIN mc_large l ON s.JoinKey = l.JoinKey ;
            ORDER BY s.Id INTO CURSOR mc_res
        VerifyTable(20, "Multi-tag IndexJoin with OrdSetFocus(0)", TRUE)
        VerifySqlOptimization("IndexJoins", idxBefore)
        DbSelectArea("mc_large")
        IF (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != 0
            THROW Exception{"Multi-tag IndexJoin must restore OrdSetFocus(0)"}
        ENDIF

        OrdSetFocus("OtherTag")
        LOCAL activeBefore := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) AS LONG
        idxBefore := SqlOptimizationCount("IndexJoins")
        SELECT TOP 1 s.Id, l.Id FROM mc_small s INNER JOIN mc_large l ON s.JoinKey = l.JoinKey INTO CURSOR mc_res
        VerifyTable(1, "Multi-tag IndexJoin with non-matching active tag + TOP 1", TRUE, {{1, 10}})
        VerifySqlOptimization("IndexJoins", idxBefore)
        DbSelectArea("mc_large")
        IF (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != activeBefore
            THROW Exception{"Multi-tag IndexJoin must restore caller's active order after TOP 1"}
        ENDIF
        OrdSetFocus(0)

        // 2. Cardinality-aware choice: large outer (400) x small indexed inner (20) prefers HashJoin over IndexJoin.
        idxBefore := SqlOptimizationCount("IndexJoins")
        LOCAL hashBefore := SqlOptimizationCount("HashJoins") AS INT
        SELECT l.Id, s.Id FROM mc_large l INNER JOIN mc_small s ON l.JoinKey = s.JoinKey ;
            ORDER BY s.Id INTO CURSOR mc_res
        VerifyTable(20, "Large outer x small indexed inner must return exact matches", TRUE)
        VerifySqlOptimization("HashJoins", hashBefore)
        IF enabled .AND. SqlOptimizationCount("IndexJoins") != idxBefore
            THROW Exception{"Large outer x small inner should prefer HashJoin over IndexJoin"}
        ENDIF

        // 3. Cross-type numeric join (N outer x I indexed inner) falls back from IndexJoin to HashJoin safely.
        CREATE CURSOR mc_num_outer (Id I, KeyN N(8,2))
        INSERT INTO mc_num_outer VALUES (1, 10.00)
        INSERT INTO mc_num_outer VALUES (2, 10.40)
        INSERT INTO mc_num_outer VALUES (3, 0.00)
        idxBefore := SqlOptimizationCount("IndexJoins")
        hashBefore := SqlOptimizationCount("HashJoins")
        SELECT o.Id, l.Id FROM mc_num_outer o INNER JOIN mc_large l ON o.KeyN = l.JoinKey ORDER BY o.Id INTO CURSOR mc_res
        VerifyTable(1, "N outer x I indexed inner must match 10.00 without rounding 10.40", TRUE, {{1, 10}})
        VerifySqlOptimization("HashJoins", hashBefore)
        IF enabled .AND. SqlOptimizationCount("IndexJoins") != idxBefore
            THROW Exception{"Cross-type N x I join should use HashJoin rather than integer CDX seek"}
        ENDIF

        // 4. Custom index tag (DBOI_CUSTOM) on inner table falls back from IndexJoin to HashJoin safely.
        CREATE CURSOR mc_custom_inner (Id I, JoinKey I)
        INSERT INTO mc_custom_inner VALUES (1, 10)
        INSERT INTO mc_custom_inner VALUES (2, 20)
        DbSelectArea("mc_custom_inner")
        IF !DbCreateOrder("CustTag",, "JoinKey")
            THROW Exception{"Failed to create mc_custom_inner index"}
        ENDIF
        DbOrderInfo(DBOI_CUSTOM, "", 1, TRUE)
        INSERT INTO mc_custom_inner VALUES (3, 30)
        FOR VAR extra := 40 TO 42
            INSERT INTO mc_custom_inner VALUES (extra, extra)
        NEXT
        OrdSetFocus(0)
        idxBefore := SqlOptimizationCount("IndexJoins")
        hashBefore := SqlOptimizationCount("HashJoins")
        SELECT s.Id, c.Id FROM mc_small s INNER JOIN mc_custom_inner c ON s.JoinKey = c.JoinKey ;
            WHERE s.JoinKey <= 30 ORDER BY s.Id INTO CURSOR mc_res
        VerifyTable(3, "DBOI_CUSTOM inner tag must fall back to HashJoin and include row 3", TRUE, ;
            {{1, 1}, {2, 2}, {3, 3}})
        VerifySqlOptimization("HashJoins", hashBefore)
        IF enabled .AND. SqlOptimizationCount("IndexJoins") != idxBefore
            THROW Exception{"DBOI_CUSTOM tag must not be selected for IndexJoin"}
        ENDIF
    FINALLY
        FOREACH VAR a IN <STRING>{"mc_res", "mc_small", "mc_large", "mc_num_outer", "mc_custom_inner"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

STATIC FUNCTION VerifyIndexJoinKeys(sql AS STRING, expected AS ARRAY, switched AS LOGIC, eligible := TRUE AS LOGIC) AS VOID
    VAR trials := SqlOptimizationCount("IndexJoinKeyTrials")
    VAR switches := SqlOptimizationCount("IndexJoinKeySwitches")
    __SqlSelect(sql + " INTO CURSOR rank_out")
    VAR active := eligible .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
    Xunit.Assert.True(SqlOptimizationCount("IndexJoinKeyTrials") - trials == IIF(active, 1, 0), sql)
    Xunit.Assert.True(SqlOptimizationCount("IndexJoinKeySwitches") - switches == IIF(active .AND. switched, 1, 0), sql)
    Xunit.Assert.Equal((INT)expected:Count, (INT)_TALLY)
    VerifyTable((DWORD)expected:Count, sql, TRUE, expected)
    RETURN

FUNCTION TestIndexJoinKeySelection() AS VOID
    VAR savedOptimize := RuntimeState.Optimize
    VAR savedDelta := RuntimeState.FloatDelta
    VAR savedDeleted := SetDeleted()
    TRY
        SET OPTIMIZE ON
        SET DELETED OFF
        RuntimeState.FloatDelta := 0
        CREATE TABLE rank_l FREE (Seq I, Grp I, Item I NULL, DayKey D, Qty N(8,2))
        INSERT INTO rank_l VALUES (1, 3, 16, {^2024-01-16}, -16.25)
        INSERT INTO rank_l VALUES (2, 1, 1, {^2024-01-01}, -1.25)
        INSERT INTO rank_l VALUES (3, 2, 8, {^2024-01-08}, -8.25)
        INSERT INTO rank_l VALUES (4, 2, 8, {^2024-01-08}, -8.25)
        INSERT INTO rank_l VALUES (5, 2, 1, {^2024-01-01}, -1.25)
        INSERT INTO rank_l VALUES (6, 2, .NULL., SToD(""), 0)
        INDEX ON Seq TAG byseq
        OrdSetFocus(0)
        DbGoTo(3)

        CREATE CURSOR rank_r (Rid I, Grp I, Part I, DayKey D, Qty N(8,2))
        // Groups have 7, 8 and 9 rows. The corresponding Part runs have 3, 4 and 5.
        FOR VAR n := 24 DOWNTO 1
            VAR groupId := IIF(n < 8, 1, IIF(n < 16, 2, 3))
            DbAppend()
            FieldPut(1, n)
            FieldPut(2, groupId)
            FieldPut(3, IIF(n <= 3 .OR. (n >= 8 .AND. n <= 11) .OR. (n >= 16 .AND. n <= 20), groupId, 0))
            IF n != 12
                FieldPut(4, SToD("20231231") + n)
                FieldPut(5, -n - 0.25)
            ENDIF
        NEXT
        INDEX ON Grp TAG bygrp
        INDEX ON Part TAG bypart
        INDEX ON Rid TAG byrid
        INDEX ON DayKey TAG bydate
        INDEX ON Qty TAG byqty
        OrdSetFocus(0)
        DbGoTo(14)

        VAR prefix := "SELECT l.Seq, r.Rid FROM rank_l l JOIN rank_r r ON "
        VAR keys := "l.Grp = r.Grp AND l.Item = r.Rid"
        VAR sql := prefix + keys
        LOCAL pairs := {{1,16}, {2,1}, {3,8}, {4,8}} AS ARRAY
        VerifyIndexJoinKeys(sql, pairs, TRUE)
        Xunit.Assert.Equal(3, (INT)XSharp.RT.Functions.RecNo("rank_l"))
        Xunit.Assert.Equal(14, (INT)XSharp.RT.Functions.RecNo("rank_r"))
        VerifyIndexJoinKeys(prefix + "r.Rid = l.Item AND l.Grp = r.Grp", pairs, FALSE)
        VerifyIndexJoinKeys(sql + " WHERE l.Seq = 6", {}, FALSE)
        // All sampled Item keys miss. The unsampled second row still matches three records.
        VerifyIndexJoinKeys(prefix + "l.Grp = r.Grp AND l.Item = r.Part", {{2,3}, {2,2}, {2,1}}, TRUE)
        VerifyIndexJoinKeys("SELECT l.Seq, r.Rid FROM rank_l l, rank_r r WHERE " + keys + ;
            " AND l.Seq >= 3 AND r.Rid <= 8", {{3,8}, {4,8}}, TRUE)
        // The last sample is unsupported, but its empty date and zero must still match.
        FOREACH VAR fieldName IN <STRING>{"DayKey", "Qty"}
            VerifyIndexJoinKeys(prefix + "l.Grp = r.Grp AND l." + fieldName + " = r." + fieldName, ;
                {{1,16}, {2,1}, {3,8}, {4,8}, {6,12}}, TRUE)
        NEXT
        VAR parts := prefix + "l.Grp = r.Grp AND l.Grp = r.Part"
        VerifyIndexJoinKeys(parts + " AND l.Item = r.Rid", pairs, TRUE)
        // Rid and Qty tie. The fifth tag is outside the budget, and the NULL sample is discarded.
        VAR entries := SqlOptimizationCount("IndexJoinKeyEntries")
        VerifyIndexJoinKeys(parts + " AND l.Item = r.Rid AND l.Qty = r.Qty AND l.DayKey = r.DayKey", pairs, FALSE)
        Xunit.Assert.Equal(IIF(EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), 17 + 9 + 2 + 2, 0), ;
            SqlOptimizationCount("IndexJoinKeyEntries") - entries)
        // Restricting the outer side changes the sample. Only the middle case meets both thresholds.
        VerifyIndexJoinKeys(parts + " WHERE l.Seq = 2", {{2,3}, {2,2}, {2,1}}, FALSE)
        VerifyIndexJoinKeys(parts + " WHERE l.Seq = 3", {{3,11}, {3,10}, {3,9}, {3,8}}, TRUE)
        VerifyIndexJoinKeys(parts + " WHERE l.Seq = 1", {{1,20}, {1,19}, {1,18}, {1,17}, {1,16}}, FALSE)

        VerifyIndexJoinKeys("SELECT TOP 1 l.Seq, r.Rid FROM rank_l l JOIN rank_r r ON " + keys + ;
            " ORDER BY l.Seq", {{1,16}}, FALSE, FALSE)
        VerifyIndexJoinKeys("SELECT COUNT(*) FROM rank_l l LEFT JOIN rank_r r ON " + keys, {{6}}, FALSE, FALSE)
        VerifyIndexJoinKeys(sql + " WHERE SqlVolatileProbe(l.Seq) > 0", pairs, FALSE, FALSE)
        DbSelectArea("rank_r")
        OrdSetFocus("bygrp")
        VerifyIndexJoinKeys(sql, pairs, FALSE, FALSE)
        DbSelectArea("rank_r")
        OrdDescend("byrid",, TRUE)
        OrdSetFocus(0)
        VerifyIndexJoinKeys(sql, pairs, FALSE, FALSE)
        DbSelectArea("rank_r")
        OrdDescend("byrid",, FALSE)
        OrdSetFocus(0)
        DbSetFilter("Rid >= 8")
        VerifyIndexJoinKeys(sql, {{1,16}, {3,8}, {4,8}}, FALSE, FALSE)
        DbSelectArea("rank_r")
        DbClearFilter()
        SET DELETED ON
        VerifyIndexJoinKeys(sql, pairs, FALSE, FALSE)
        SET DELETED OFF
        SET OPTIMIZE OFF
        VerifyIndexJoinKeys(sql, pairs, FALSE, FALSE)
        SET OPTIMIZE ON
        DbSelectArea("rank_l")
        Xunit.Assert.True(MakeTransactable())
        BEGIN TRANSACTION
        TRY
            VerifyIndexJoinKeys(sql, pairs, FALSE, FALSE)
        FINALLY
            ROLLBACK
        END TRY
        DbSelectArea("rank_l")
        VAR path := (STRING)DbInfo(DBI_FULLPATH)
        DbCloseArea()
        Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", path, "rank_l", TRUE, FALSE))
        VerifyIndexJoinKeys(sql, pairs, FALSE, FALSE)
    FINALLY
        RuntimeState.Optimize := savedOptimize
        RuntimeState.FloatDelta := savedDelta
        SetDeleted(savedDeleted)
    END TRY
    RETURN

STATIC FUNCTION FillAdaptiveJoinRows(rows AS INT, isOuter AS LOGIC) AS VOID
    FOR VAR n := 0 TO rows - 1
        DbAppend()
        FieldPut(1, n + 1)
        // The inner table contains two mirrored 8 x 8 grids followed by unrelated rows.
        IF !isOuter .AND. n >= 128
            LOOP
        ENDIF
        VAR cell := IIF(isOuter, n % 64, Math.Min(n, 127 - n))
        IF isOuter .AND. cell == 32
            // Give the middle sample a distinct first key and repeat one outer pair.
            cell++
        ENDIF
        VAR x := 1 + cell % 8
        VAR y := 1 + (INT)Math.Floor(cell / 8.0)
        FieldPut(2, x)
        FieldPut(3, y)
        FieldPut(4, SToD("20240101") + x)
        FieldPut(5, y)
        IF !isOuter
            FieldPut(6, IIF(y <= 4, x, 1 + x % 8))
        ENDIF
    NEXT
    RETURN

STATIC FUNCTION PrepareAdaptiveJoinRows(outerRows AS INT, innerRows AS INT) AS VOID
    CREATE CURSOR aj_left (Seq I, Grp I NULL, Part I, DayKey D, Qty N(8,2))
    FillAdaptiveJoinRows(outerRows, TRUE)
    INDEX ON Seq TAG byseq
    OrdSetFocus(0)
    CREATE CURSOR aj_right (Rid I, Grp I, Part I, DayKey D, Qty N(8,2), HalfKey I)
    FillAdaptiveJoinRows(innerRows, FALSE)
    INDEX ON Rid TAG byrid
    INDEX ON Grp TAG bygrp
    INDEX ON Part TAG bypart
    INDEX ON DayKey TAG bydate
    INDEX ON Qty TAG byqty
    INDEX ON HalfKey TAG byhalf
    OrdSetFocus(0)
    RETURN

STATIC FUNCTION VerifyAdaptiveJoin(clause AS STRING, expected AS INT, useHash AS LOGIC) AS VOID
    VAR adaptive := SqlOptimizationCount("AdaptiveHashJoins")
    VAR indexed := SqlOptimizationCount("IndexJoins")
    VAR enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
    __SqlSelect("SELECT COUNT(*) AS hits FROM aj_left l " + clause + " INTO CURSOR aj_out")
    Xunit.Assert.True(SqlOptimizationCount("AdaptiveHashJoins") - adaptive == IIF(enabled .AND. useHash, 1, 0), clause)
    Xunit.Assert.True(SqlOptimizationCount("IndexJoins") - indexed == IIF(enabled .AND. !useHash, 1, 0), clause)
    VerifyTable(1, clause, TRUE, {{expected}})
    RETURN

FUNCTION TestAdaptiveJoin(large AS LOGIC) AS VOID
    VAR savedOptimize := RuntimeState.Optimize
    VAR savedDelta := RuntimeState.FloatDelta
    VAR savedDeleted := SetDeleted()
    TRY
        SET OPTIMIZE ON
        SET DELETED OFF
        RuntimeState.FloatDelta := 0
        PrepareAdaptiveJoinRows(IIF(large, 4800, 64), IIF(large, 16385, 225))

        VAR prefix := "JOIN aj_right r ON l.Grp = r.Grp AND "
        VAR keys := prefix + "l.Part = r.Part"
        IF large
            // The memory guard applies to the filtered build, including the left-build path.
            VerifyAdaptiveJoin(keys + " WHERE r.Rid <= 16384", 9600, TRUE)
            VerifyAdaptiveJoin(keys, 9600, FALSE)
            RETURN
        ENDIF
        // Each index yields 16 rows per key, of which two match both fields.
        // 64 x 14 rejected candidates exactly pays for 4 x 224 inner rows.
        VerifyAdaptiveJoin(keys + " WHERE r.Rid <= 224", 128, TRUE)
        VerifyAdaptiveJoin(keys, 128, FALSE)
        VerifyAdaptiveJoin(", aj_right r WHERE l.Part = r.Part AND l.Grp = r.Grp AND r.Rid <= 128", 128, TRUE)
        VerifyAdaptiveJoin(keys + " AND l.DayKey = r.DayKey WHERE r.Rid <= 128", 128, TRUE)
        VerifyAdaptiveJoin(keys + " AND l.DayKey = r.DayKey AND l.Qty = r.Qty WHERE r.Rid <= 128", 128, TRUE)
        VerifyAdaptiveJoin(keys + " AND l.Qty = r.Part WHERE r.Rid <= 128", 128, FALSE)
        // The first grid supplies eight candidates per key. Shifting it drops one sampled key to seven.
        VerifyAdaptiveJoin(keys + " WHERE r.Rid <= 64", 64, TRUE)
        VerifyAdaptiveJoin(keys + " WHERE r.Rid >= 2 AND r.Rid <= 65", 64, FALSE)
        VerifyAdaptiveJoin(prefix + "l.Grp = r.HalfKey WHERE r.Rid <= 128", 512, TRUE)
        VAR correlated := prefix + "l.DayKey = r.DayKey WHERE r.Rid <= 128"
        VerifyAdaptiveJoin(correlated, 1024, FALSE)
        VAR stops := SqlOptimizationCount("IndexJoinKeyEarlyStops")
        VAR entries := SqlOptimizationCount("IndexJoinKeyEntries")
        VerifyAdaptiveJoin(correlated + " AND l.Seq <= 63", 1008, FALSE)
        VAR enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
        Xunit.Assert.Equal(IIF(enabled, 1, 0), SqlOptimizationCount("IndexJoinKeyEarlyStops") - stops)
        Xunit.Assert.Equal(IIF(enabled, 48 + 25, 0), SqlOptimizationCount("IndexJoinKeyEntries") - entries)

        VAR adaptive := SqlOptimizationCount("AdaptiveHashJoins")
        VAR indexed := SqlOptimizationCount("IndexJoins")
        SELECT SqlVolatileProbe(l.Seq) AS n FROM aj_left l JOIN aj_right r ON l.Grp = r.Grp AND l.Part = r.Part ;
            WHERE r.Rid <= 128 INTO CURSOR aj_out
        // A projection can change the remaining matches for the current key.
        Xunit.Assert.Equal(indexed, SqlOptimizationCount("IndexJoins"))
        Xunit.Assert.Equal(adaptive, SqlOptimizationCount("AdaptiveHashJoins"))
        Xunit.Assert.Equal(128, (INT)_TALLY)
        DbCloseArea()
        SELECT l.Seq, r.Rid FROM aj_left l JOIN aj_right r ON l.Grp = r.Grp AND l.Part = r.Part ;
            WHERE r.Rid <= 128 INTO CURSOR aj_out
        VerifySqlOptimization("AdaptiveHashJoins", adaptive)
        Xunit.Assert.Equal(128, (INT)_TALLY)
        DbGoTop()
        FOR VAR i := 1 TO 64
            VAR rid := IIF(i == 33, 34, i)
            Xunit.Assert.Equal(i, (INT)FieldGet(1))
            Xunit.Assert.Equal(rid, (INT)FieldGet(2))
            DbSkip()
            Xunit.Assert.Equal(i, (INT)FieldGet(1))
            Xunit.Assert.Equal(129 - rid, (INT)FieldGet(2))
            DbSkip()
        NEXT
        DbCloseArea()
        // Both runs for (1, 1) exceed the sample cap. All twelve extra visible rows must still match.
        UPDATE aj_right SET Grp = 1, Part = 1 WHERE Rid > 128
        entries := SqlOptimizationCount("IndexJoinKeyEntries")
        VerifyAdaptiveJoin(keys + " WHERE r.Rid <= 140", 140, TRUE)
        Xunit.Assert.Equal(IIF(enabled, 2 * (17 + 16 + 16), 0), SqlOptimizationCount("IndexJoinKeyEntries") - entries)
        VerifyAdaptiveJoin(keys + " AND l.Seq < r.Rid WHERE r.Rid <= 140", 77, TRUE)
        UPDATE aj_left SET Grp = .NULL. WHERE Seq = 64
        VerifyAdaptiveJoin(keys + " WHERE r.Rid <= 128", 126, FALSE)
        UPDATE aj_left SET Grp = 1 WHERE Seq = 64
        VerifyAdaptiveJoin(keys + " WHERE r.Rid <= 128", 128, FALSE)
    FINALLY
        RuntimeState.Optimize := savedOptimize
        RuntimeState.FloatDelta := savedDelta
        SetDeleted(savedDeleted)
    END TRY
    RETURN

FUNCTION TestAdaptiveJoinSteps() AS VOID
    VAR savedOptimize := RuntimeState.Optimize
    VAR savedDeleted := SetDeleted()
    TRY
        SET OPTIMIZE ON
        SET DELETED OFF
        PrepareAdaptiveJoinRows(65, 128)
        CREATE CURSOR aj_tail (Rid I, Nth I, Grp I)
        INSERT INTO aj_tail VALUES (128, 1, 1)
        INSERT INTO aj_tail VALUES (1, 2, 1)
        INSERT INTO aj_tail VALUES (1, 3, 1)
        INSERT INTO aj_tail VALUES (34, 4, 2)

        VAR prefix := "SELECT l.Seq, r.Rid, t.Nth FROM aj_left l"
        VAR first := prefix + " JOIN aj_right r ON "
        VAR keys := "l.Grp = r.Grp AND l.Part = r.Part"
        VAR byId := "l.Grp = r.Grp AND l.Seq = r.Rid"
        VAR tail := " JOIN aj_tail t ON r.Rid = t.Rid"
        VAR sql := first + keys + tail + " WHERE l.Seq <= 64"
        LOCAL pairs := {{1,1,2}, {1,1,3}, {1,128,1}, {33,34,4}, {34,34,4}} AS ARRAY
        LOCAL ids := {{1,1,2}, {1,1,3}, {34,34,4}} AS ARRAY
        // Row 65 repeats the first driving key. Only the filtered samples justify hashing.
        VerifyAdaptiveJoin("JOIN aj_right r ON " + keys + " WHERE l.Seq <= 64 AND r.Rid <= 64", 64, TRUE)
        VAR adaptive := SqlOptimizationCount("AdaptiveHashJoins")
        VAR streams := SqlOptimizationCount("StreamingMultiTableJoins")
        VerifyIndexJoinKeys(sql, pairs, FALSE)
        VerifySqlOptimization("AdaptiveHashJoins", adaptive)
        VerifySqlOptimization("StreamingMultiTableJoins", streams)
        adaptive := SqlOptimizationCount("AdaptiveHashJoins")
        VerifyIndexJoinKeys("SELECT COUNT(*) FROM aj_left l JOIN aj_right r ON " + keys + tail, {{8}}, FALSE)
        VerifyIndexJoinKeys(sql + " AND r.Rid >= 2 AND r.Rid <= 65", {{33,34,4}, {34,34,4}}, FALSE)
        VerifyIndexJoinKeys(first + byId + tail, ids, TRUE)
        VerifyIndexJoinKeys(first + "l.Seq = r.Rid AND l.Grp = r.Grp" + tail, ids, FALSE)
        VerifyIndexJoinKeys(prefix + ", aj_right r, aj_tail t WHERE " + byId + ;
            " AND r.Rid = t.Rid AND l.Seq <= 64 AND r.Rid <= 64", ids, TRUE)
        Xunit.Assert.Equal(adaptive, SqlOptimizationCount("AdaptiveHashJoins"))

        CREATE CURSOR aj_last (Id I)
        INSERT INTO aj_last VALUES (1)
        INSERT INTO aj_last VALUES (4)
        VerifyIndexJoinKeys(first + keys + " AND l.Seq < r.Rid" + tail + " JOIN aj_last u ON t.Nth = u.Id" + ;
            " WHERE l.Seq <= 64", {{1,128,1}, {33,34,4}}, FALSE)
        VerifySqlOptimization("AdaptiveHashJoins", adaptive)

        // Five prefix rows are enough to outnumber the four indexed rows.
        DbSelectArea("aj_tail")
        INDEX ON Rid TAG byrid
        INDEX ON Grp TAG bygrp
        OrdSetFocus(0)
        VAR enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
        VAR buffered := SqlOptimizationCount("BufferedJoinRows")
        adaptive := SqlOptimizationCount("AdaptiveHashJoins")
        VerifyIndexJoinKeys(sql, pairs, FALSE)
        VerifySqlOptimization("AdaptiveHashJoins", adaptive)
        Xunit.Assert.Equal(IIF(enabled, 5, 0), SqlOptimizationCount("BufferedJoinRows") - buffered)
        LOCAL one := {{1,1,2}, {1,1,3}} AS ARRAY
        VerifyIndexJoinKeys(first + "l.Seq = r.Rid" + tail + " AND l.Grp = t.Grp WHERE l.Seq = 1", one, FALSE)

        // Each candidate key comes from a different prefix alias. Reverse the driving order for the comma join.
        VAR mixed := "l.Grp = r.Grp AND u.Id = r.Rid"
        VerifyIndexJoinKeys("SELECT l.Seq, r.Rid FROM aj_left l JOIN aj_last u ON l.Seq >= u.Id " + ;
            "JOIN aj_right r ON " + mixed + " WHERE l.Seq <= 12", {{1,1}, {4,4}, {9,1}, {12,4}}, TRUE)
        VerifyIndexJoinKeys("SELECT l.Seq, r.Rid FROM aj_last u, aj_left l, aj_right r WHERE " + mixed + ;
            " AND l.Seq >= u.Id AND l.Seq <= 12", {{1,1}, {9,1}, {4,4}, {12,4}}, FALSE)

        // Replay 32 x 2 pairs for the composite hash, then five triples before resuming the stream.
        buffered := SqlOptimizationCount("BufferedJoinRows")
        adaptive := SqlOptimizationCount("AdaptiveHashJoins")
        VerifyIndexJoinKeys(prefix + " JOIN aj_last u ON l.Seq >= u.Id JOIN aj_right r ON " + ;
            "l.Grp = r.Grp AND u.Id = r.Part" + tail + " AND u.Id < t.Nth WHERE l.Seq >= 17 AND l.Seq <= 48", ;
            {{17,1,2}, {17,1,3}, {25,1,2}, {25,1,3}, {41,1,2}, {41,1,3}}, FALSE)
        VerifySqlOptimization("AdaptiveHashJoins", adaptive)
        Xunit.Assert.Equal(IIF(enabled, 64 + 5, 0), SqlOptimizationCount("BufferedJoinRows") - buffered)

        buffered := SqlOptimizationCount("BufferedJoinRows")
        VerifyIndexJoinKeys(first + byId + " LEFT" + tail + " WHERE l.Seq = 1", one, FALSE, FALSE)
        VerifyIndexJoinKeys(first + byId + tail + " WHERE SqlVolatileProbe(l.Seq) = 1", one, FALSE, FALSE)
        DbSelectArea("aj_tail")
        OrdDescend("byrid",, TRUE)
        OrdSetFocus(0)
        VerifyIndexJoinKeys("SELECT COUNT(*) FROM aj_left l JOIN aj_right r ON l.Seq = r.Rid" + tail + ;
            " WHERE l.Seq = 1", {{2}}, FALSE, FALSE)
        DbSelectArea("aj_tail")
        OrdDescend("byrid",, FALSE)
        OrdSetFocus("byrid")
        VerifyIndexJoinKeys(first + byId + tail + " WHERE l.Seq = 1", one, FALSE, FALSE)
        Xunit.Assert.Equal(buffered, SqlOptimizationCount("BufferedJoinRows"))
    FINALLY
        RuntimeState.Optimize := savedOptimize
        SetDeleted(savedDeleted)
    END TRY
    RETURN

STATIC FUNCTION VerifyJoinHashSwitch(expected AS ARRAY, switched AS LOGIC, cacheHits := 0 AS INT) AS VOID
    VAR enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
    VAR buffered := SqlOptimizationCount("BufferedJoinRows")
    VAR switches := SqlOptimizationCount("JoinHashSwitches")
    VAR hits := SqlOptimizationCount("IndexJoinCacheHits")
    VAR indexes := SqlOptimizationCount("IndexJoins")
    VAR hashes := SqlOptimizationCount("HashJoins")
    SELECT f.Seq, r.Nth FROM js_seed s JOIN js_feed f ON s.Id = f.Seed ;
        JOIN js_right r ON f.Id = r.Id AND f.Seq > r.Nth INTO CURSOR js_out
    Xunit.Assert.Equal(IIF(enabled, 256, 0), SqlOptimizationCount("BufferedJoinRows") - buffered)
    Xunit.Assert.Equal(IIF(enabled .AND. switched, 1, 0), SqlOptimizationCount("JoinHashSwitches") - switches)
    Xunit.Assert.Equal(IIF(enabled, cacheHits, 0), SqlOptimizationCount("IndexJoinCacheHits") - hits)
    Xunit.Assert.Equal(IIF(enabled, 1, 0), SqlOptimizationCount("IndexJoins") - indexes)
    Xunit.Assert.Equal(IIF(enabled, 1, 0), SqlOptimizationCount("HashJoins") - hashes)
    Xunit.Assert.Equal((INT)expected:Count, (INT)_TALLY)
    VerifyTable((DWORD)expected:Count, "Switch only between complete prefix rows", TRUE, expected)
    RETURN

FUNCTION TestJoinHashSwitch() AS VOID
    VAR savedOptimize := RuntimeState.Optimize
    VAR savedDeleted := SetDeleted()
    TRY
        SET OPTIMIZE ON
        SET DELETED OFF
        CREATE CURSOR js_seed (Id I)
        INSERT INTO js_seed VALUES (1)
        CREATE CURSOR js_feed (Seq I, Seed I, Id I)
        FOR VAR n := 1 TO 256
            INSERT INTO js_feed VALUES (n, 1, n)
        NEXT
        CREATE CURSOR js_right (Nth I, Id I, Bucket I)
        FOR VAR n := 1 TO 257
            INSERT INTO js_right VALUES (n, IIF(n == 1, 257, n), 1)
        NEXT
        INDEX ON Id TAG byid
        INDEX ON Bucket TAG bybucket
        OrdSetFocus(0)
        VerifyJoinHashSwitch({}, FALSE)
        // The buffer fits exactly. Four full runs justify hashing before the row count crosses 257.
        VAR switches := SqlOptimizationCount("JoinHashSwitches")
        SELECT COUNT(*) AS hits FROM js_seed s JOIN js_feed f ON s.Id = f.Seed ;
            JOIN js_right r ON f.Seed = r.Bucket AND f.Seq = r.Nth INTO CURSOR js_out
        VerifySqlOptimization("JoinHashSwitches", switches)
        VerifyTable(1, "Limit broad composite probes", TRUE, {{256}})
        // Even after 257 seeks, cached duplicates still pass through the residual predicate.
        INSERT INTO js_feed VALUES (257, 1, 257)
        VerifyJoinHashSwitch({{257,1}}, FALSE)
        INSERT INTO js_feed VALUES (258, 1, 257)
        VerifyJoinHashSwitch({{257,1}, {258,1}, {258,257}}, FALSE, 1)
        INSERT INTO js_feed VALUES (259, 1, 257)
        VerifyJoinHashSwitch({{257,1}, {258,1}, {258,257}, {259,1}, {259,257}}, FALSE, 2)
        // Key 2 has been evicted. Switch before seeking it, then return both duplicates in order.
        UPDATE js_feed SET Id = 2 WHERE Seq = 258
        VerifyJoinHashSwitch({{257,1}, {258,2}, {259,1}, {259,257}}, TRUE)
        // After 128 hits and 129 probes, the last 128 probes were consecutive.
        UPDATE js_feed SET Id = IIF(Seq <= 129, 1, -Seq) WHERE Seq <= 256
        VerifyJoinHashSwitch({{257,1}, {258,2}, {259,1}, {259,257}}, TRUE, 128)
        // A cached miss at the boundary breaks the run before the next physical seek.
        UPDATE js_feed SET Id = -256 WHERE Seq = 258
        UPDATE js_feed SET Id = 2 WHERE Seq = 259
        VerifyJoinHashSwitch({{257,1}, {259,2}}, FALSE, 129)
        UPDATE js_feed SET Id = Seq WHERE Seq <= 256
        // A cached empty result also avoids switching after the last paid lookup.
        UPDATE js_feed SET Id = 0 WHERE Seq >= 257
        VerifyJoinHashSwitch({}, FALSE, 2)
        UPDATE js_feed SET Id = 257 WHERE Seq >= 257

        // Drive from the feed. Its progress predicts 259 probes against 257 filtered records.
        DbSelectArea("js_right")
        FOR VAR n := 258 TO 1024
            DbAppend()
            FieldPut(1, n)
            FieldPut(2, n)
            FieldPut(3, 1)
        NEXT
        VAR hashes := SqlOptimizationCount("HashJoins")
        VAR indexes := SqlOptimizationCount("IndexJoins")
        SELECT COUNT(*) AS hits FROM js_feed f JOIN js_seed s ON s.Id = f.Seed ;
            JOIN js_right r ON f.Id = r.Id AND f.Seq > r.Nth WHERE r.Id <= 257 INTO CURSOR js_out
        Xunit.Assert.Equal(IIF(EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), 2, 0), SqlOptimizationCount("HashJoins") - hashes)
        Xunit.Assert.Equal(indexes, SqlOptimizationCount("IndexJoins"))
        VerifyTable(1, "Hash the filtered right source once", TRUE, {{5}})

        // One seed still has 768 candidates left when the buffer fills.
        DbSelectArea("js_feed")
        INDEX ON Seq TAG byseq
        OrdSetFocus(0)
        hashes := SqlOptimizationCount("HashJoins")
        switches := SqlOptimizationCount("JoinHashSwitches")
        SELECT COUNT(*) AS hits FROM js_seed s JOIN js_right r ON s.Id = r.Bucket ;
            JOIN js_feed f ON r.Id = f.Seq INTO CURSOR js_out
        VerifySqlOptimization("HashJoins", hashes)
        Xunit.Assert.Equal(switches, SqlOptimizationCount("JoinHashSwitches"))
        VerifyTable(1, "Account for the remaining matches of a single driving record", TRUE, {{259}})

        // Only the first of five seeds matches. Cap the estimate to avoid hashing all 1,024 rows.
        FOR VAR n := 2 TO 5
            INSERT INTO js_seed VALUES (n)
        NEXT
        VerifyJoinHashSwitch({{257,1}, {258,1}, {258,257}, {259,1}, {259,257}}, FALSE, 2)
    FINALLY
        RuntimeState.Optimize := savedOptimize
        SetDeleted(savedDeleted)
    END TRY
    RETURN

FUNCTION SqlVolatileProbe(nVal AS INT) AS INT
    RETURN nVal

FUNCTION TestPureFunctionVolatilityClassification() AS VOID
    AppContext.TryGetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, OUT VAR disabled)
    LOCAL enabled := !disabled AS LOGIC
    TRY
        CREATE CURSOR pf_left (Id I, Region C(4), Name C(12))
        CREATE CURSOR pf_right (Id I, LeftId I, Note C(12) NULL)
        FOR LOCAL i := 1 AS INT TO 60
            INSERT INTO pf_left VALUES (i, IIF(i <= 5, "EU  ", "US  "), IIF(i % 2 == 0, "Alice       ", "Bob         "))
            INSERT INTO pf_right VALUES (i, i, IIF(i % 2 == 0, "Active      ", "            "))
        NEXT
        DbSelectArea("pf_left")
        IF !DbCreateOrder("RegTag",, "Region")
            THROW Exception{"Failed to create pf_left Region tag"}
        ENDIF
        OrdSetFocus(0)
        DbSelectArea("pf_right")
        IF !DbCreateOrder("LIdTag",, "LeftId")
            THROW Exception{"Failed to create pf_right LeftId tag"}
        ENDIF
        OrdSetFocus(0)

        // 1. Pure functions (EMPTY, UPPER, ISNULL, ALLTRIM, IIF, NVL) must NOT block WHERE-prefiltered joins.
        LOCAL prefilterBefore := SqlOptimizationCount("WherePrefilteredJoins") AS INT
        LOCAL indexJoinBefore := SqlOptimizationCount("IndexJoins") AS INT
        SELECT l.Id, r.Id FROM pf_left l INNER JOIN pf_right r ON l.Id = r.LeftId ;
            WHERE l.Region = "EU" AND !EMPTY(r.Note) AND UPPER(ALLTRIM(l.Name)) = "ALICE" ;
            ORDER BY l.Id INTO CURSOR pf_res
        VerifyTable(2, "Pure functions in WHERE must allow WHERE-prefiltered IndexJoin", TRUE, {{2, 2}, {4, 4}})
        VerifySqlOptimization("WherePrefilteredJoins", prefilterBefore)
        VerifySqlOptimization("IndexJoins", indexJoinBefore)

        // 2. Pure functions in comma equi-join WHERE must still activate HashJoin / IndexJoin.
        prefilterBefore := SqlOptimizationCount("WherePrefilteredJoins")
        SELECT l.Id, r.Id FROM pf_left l, pf_right r ;
            WHERE l.Id = r.LeftId AND l.Region = "EU" AND !ISNULL(r.Note) AND IIF(NVL(r.Note, "") = "Active", .T., .F.) ;
            ORDER BY l.Id INTO CURSOR pf_res
        VerifyTable(2, "Pure functions in comma equi-join WHERE must keep join prefiltering", TRUE, {{2, 2}, {4, 4}})
        VerifySqlOptimization("WherePrefilteredJoins", prefilterBefore)

        // 3. Pure functions wrapping a volatile UDF must STILL stay volatile and fall back safely.
        LOCAL volatileBefore := SqlOptimizationCount("AccessPlanFallbackVolatilePredicate") AS INT
        SELECT l.Id, r.Id FROM pf_left l, pf_right r ;
            WHERE l.Region = "EU" AND l.Id = SqlVolatileProbe(r.LeftId) ;
            ORDER BY l.Id INTO CURSOR pf_res
        VerifyTable(5, "UDF in multi-table WHERE must remain volatile and produce exact results", TRUE, ;
            {{1, 1}, {2, 2}, {3, 3}, {4, 4}, {5, 5}})
        IF enabled .AND. SqlOptimizationCount("AccessPlanFallbackVolatilePredicate") <= volatileBefore
            THROW Exception{"UDF in multi-table WHERE must trigger AccessPlanFallbackVolatilePredicate"}
        ENDIF

        // 4. Pure function wrapping a volatile call (UPPER(... + STR(RECNO()))) stays volatile.
        volatileBefore := SqlOptimizationCount("AccessPlanFallbackVolatilePredicate")
        SELECT l.Id, r.Id FROM pf_left l, pf_right r ;
            WHERE l.Id = r.LeftId AND l.Region = "EU" AND !EMPTY(UPPER(STR(RECNO()))) ;
            ORDER BY l.Id INTO CURSOR pf_res
        VerifyTable(5, "Nested RECNO() inside pure UPPER/EMPTY must remain volatile", TRUE, ;
            {{1, 1}, {2, 2}, {3, 3}, {4, 4}, {5, 5}})
        IF enabled .AND. SqlOptimizationCount("AccessPlanFallbackVolatilePredicate") <= volatileBefore
            THROW Exception{"Nested volatile call inside pure function must stay volatile"}
        ENDIF

        // 5. 3-arg DATE(y, m, d) is pure while 0-arg DATE() remains volatile.
        IF !XSharp.Data.Query.SqlFunctionClassification.IsPureFunction("DATE", 3) .OR. ;
           XSharp.Data.Query.SqlFunctionClassification.IsPureFunction("DATE", 0) .OR. ;
           !XSharp.Data.Query.SqlFunctionClassification.IsPureFunction("DATETIME", 6) .OR. ;
           XSharp.Data.Query.SqlFunctionClassification.IsPureFunction("DATETIME", 0) .OR. ;
           XSharp.Data.Query.SqlFunctionClassification.IsPureFunction("EVALUATE", 1) .OR. ;
           XSharp.Data.Query.SqlFunctionClassification.IsPureFunction("TYPE", 1) .OR. ;
           XSharp.Data.Query.SqlFunctionClassification.IsPureFunction("RAND", 0)
            THROW Exception{"SqlFunctionClassification pure/volatile boundary mismatch"}
        ENDIF
    FINALLY
        FOREACH VAR a IN <STRING>{"pf_res", "pf_left", "pf_right"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestVariableAndMemVarInvariantOptimization() AS VOID
    AppContext.TryGetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, OUT VAR disabled)
    LOCAL enabled := !disabled AS LOGIC
    TRY
        CREATE CURSOR vm_tbl (Id I NULL, Code C(8), Name C(12))
        FOR LOCAL i := 1 AS INT TO 50
            INSERT INTO vm_tbl VALUES (i, "C" + PadL(AllTrim(Str(i)), 4, "0") + "   ", ;
                IIF(i == 25, "Smith       ", "User" + PadL(AllTrim(Str(i)), 4, "0") + "    "))
        NEXT
        DbSelectArea("vm_tbl")
        IF !DbCreateOrder("IdTag",, "Id") .OR. !DbCreateOrder("CodeTag",, "Code") .OR. ;
           !DbCreateOrder("UNameTag",, "UPPER(Name)")
            THROW Exception{"Failed to create vm_tbl indexes"}
        ENDIF
        OrdSetFocus(0)

        // 1. LOCAL variable invariant (unqualified and m.-qualified, including column-name shadowing).
        LOCAL nTarget := 25 AS INT
        LOCAL seeksBefore := QueryOptimizerIndexSeekCount() AS INT
        SELECT Id FROM vm_tbl WHERE Id = nTarget INTO CURSOR vm_res
        VerifyTable(1, "Unqualified LOCAL invariant must optimize and match row 25", TRUE, {{nTarget}})
        VerifyIndexEqualitySeek(seeksBefore, enabled)

        LOCAL Id := 25 AS INT
        seeksBefore := QueryOptimizerIndexSeekCount()
        SELECT Id FROM vm_tbl WHERE Id = m.Id INTO CURSOR vm_res
        VerifyTable(1, "m.Id shadowing column Id must resolve LHS to column and RHS to local", TRUE, {{Id}})
        VerifyIndexEqualitySeek(seeksBefore, enabled)

        // 2. PRIVATE MemVar and pure function over m.var (UPPER(m.lcSearch)) against expression index.
        PRIVATE pcCode := "C0010"
        PRIVATE pcSearch := "smith"
        seeksBefore := QueryOptimizerIndexSeekCount()
        SELECT Id FROM vm_tbl WHERE Code = m.pcCode INTO CURSOR vm_res
        VerifyTable(1, "PRIVATE m.pcCode invariant must use CodeTag", TRUE, {{10}})
        VerifyIndexEqualitySeek(seeksBefore, enabled)

        LOCAL exprSeeksBefore := QueryOptimizerDiagnostic("ExpressionIndexSeeks") AS INT
        SELECT Id FROM vm_tbl WHERE UPPER(Name) = UPPER(m.pcSearch) INTO CURSOR vm_res
        VerifyTable(1, "UPPER(Name) = UPPER(m.pcSearch) must use UNameTag", TRUE, {{25}})
        IF enabled .AND. QueryOptimizerDiagnostic("ExpressionIndexSeeks") <= exprSeeksBefore
            THROW Exception{"Expected ExpressionIndexSeeks to increment for UPPER(Name) = UPPER(m.pcSearch)"}
        ENDIF

        // 3. Variable bounds in BETWEEN and IN list (including NULL variable in IN list).
        LOCAL nLo := 10 AS INT
        LOCAL nHi := 12 AS INT
        LOCAL boundedBefore := QueryOptimizerDiagnostic("BoundedRangeScans") AS INT
        SELECT Id FROM vm_tbl WHERE Id BETWEEN m.nLo AND m.nHi ORDER BY Id INTO CURSOR vm_res
        VerifyTable(3, "BETWEEN m.nLo AND m.nHi must optimize", TRUE, {{nLo}, {nLo + 1}, {nHi}})
        IF enabled .AND. QueryOptimizerDiagnostic("BoundedRangeScans") <= boundedBefore
            THROW Exception{"Expected BoundedRangeScans to increment for BETWEEN m.nLo AND m.nHi"}
        ENDIF

        LOCAL uNull := .NULL. AS USUAL
        Xunit.Assert.True(IsNull(uNull))
        LOCAL inBefore := QueryOptimizerDiagnostic("InListSeeks") AS INT
        SELECT Id FROM vm_tbl WHERE Id IN (m.nLo, m.uNull, m.nHi) ORDER BY Id INTO CURSOR vm_res
        VerifyTable(2, "IN (m.nLo, m.uNull, m.nHi) must skip NULL variable item safely", TRUE, {{nLo}, {nHi}})
        IF enabled .AND. QueryOptimizerDiagnostic("InListSeeks") <= inBefore
            THROW Exception{"Expected InListSeeks to increment for variable IN list"}
        ENDIF

        // NULL variable in equality comparison must safely return 0 rows.
        SELECT Id FROM vm_tbl WHERE Id = m.uNull INTO CURSOR vm_res
        VerifyTable(0, "Id = m.uNull must return 0 rows", TRUE)

        // 4. Regression: m.var inside a non-correlated subquery must NOT throw a false correlation error.
        CREATE CURSOR vm_child (ParentId I, Score I)
        LOCAL nMinScore := 80 AS INT
        INSERT INTO vm_child VALUES (10, nMinScore + 10)
        INSERT INTO vm_child VALUES (25, 40)
        INSERT INTO vm_child VALUES (30, 95)
        SELECT Id FROM vm_tbl WHERE Id IN (SELECT c.ParentId FROM vm_child c WHERE c.Score >= m.nMinScore) ;
            ORDER BY Id INTO CURSOR vm_res
        VerifyTable(2, "m.var inside non-correlated IN subquery must succeed", TRUE, {{10}, {30}})

        // 5. Real outer alias named 'm' in a correlated subquery must STILL work as a table correlation!
        SELECT m.Id FROM vm_tbl m WHERE EXISTS (SELECT c.ParentId FROM vm_child c WHERE c.ParentId = m.Id AND c.Score >= 80) ;
            ORDER BY m.Id INTO CURSOR vm_res
        VerifyTable(2, "Correlated subquery referencing outer alias m must keep working", TRUE, {{10}, {30}})
    FINALLY
        FOREACH VAR a IN <STRING>{"vm_res", "vm_tbl", "vm_child"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestExpressionAndFilteredIndexOptimization() AS VOID
    AppContext.TryGetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, OUT VAR disabled)
    LOCAL enabled := !disabled AS LOGIC
    LOCAL savedAnsi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) AS LOGIC
    LOCAL savedDeleted := SetDeleted() AS LOGIC
    TRY
        RuntimeState.SetValue(Set.SqlAnsi, TRUE)
        SetDeleted(FALSE)

        CREATE CURSOR ex_tbl (Id I, Name C(10), Code C(8), OrdDate D, Flag I)
        INSERT INTO ex_tbl VALUES (1, "Alice     ", "ab120001", {^2024-01-10}, 1)
        INSERT INTO ex_tbl VALUES (2, "ALICE     ", "AB120002", {^2024-02-15}, 0)
        INSERT INTO ex_tbl VALUES (3, "Bob       ", "cd340003", {^2024-03-20}, 1)
        INSERT INTO ex_tbl VALUES (4, "Charlie   ", "ef560004", {^2024-04-25}, 1)
        INSERT INTO ex_tbl VALUES (5, "David     ", "gh780005", {^2024-05-30}, 0)
        // Mark row 5 deleted for DELETED() and FOR !DELETED() tests
        DbSelectArea("ex_tbl")
        DbGoto(5)
        __DbDelete()

        IF !DbCreateOrder("UNameTag",, "UPPER(Name)") .OR. ;
           !DbCreateOrder("LCodeTag",, "LOWER(Code)") .OR. ;
           !DbCreateOrder("DtTag",, "DTOS(OrdDate)") .OR. ;
           !DbCreateOrder("LeftTag",, "LEFT(Code, 4)") .OR. ;
           !DbCreateOrder("DelTag",, "DELETED()")
            THROW Exception{"Failed to create expression index tags"}
        ENDIF
        OrdSetFocus(0)

        // 1. UPPER(Name) equality, LIKE prefix, BETWEEN, collapsed range, and IN list (ANSI ON).
        LOCAL exprBefore := QueryOptimizerDiagnostic("ExpressionIndexSeeks") AS INT
        SELECT Id FROM ex_tbl WHERE UPPER(Name) = "ALICE" ORDER BY Id INTO CURSOR ex_res
        VerifyTable(2, "UPPER(Name) = 'ALICE' must match both case variants", TRUE, {{1}, {2}})
        IF enabled .AND. QueryOptimizerDiagnostic("ExpressionIndexSeeks") <= exprBefore
            THROW Exception{"Expected ExpressionIndexSeeks for UPPER(Name) = 'ALICE'"}
        ENDIF

        exprBefore := QueryOptimizerDiagnostic("ExpressionIndexSeeks")
        LOCAL likeBefore := QueryOptimizerDiagnostic("LikePrefixSeeks") AS INT
        SELECT Id FROM ex_tbl WHERE UPPER(Name) LIKE "AL%" ORDER BY Id INTO CURSOR ex_res
        VerifyTable(2, "UPPER(Name) LIKE 'AL%' must use expression prefix scan", TRUE, {{1}, {2}})
        IF enabled .AND. (QueryOptimizerDiagnostic("ExpressionIndexSeeks") <= exprBefore .OR. ;
                          QueryOptimizerDiagnostic("LikePrefixSeeks") <= likeBefore)
            THROW Exception{"Expected ExpressionIndexSeeks and LikePrefixSeeks for UPPER(Name) LIKE 'AL%'"}
        ENDIF

        exprBefore := QueryOptimizerDiagnostic("ExpressionIndexSeeks")
        LOCAL boundedBefore := QueryOptimizerDiagnostic("BoundedRangeScans") AS INT
        SELECT Id FROM ex_tbl WHERE UPPER(Name) >= "BOB" AND UPPER(Name) <= "CHARLIE" ORDER BY Id INTO CURSOR ex_res
        VerifyTable(2, "Collapsed range on UPPER(Name) must use bounded expression range scan", TRUE, {{3}, {4}})
        IF enabled .AND. (QueryOptimizerDiagnostic("ExpressionIndexSeeks") <= exprBefore .OR. ;
                          QueryOptimizerDiagnostic("BoundedRangeScans") <= boundedBefore)
            THROW Exception{"Expected bounded range expression scan for UPPER(Name)"}
        ENDIF

        exprBefore := QueryOptimizerDiagnostic("ExpressionIndexSeeks")
        SELECT Id FROM ex_tbl WHERE UPPER(Name) IN ("BOB", "CHARLIE") ORDER BY Id INTO CURSOR ex_res
        VerifyTable(2, "UPPER(Name) IN (...) must use expression index", TRUE, {{3}, {4}})
        IF enabled .AND. QueryOptimizerDiagnostic("ExpressionIndexSeeks") <= exprBefore
            THROW Exception{"Expected ExpressionIndexSeeks for UPPER(Name) IN (...)"}
        ENDIF

        // 2. LOWER(Code), DTOS(OrdDate), and LEFT(Code, 4) expression indexes.
        exprBefore := QueryOptimizerDiagnostic("ExpressionIndexSeeks")
        SELECT Id FROM ex_tbl WHERE LOWER(Code) = "ab120002" INTO CURSOR ex_res
        VerifyTable(1, "LOWER(Code) expression index must match row 2", TRUE, {{2}})
        IF enabled .AND. QueryOptimizerDiagnostic("ExpressionIndexSeeks") <= exprBefore
            THROW Exception{"Expected ExpressionIndexSeeks for LOWER(Code)"}
        ENDIF

        exprBefore := QueryOptimizerDiagnostic("ExpressionIndexSeeks")
        SELECT Id FROM ex_tbl WHERE DTOS(OrdDate) BETWEEN "20240201" AND "20240430" ORDER BY Id INTO CURSOR ex_res
        VerifyTable(3, "DTOS(OrdDate) BETWEEN must use expression index", TRUE, {{2}, {3}, {4}})
        IF enabled .AND. QueryOptimizerDiagnostic("ExpressionIndexSeeks") <= exprBefore
            THROW Exception{"Expected ExpressionIndexSeeks for DTOS(OrdDate) BETWEEN"}
        ENDIF

        exprBefore := QueryOptimizerDiagnostic("ExpressionIndexSeeks")
        SELECT Id FROM ex_tbl WHERE LEFT(Code, 4) = "cd34" INTO CURSOR ex_res
        VerifyTable(1, "LEFT(Code, 4) expression index must match row 3", TRUE, {{3}})
        IF enabled .AND. QueryOptimizerDiagnostic("ExpressionIndexSeeks") <= exprBefore
            THROW Exception{"Expected ExpressionIndexSeeks for LEFT(Code, 4)"}
        ENDIF

        // 3. DELETED() expression index under SET DELETED OFF (!DELETED(), DELETED(), DELETED() = .F.).
        exprBefore := QueryOptimizerDiagnostic("ExpressionIndexSeeks")
        SELECT Id FROM ex_tbl WHERE !DELETED() ORDER BY Id INTO CURSOR ex_res
        VerifyTable(4, "WHERE !DELETED() with DELETED() index must return 4 active rows", TRUE, {{1}, {2}, {3}, {4}})
        IF enabled .AND. QueryOptimizerDiagnostic("ExpressionIndexSeeks") <= exprBefore
            THROW Exception{"Expected ExpressionIndexSeeks for WHERE !DELETED()"}
        ENDIF

        exprBefore := QueryOptimizerDiagnostic("ExpressionIndexSeeks")
        SELECT Id FROM ex_tbl WHERE DELETED() ORDER BY Id INTO CURSOR ex_res
        VerifyTable(1, "WHERE DELETED() with DELETED() index must return deleted row 5", TRUE, {{5}})
        IF enabled .AND. QueryOptimizerDiagnostic("ExpressionIndexSeeks") <= exprBefore
            THROW Exception{"Expected ExpressionIndexSeeks for WHERE DELETED()"}
        ENDIF

        exprBefore := QueryOptimizerDiagnostic("ExpressionIndexSeeks")
        SELECT Id FROM ex_tbl WHERE DELETED() = .F. AND UPPER(Name) = "BOB" INTO CURSOR ex_res
        VerifyTable(1, "WHERE DELETED() = .F. AND UPPER(Name) = 'BOB' must combine expression bitmaps", TRUE, {{3}})
        IF enabled .AND. QueryOptimizerDiagnostic("ExpressionIndexSeeks") <= exprBefore
            THROW Exception{"Expected ExpressionIndexSeeks for DELETED() = .F."}
        ENDIF

        // 4. FOR !DELETED() filtered tag: eligible under SET DELETED ON, rejected under SET DELETED OFF;
        //    arbitrary FOR Flag = 1 tag is always rejected.
        CREATE CURSOR ex_filt (Id I, KeyVal I, Flag I)
        INSERT INTO ex_filt VALUES (1, 10, 1)
        INSERT INTO ex_filt VALUES (2, 10, 0)
        INSERT INTO ex_filt VALUES (3, 20, 1)
        DbSelectArea("ex_filt")
        DbGoto(2)
        __DbDelete()
        // Create FOR !DELETED() tag and an arbitrary FOR Flag = 1 tag
        OrdCondSet("!DELETED()", {|| !Deleted()})
        IF !DbCreateOrder("NoDelTag",, "KeyVal")
            THROW Exception{"Failed to create FOR !DELETED() tag"}
        ENDIF
        OrdCondSet("Flag = 1", {|| FieldGet(3) == 1})
        IF !DbCreateOrder("FlagOnly",, "Flag")
            THROW Exception{"Failed to create FOR Flag = 1 tag"}
        ENDIF
        OrdCondSet()
        OrdSetFocus(0)

        SetDeleted(FALSE)
        LOCAL seeksBefore := QueryOptimizerIndexSeekCount() AS INT
        SELECT Id FROM ex_filt WHERE KeyVal = 10 ORDER BY Id INTO CURSOR ex_res
        VerifyTable(2, "FOR !DELETED() tag must NOT be used when SET DELETED OFF", TRUE, {{1}, {2}})
        VerifyIndexEqualitySeek(seeksBefore, FALSE)

        SetDeleted(TRUE)
        seeksBefore := QueryOptimizerIndexSeekCount()
        SELECT Id FROM ex_filt WHERE KeyVal = 10 ORDER BY Id INTO CURSOR ex_res
        VerifyTable(1, "FOR !DELETED() tag must be used when SET DELETED ON", TRUE, {{1}})
        VerifyIndexEqualitySeek(seeksBefore, enabled)

        seeksBefore := QueryOptimizerIndexSeekCount()
        SELECT Id FROM ex_filt WHERE Flag = 0 ORDER BY Id INTO CURSOR ex_res
        VerifyTable(0, "Arbitrary FOR Flag = 1 tag must always be rejected", TRUE)
        VerifyIndexEqualitySeek(seeksBefore, FALSE)
    FINALLY
        RuntimeState.SetValue(Set.SqlAnsi, savedAnsi)
        SetDeleted(savedDeleted)
        FOREACH VAR a IN <STRING>{"ex_res", "ex_tbl", "ex_filt"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestCompositeKeyPrefixOptimization() AS VOID
    AppContext.TryGetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, OUT VAR disabled)
    LOCAL enabled := !disabled AS LOGIC
    LOCAL savedAnsi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) AS LOGIC
    TRY
        RuntimeState.SetValue(Set.SqlAnsi, TRUE)
        CREATE CURSOR cp_tbl (Id I, Dept C(4), Code C(6), Score I)
        INSERT INTO cp_tbl VALUES (1, "ACT ", "000001", 10)
        INSERT INTO cp_tbl VALUES (2, "ENG ", "000001", 20)
        INSERT INTO cp_tbl VALUES (3, "ENG ", "000002", 30)
        INSERT INTO cp_tbl VALUES (4, "HR  ", "000001", 40)
        INSERT INTO cp_tbl VALUES (5, "OPS ", "000001", 50)
        INSERT INTO cp_tbl VALUES (6, "OPS ", "000002", 60)

        DbSelectArea("cp_tbl")
        IF !DbCreateOrder("DeptCode",, "Dept + Code")
            THROW Exception{"Failed to create composite Dept + Code tag"}
        ENDIF
        OrdSetFocus(0)

        // 1. Ascending composite prefix: =, ==, LIKE, IN, BETWEEN, and open ranges.
        LOCAL cpBefore := QueryOptimizerDiagnostic("CompositePrefixSeeks") AS INT
        SELECT Id FROM cp_tbl WHERE Dept = "ENG" ORDER BY Id INTO CURSOR cp_res
        VerifyTable(2, "Composite prefix Dept = 'ENG' (ANSI ON)", TRUE, {{2}, {3}})
        IF enabled .AND. QueryOptimizerDiagnostic("CompositePrefixSeeks") <= cpBefore
            THROW Exception{"Expected CompositePrefixSeeks for Dept = 'ENG'"}
        ENDIF

        cpBefore := QueryOptimizerDiagnostic("CompositePrefixSeeks")
        SELECT Id FROM cp_tbl WHERE Dept == "HR  " ORDER BY Id INTO CURSOR cp_res
        VerifyTable(1, "Composite prefix Dept == 'HR  '", TRUE, {{4}})
        IF enabled .AND. QueryOptimizerDiagnostic("CompositePrefixSeeks") <= cpBefore
            THROW Exception{"Expected CompositePrefixSeeks for Dept == 'HR  '"}
        ENDIF

        cpBefore := QueryOptimizerDiagnostic("CompositePrefixSeeks")
        SELECT Id FROM cp_tbl WHERE Dept LIKE "EN%" ORDER BY Id INTO CURSOR cp_res
        VerifyTable(2, "Composite prefix Dept LIKE 'EN%'", TRUE, {{2}, {3}})
        IF enabled .AND. QueryOptimizerDiagnostic("CompositePrefixSeeks") <= cpBefore
            THROW Exception{"Expected CompositePrefixSeeks for Dept LIKE 'EN%'"}
        ENDIF

        cpBefore := QueryOptimizerDiagnostic("CompositePrefixSeeks")
        SELECT Id FROM cp_tbl WHERE Dept IN ("ACT", "HR") ORDER BY Id INTO CURSOR cp_res
        VerifyTable(2, "Composite prefix Dept IN ('ACT', 'HR')", TRUE, {{1}, {4}})
        IF enabled .AND. QueryOptimizerDiagnostic("CompositePrefixSeeks") <= cpBefore
            THROW Exception{"Expected CompositePrefixSeeks for Dept IN (...)"}
        ENDIF

        cpBefore := QueryOptimizerDiagnostic("CompositePrefixSeeks")
        SELECT Id FROM cp_tbl WHERE Dept BETWEEN "ENG" AND "HR" ORDER BY Id INTO CURSOR cp_res
        VerifyTable(3, "Composite prefix Dept BETWEEN 'ENG' AND 'HR'", TRUE, {{2}, {3}, {4}})
        IF enabled .AND. QueryOptimizerDiagnostic("CompositePrefixSeeks") <= cpBefore
            THROW Exception{"Expected CompositePrefixSeeks for Dept BETWEEN"}
        ENDIF

        cpBefore := QueryOptimizerDiagnostic("CompositePrefixSeeks")
        SELECT Id FROM cp_tbl WHERE Dept > "ENG" AND Dept < "OPS" ORDER BY Id INTO CURSOR cp_res
        VerifyTable(1, "Composite prefix strict Dept > 'ENG' AND Dept < 'OPS'", TRUE, {{4}})
        IF enabled .AND. QueryOptimizerDiagnostic("CompositePrefixSeeks") <= cpBefore
            THROW Exception{"Expected CompositePrefixSeeks for strict bounded composite range"}
        ENDIF

        // 2. Descending composite tag verification.
        CREATE CURSOR cp_desc (Id I, Dept C(4), Code C(6))
        INSERT INTO cp_desc VALUES (1, "ACT ", "000001")
        INSERT INTO cp_desc VALUES (2, "ENG ", "000001")
        INSERT INTO cp_desc VALUES (3, "ENG ", "000002")
        INSERT INTO cp_desc VALUES (4, "HR  ", "000001")
        INSERT INTO cp_desc VALUES (5, "OPS ", "000001")
        DbSelectArea("cp_desc")
        IF !DbCreateOrder("DeptDesc",, "Dept + Code")
            THROW Exception{"Failed to create descending composite tag"}
        ENDIF
        OrdDescend("DeptDesc",, TRUE)
        OrdSetFocus(0)

        cpBefore := QueryOptimizerDiagnostic("CompositePrefixSeeks")
        SELECT Id FROM cp_desc WHERE Dept = "ENG" ORDER BY Id INTO CURSOR cp_res
        VerifyTable(2, "Descending composite prefix Dept = 'ENG'", TRUE, {{2}, {3}})
        IF enabled .AND. QueryOptimizerDiagnostic("CompositePrefixSeeks") <= cpBefore
            THROW Exception{"Expected CompositePrefixSeeks on descending composite tag"}
        ENDIF

        cpBefore := QueryOptimizerDiagnostic("CompositePrefixSeeks")
        SELECT Id FROM cp_desc WHERE Dept BETWEEN "ENG" AND "HR" ORDER BY Id INTO CURSOR cp_res
        VerifyTable(3, "Descending composite prefix BETWEEN", TRUE, {{2}, {3}, {4}})
        IF enabled .AND. QueryOptimizerDiagnostic("CompositePrefixSeeks") <= cpBefore
            THROW Exception{"Expected CompositePrefixSeeks on descending composite BETWEEN"}
        ENDIF

        // 3. SET ANSI OFF partial equality on composite prefix.
        RuntimeState.SetValue(Set.SqlAnsi, FALSE)
        cpBefore := QueryOptimizerDiagnostic("CompositePrefixSeeks")
        SELECT Id FROM cp_tbl WHERE Dept = "E" ORDER BY Id INTO CURSOR cp_res
        VerifyTable(2, "Composite prefix SET ANSI OFF Dept = 'E'", TRUE, {{2}, {3}})
        IF enabled .AND. QueryOptimizerDiagnostic("CompositePrefixSeeks") <= cpBefore
            THROW Exception{"Expected CompositePrefixSeeks for SET ANSI OFF prefix equality"}
        ENDIF
        RuntimeState.SetValue(Set.SqlAnsi, TRUE)

        // 4. Expression composite prefix: UPPER(Dept) + STR(Id, 5).
        CREATE CURSOR cp_expr (Id I, Dept C(4))
        INSERT INTO cp_expr VALUES (1, "eng ")
        INSERT INTO cp_expr VALUES (2, "ENG ")
        INSERT INTO cp_expr VALUES (3, "ops ")
        DbSelectArea("cp_expr")
        IF !DbCreateOrder("UDeptId",, "UPPER(Dept) + STR(Id, 5)")
            THROW Exception{"Failed to create UPPER(Dept) + STR(Id, 5) tag"}
        ENDIF
        OrdSetFocus(0)
        cpBefore := QueryOptimizerDiagnostic("CompositePrefixSeeks")
        SELECT Id FROM cp_expr WHERE UPPER(Dept) = "ENG" ORDER BY Id INTO CURSOR cp_res
        VerifyTable(2, "Composite expression prefix UPPER(Dept) = 'ENG'", TRUE, {{1}, {2}})
        IF enabled .AND. QueryOptimizerDiagnostic("CompositePrefixSeeks") <= cpBefore
            THROW Exception{"Expected CompositePrefixSeeks for UPPER(Dept) + STR(Id, 5)"}
        ENDIF

        // 5. Safety guards: ALLTRIM(Dept) + Code, nullable component, and numeric A + B must fall back safely.
        CREATE CURSOR cp_unsafe (Id I, Dept C(4), OptCode C(4) NULL, NumA I, NumB I)
        INSERT INTO cp_unsafe VALUES (1, "ENG ", "A1  ", 10, 5)
        INSERT INTO cp_unsafe VALUES (2, "ENG ", .NULL., 20, 5)
        DbSelectArea("cp_unsafe")
        IF !DbCreateOrder("NullComp",, "Dept + OptCode") .OR. ;
           !DbCreateOrder("NumSum",, "NumA + NumB")
            THROW Exception{"Failed to create unsafe composite guard tags"}
        ENDIF
        OrdSetFocus(0)
        cpBefore := QueryOptimizerDiagnostic("CompositePrefixSeeks")
        SELECT Id FROM cp_unsafe WHERE Dept = "ENG" ORDER BY Id INTO CURSOR cp_res
        VerifyTable(2, "Composite tag with nullable component must fall back safely", TRUE, {{1}, {2}})
        SELECT Id FROM cp_unsafe WHERE NumA = 10 INTO CURSOR cp_res
        VerifyTable(1, "Numeric addition tag NumA + NumB must never match composite prefix", TRUE, {{1}})
        IF QueryOptimizerDiagnostic("CompositePrefixSeeks") != cpBefore
            THROW Exception{"Unsafe composite tags must not trigger CompositePrefixSeeks"}
        ENDIF
    FINALLY
        RuntimeState.SetValue(Set.SqlAnsi, savedAnsi)
        FOREACH VAR a IN <STRING>{"cp_res", "cp_tbl", "cp_desc", "cp_expr", "cp_unsafe"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestIndexedIsNullOptimization() AS VOID
    AppContext.TryGetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, OUT VAR disabled)
    LOCAL enabled := !disabled AS LOGIC
    TRY
        // 1. Ascending nullable tags across I, N, D, and C columns with sparse NULLs.
        CREATE CURSOR nl_tbl (Id I, NullInt I NULL, NullNum N(8,2) NULL, NullDate D NULL, NonNull I)
        FOR LOCAL i := 1 AS INT TO 40
            LOCAL vInt := IIF(i == 7 .OR. i == 33, (USUAL).NULL., (USUAL)(i * 10)) AS USUAL
            LOCAL vNum := IIF(i == 15, (USUAL).NULL., (USUAL)(i * 1.5)) AS USUAL
            LOCAL vDate := IIF(i == 2 .OR. i == 40, (USUAL).NULL., (USUAL)({^2024-01-01} + i)) AS USUAL
            INSERT INTO nl_tbl VALUES (i, vInt, vNum, vDate, i)
        NEXT
        DbSelectArea("nl_tbl")
        IF !DbCreateOrder("IntTag",, "NullInt") .OR. ;
           !DbCreateOrder("NumTag",, "NullNum") .OR. ;
           !DbCreateOrder("DateTag",, "NullDate")
            THROW Exception{"Failed to create nullable IS NULL test tags"}
        ENDIF
        OrdSetFocus(0)

        LOCAL nullBefore := QueryOptimizerDiagnostic("NullIndexScans") AS INT
        SELECT Id FROM nl_tbl WHERE NullInt IS NULL ORDER BY Id INTO CURSOR nl_res
        VerifyTable(2, "NullInt IS NULL must return rows 7 and 33", TRUE, {{7}, {33}})
        IF enabled .AND. QueryOptimizerDiagnostic("NullIndexScans") <= nullBefore
            THROW Exception{"Expected NullIndexScans for NullInt IS NULL"}
        ENDIF

        nullBefore := QueryOptimizerDiagnostic("NullIndexScans")
        SELECT Id FROM nl_tbl WHERE NullNum IS NULL INTO CURSOR nl_res
        VerifyTable(1, "NullNum IS NULL must return row 15", TRUE, {{15}})
        IF enabled .AND. QueryOptimizerDiagnostic("NullIndexScans") <= nullBefore
            THROW Exception{"Expected NullIndexScans for NullNum IS NULL"}
        ENDIF

        nullBefore := QueryOptimizerDiagnostic("NullIndexScans")
        SELECT Id FROM nl_tbl WHERE NullDate IS NULL ORDER BY Id INTO CURSOR nl_res
        VerifyTable(2, "NullDate IS NULL must return rows 2 and 40", TRUE, {{2}, {40}})
        IF enabled .AND. QueryOptimizerDiagnostic("NullIndexScans") <= nullBefore
            THROW Exception{"Expected NullIndexScans for NullDate IS NULL"}
        ENDIF

        // Combined OR with equality + IS NULL.
        nullBefore := QueryOptimizerDiagnostic("NullIndexScans")
        SELECT Id FROM nl_tbl WHERE NullInt = 100 OR NullInt IS NULL ORDER BY Id INTO CURSOR nl_res
        VerifyTable(3, "NullInt = 100 OR NullInt IS NULL must union index bitmaps", TRUE, {{7}, {10}, {33}})
        IF enabled .AND. QueryOptimizerDiagnostic("NullIndexScans") <= nullBefore
            THROW Exception{"Expected NullIndexScans inside OR with IS NULL"}
        ENDIF

        // Non-nullable column IS NULL short-circuits to 0 rows.
        nullBefore := QueryOptimizerDiagnostic("NullIndexScans")
        SELECT Id FROM nl_tbl WHERE NonNull IS NULL INTO CURSOR nl_res
        VerifyTable(0, "Non-nullable column IS NULL must return 0 rows", TRUE)
        IF enabled .AND. QueryOptimizerDiagnostic("NullIndexScans") <= nullBefore
            THROW Exception{"Expected NullIndexScans O(1) short-circuit for non-nullable IS NULL"}
        ENDIF

        // 2. Descending nullable tag, all-NULL table, and zero-NULL table.
        CREATE CURSOR nl_desc (Id I, Val I NULL)
        INSERT INTO nl_desc VALUES (1, 10)
        INSERT INTO nl_desc VALUES (2, .NULL.)
        INSERT INTO nl_desc VALUES (3, 20)
        INSERT INTO nl_desc VALUES (4, .NULL.)
        DbSelectArea("nl_desc")
        IF !DbCreateOrder("ValDescTag",, "Val")
            THROW Exception{"Failed to create descending nullable tag"}
        ENDIF
        OrdDescend("ValDescTag",, TRUE)
        OrdSetFocus(0)
        nullBefore := QueryOptimizerDiagnostic("NullIndexScans")
        SELECT Id FROM nl_desc WHERE Val IS NULL ORDER BY Id INTO CURSOR nl_res
        VerifyTable(2, "Descending nullable tag IS NULL must return rows 2 and 4", TRUE, {{2}, {4}})
        IF enabled .AND. QueryOptimizerDiagnostic("NullIndexScans") <= nullBefore
            THROW Exception{"Expected NullIndexScans on descending nullable tag"}
        ENDIF

        // 3. LEFT JOIN outer-null safety: right.NonNull IS NULL must still find unmatched LEFT JOIN rows!
        CREATE CURSOR nl_left (Id I)
        CREATE CURSOR nl_right (Id I, RefId I)
        INSERT INTO nl_left VALUES (1)
        INSERT INTO nl_left VALUES (2)
        INSERT INTO nl_right VALUES (10, 1)
        SELECT l.Id FROM nl_left l LEFT JOIN nl_right r ON l.Id = r.RefId WHERE r.Id IS NULL INTO CURSOR nl_res
        VerifyTable(1, "LEFT JOIN with right non-nullable column IS NULL must preserve unmatched row 2", TRUE, {{2}})
    FINALLY
        FOREACH VAR a IN <STRING>{"nl_res", "nl_tbl", "nl_desc", "nl_left", "nl_right"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN




FUNCTION TestSingleTableUpdate(disableOptimizations AS LOGIC) AS VOID
    LOCAL previousOptimize := RuntimeState.Optimize AS LOGIC
    LOCAL cutoff := 1 AS INT
    TRY
        SET OPTIMIZE ON
        CREATE CURSOR upd_one (Id I, Qty I, Note C(8) NULL)
        CREATE CURSOR upd_caller (Id I)
        UPDATE upd_one SET Qty = 0
        Xunit.Assert.Equal(0, (INT)_TALLY)
        INSERT INTO upd_one VALUES (cutoff, 10, 'apple')
        INSERT INTO upd_one VALUES (1, 20, .NULL.)
        INSERT INTO upd_one VALUES (2, 30, 'pear')
        INSERT INTO upd_one VALUES (1, 15, 'plum')
        SELECT upd_one
        INDEX ON Id TAG upd_id
        INDEX ON Qty TAG upd_qty
        OrdSetFocus("upd_qty")
        GO 2
        Xunit.Assert.True(RLock())
        DbDelete()
        DbUnlock()
        DbSetFilter("Id = 2")
        SET DELETED ON
        SELECT upd_caller

        VAR before := QueryOptimizerIndexSeekCount()
        UPDATE upd_one SET Qty = Qty + 100 WHERE Id = m.cutoff AND Qty BETWEEN 10 AND 20 AND Note LIKE 'a%'
        VerifyIndexEqualitySeek(before, !disableOptimizations)
        Xunit.Assert.Equal(1, (INT)_TALLY)
        Xunit.Assert.True(String.Equals(Alias(), "upd_caller", StringComparison.OrdinalIgnoreCase))
        SELECT upd_one
        Xunit.Assert.False(String.IsNullOrEmpty(DbFilter()))
        Xunit.Assert.True(String.Equals(OrdName(), "upd_qty", StringComparison.OrdinalIgnoreCase))

        SET OPTIMIZE OFF
        SET DELETED OFF
        before := QueryOptimizerIndexSeekCount()
        UPDATE upd_one SET Qty = Qty + 100 WHERE Id = m.cutoff AND Note IS NULL
        VerifyIndexEqualitySeek(before, FALSE)
        Xunit.Assert.Equal(1, (INT)_TALLY)
        UPDATE upd_one SET Qty = Qty + 100 WHERE Id IN (2, 9)
        Xunit.Assert.Equal(1, (INT)_TALLY)
        UPDATE upd_one SET Qty = Qty + 1
        Xunit.Assert.Equal(4, (INT)_TALLY)
        UPDATE upd_one SET Qty = 0 WHERE Note LIKE 'z%' OR Id = 9
        Xunit.Assert.Equal(0, (INT)_TALLY)

        DbSetFilter(NULL)
        DbGoto(1)
        Xunit.Assert.Equal(111, (INT)FieldGet(2))
        DbGoto(2)
        Xunit.Assert.Equal(121, (INT)FieldGet(2))
        DbGoto(3)
        Xunit.Assert.Equal(131, (INT)FieldGet(2))
        DbGoto(4)
        Xunit.Assert.Equal(16, (INT)FieldGet(2))
        DbGoto(3)
        LOCAL rejected := FALSE AS LOGIC
        TRY
            UPDATE upd_one SET Qty = 0 WHERE Id = 2 unexpected
        CATCH
            rejected := TRUE
        END TRY
        Xunit.Assert.True(rejected)
        Xunit.Assert.Equal(131, (INT)FieldGet(2))
    FINALLY
        RuntimeState.Optimize := previousOptimize
    END TRY
    RETURN

FUNCTION TestSingleTableDelete(disableOptimizations AS LOGIC) AS VOID
    LOCAL previousOptimize := RuntimeState.Optimize AS LOGIC
    LOCAL cutoff := 1 AS INT
    TRY
        SET OPTIMIZE ON
        CREATE CURSOR del_one (Id I, Qty I, Note C(8) NULL)
        CREATE CURSOR del_keys (Id I)
        INSERT INTO del_one VALUES (cutoff, 10, 'apple')
        INSERT INTO del_one VALUES (1, 30, .NULL.)
        INSERT INTO del_one VALUES (2, 20, 'pear')
        INSERT INTO del_one VALUES (1, 15, 'plum')
        INSERT INTO del_keys VALUES (1)
        INSERT INTO del_keys VALUES (1)
        SELECT del_one
        INDEX ON Id TAG del_id
        INDEX ON Qty TAG del_qty
        GO 2
        DELETE
        DbSetFilter("Id = 2")
        SET DELETED ON
        SELECT del_keys

        VAR before := QueryOptimizerIndexSeekCount()
        DELETE FROM del_one WHERE Id = m.cutoff AND Qty BETWEEN 10 AND 20 AND Note LIKE 'a%'
        VerifyIndexEqualitySeek(before, !disableOptimizations)
        Xunit.Assert.Equal(1, (INT)_TALLY)
        Xunit.Assert.Equal(1, (INT)RuntimeState.Tally)
        Xunit.Assert.Equal(4, (INT)("del_one")->RecNo())
        Xunit.Assert.True(String.Equals(Alias(), "del_keys", StringComparison.OrdinalIgnoreCase))
        Xunit.Assert.True(String.Equals(("del_one")->OrdName(), "del_qty", StringComparison.OrdinalIgnoreCase))
        Xunit.Assert.Equal("Id = 2", ("del_one")->DbFilter())

        DELETE FROM del_one WHERE Id IN (SELECT Id FROM del_keys)
        Xunit.Assert.Equal(1, (INT)_TALLY)
        Xunit.Assert.Equal(4, (INT)("del_one")->RecNo())
        DELETE FROM del_one WHERE Id IN (8, 9)
        Xunit.Assert.Equal(0, (INT)_TALLY)
        Xunit.Assert.Equal(4, (INT)("del_one")->RecNo())

        SET DELETED OFF
        SET OPTIMIZE OFF
        before := QueryOptimizerIndexSeekCount()
        DELETE FROM del_one WHERE Id = m.cutoff AND Note IS NULL
        VerifyIndexEqualitySeek(before, FALSE)
        Xunit.Assert.Equal(1, (INT)_TALLY)
        ("del_one")->DbGoto(3)
        Xunit.Assert.False(("del_one")->Deleted())
        FOREACH VAR malformed IN <STRING>{"DELETE FROM", "DELETE FROM del_one WHERE", ;
            "DELETE FROM del_one WHERE Id = 2 unexpected"}
            LOCAL rejected := FALSE AS LOGIC
            TRY
                PRIVATE sources := malformed:Substring(11):Trim()
                DELETE FROM &sources
            CATCH
                rejected := TRUE
            END TRY
            Xunit.Assert.True(rejected)
            Xunit.Assert.False(("del_one")->Deleted())
        NEXT

        DELETE FROM del_one
        Xunit.Assert.Equal(4, (INT)_TALLY)
        ("del_one")->DbGoto(3)
        Xunit.Assert.True(("del_one")->Deleted())
    FINALLY
        RuntimeState.Optimize := previousOptimize
    END TRY
    RETURN

FUNCTION TestSubqueryIndexBitmapComposition(disableOptimizations AS LOGIC) AS VOID
    LOCAL previousOptimize := RuntimeState.Optimize AS LOGIC
    TRY
        SET OPTIMIZE ON
        SET DELETED OFF
        CREATE CURSOR comp_outer (Id I, Region C(4), ItemId I, Flag I)
        CREATE CURSOR comp_inner (CustId I, ItemId I, Active L)
        FOR LOCAL i := 1 AS INT TO 200
            INSERT INTO comp_outer VALUES (i, IIF(i <= 5, "EU  ", "US  "), i % 10, 0)
        NEXT
        INSERT INTO comp_inner VALUES (1, 1, .T.)
        INSERT INTO comp_inner VALUES (3, 3, .T.)
        INSERT INTO comp_inner VALUES (5, 9, .T.)
        INSERT INTO comp_inner VALUES (150, 0, .T.)

        SELECT comp_outer
        INDEX ON Region TAG reg_tag
        OrdSetFocus(0)

        // SELECT: Rushmore index on Region composes with decorrelated EXISTS.
        VAR seeksBefore := QueryOptimizerIndexSeekCount()
        VAR existsBefore := SqlOptimizationCount("CorrelatedExistsPlans")
        SELECT o.Id FROM comp_outer o ;
            WHERE o.Region = "EU  " AND EXISTS (SELECT 1 FROM comp_inner i WHERE i.CustId = o.Id) ;
            ORDER BY o.Id INTO CURSOR comp_res
        VerifyIndexEqualitySeek(seeksBefore, !disableOptimizations)
        VerifySqlOptimization("CorrelatedExistsPlans", existsBefore)
        VerifyTable(3, "SELECT must compose Rushmore index bitmap with decorrelated EXISTS", TRUE, {{1}, {3}, {5}})

        // SELECT: Rushmore index on Region composes with general correlated IN.
        seeksBefore := QueryOptimizerIndexSeekCount()
        VAR inBefore := SqlOptimizationCount("CorrelatedInPlans")
        SELECT o.Id FROM comp_outer o ;
            WHERE o.Region = "EU  " AND o.ItemId IN (SELECT i.ItemId FROM comp_inner i WHERE i.CustId = o.Id) ;
            ORDER BY o.Id INTO CURSOR comp_res
        VerifyIndexEqualitySeek(seeksBefore, !disableOptimizations)
        VerifySqlOptimization("CorrelatedInPlans", inBefore)
        VerifyTable(2, "SELECT must compose Rushmore index bitmap with general correlated IN", TRUE, {{1}, {3}})

        TestJoinedSubqueryValues(disableOptimizations)

        // UPDATE: Rushmore index on Region composes with decorrelated EXISTS.
        seeksBefore := QueryOptimizerIndexSeekCount()
        existsBefore := SqlOptimizationCount("CorrelatedExistsPlans")
        UPDATE comp_outer SET Flag = 7 ;
            WHERE comp_outer.Region = "EU  " AND EXISTS (SELECT 1 FROM comp_inner i WHERE i.CustId = comp_outer.Id)
        VerifyIndexEqualitySeek(seeksBefore, !disableOptimizations)
        VerifySqlOptimization("CorrelatedExistsPlans", existsBefore)
        Xunit.Assert.Equal(3, (INT)_TALLY)

        // DELETE: Rushmore index on Region composes with general correlated IN.
        seeksBefore := QueryOptimizerIndexSeekCount()
        inBefore := SqlOptimizationCount("CorrelatedInPlans")
        DELETE FROM comp_outer ;
            WHERE comp_outer.Region = "EU  " AND comp_outer.ItemId IN (SELECT i.ItemId FROM comp_inner i WHERE i.CustId = comp_outer.Id)
        VerifyIndexEqualitySeek(seeksBefore, !disableOptimizations)
        VerifySqlOptimization("CorrelatedInPlans", inBefore)
        Xunit.Assert.Equal(2, (INT)_TALLY)
    FINALLY
        RuntimeState.Optimize := previousOptimize
        FOREACH VAR aliasName IN <STRING>{"comp_outer", "comp_inner", "comp_map", "comp_res"}
            IF Used(aliasName)
                DbCloseArea(aliasName)
            ENDIF
        NEXT
    END TRY
    RETURN

STATIC FUNCTION TestJoinedSubqueryValues(disableOptimizations AS LOGIC) AS VOID
    CREATE CURSOR comp_map (CustId I, Answer I NULL, DayVal D, Moment T, Amount Y, Ratio B, Label C(4))
    VAR stamp := System.DateTime{2024, 1, 2, 12, 34, 56}
    INSERT INTO comp_map VALUES (1, 2, {^2024-01-02}, m.stamp, $1.125, -2.25, "ok")
    INSERT INTO comp_map (CustId, Answer) VALUES (3, .NULL.)
    INSERT INTO comp_map (CustId, Answer) VALUES (3, .NULL.)

    VAR scalar := SqlOptimizationCount("JoinedScalarExecutions")
    SELECT o.Id, (SELECT DISTINCT k.Answer FROM comp_inner i LEFT JOIN comp_map k ON i.CustId = k.CustId ;
        WHERE i.CustId = o.Id) AS Hit FROM comp_outer o WHERE o.Id <= 5 ORDER BY o.Id INTO CURSOR comp_res
    VerifySqlOptimization("JoinedScalarExecutions", scalar)
    VerifySchemaColumn(DbStruct(), 2, "I", 4, 0, TRUE)
    VerifyTable(5, "Scalar resets after each probe, including empty and NULL results", TRUE, ;
        {{1, 2}, {2, NULL}, {3, NULL}, {4, NULL}, {5, NULL}})

    VAR failure := Xunit.Assert.ThrowsAny<Exception>({ =>
        SELECT (SELECT k.Answer FROM comp_inner i JOIN comp_map k ON i.CustId = k.CustId WHERE i.CustId = 3) AS Hit ;
            FROM comp_outer o WHERE o.Id = 1 INTO CURSOR comp_res
    })
    Xunit.Assert.Contains("more than one record", failure:Message)
    Xunit.Assert.False(Used("comp_res"))

    scalar := SqlOptimizationCount("JoinedScalarExecutions")
    SELECT (SELECT i.Active FROM comp_inner i JOIN comp_map k ON i.CustId = k.CustId WHERE i.CustId = 1) AS Flag, ;
        (SELECT k.DayVal FROM comp_inner i JOIN comp_map k ON i.CustId = k.CustId WHERE i.CustId = 1) AS DayVal, ;
        (SELECT k.Moment FROM comp_inner i JOIN comp_map k ON i.CustId = k.CustId WHERE i.CustId = 1) AS Moment, ;
        (SELECT k.Amount FROM comp_inner i JOIN comp_map k ON i.CustId = k.CustId WHERE i.CustId = 1) AS Amount, ;
        (SELECT k.Ratio FROM comp_inner i JOIN comp_map k ON i.CustId = k.CustId WHERE i.CustId = 1) AS Ratio ;
        FROM comp_outer o WHERE o.Id = 1 INTO CURSOR comp_res
    Xunit.Assert.Equal(IIF(disableOptimizations, 0, 5), SqlOptimizationCount("JoinedScalarExecutions") - scalar)
    VerifyTable(1, "Joined scalar field types", TRUE, {{.T., {^2024-01-02}, stamp, $1.125, -2.25}})

    VAR lists := SqlOptimizationCount("JoinedValueListExecutions")
    SELECT o.Id FROM comp_outer o WHERE o.Id IN ;
        (SELECT DISTINCT k.Answer FROM comp_inner i JOIN comp_map k ON i.CustId = k.CustId) INTO CURSOR comp_res
    VerifySqlOptimization("JoinedValueListExecutions", lists)
    VerifyTable(1, "Joined IN with DISTINCT and NULL", TRUE, {{2}})
    SELECT o.Id FROM comp_outer o WHERE o.Id NOT IN ;
        (SELECT k.Answer FROM comp_inner i JOIN comp_map k ON i.CustId = k.CustId) INTO CURSOR comp_res
    VerifyTable(0, "Joined NOT IN preserves UNKNOWN", TRUE)

    lists := SqlOptimizationCount("JoinedValueListExecutions")
    SELECT o.Id FROM comp_outer o WHERE o.Id <= 4 AND o.Id > ANY ;
        (SELECT k.Answer FROM comp_inner i JOIN comp_map k ON i.CustId = k.CustId) ORDER BY o.Id INTO CURSOR comp_res
    VerifySqlOptimization("JoinedValueListExecutions", lists)
    VerifyTable(2, "Joined ANY allows TRUE despite NULL", TRUE, {{3}, {4}})

    lists := SqlOptimizationCount("JoinedValueListExecutions")
    SELECT o.Id FROM comp_outer o WHERE o.Id <= 6 AND o.Id < ALL ;
        (SELECT k.Answer FROM comp_inner i LEFT JOIN comp_map k ON i.CustId = k.CustId WHERE i.CustId = o.Id) ;
        ORDER BY o.Id INTO CURSOR comp_res
    VerifySqlOptimization("JoinedValueListExecutions", lists)
    VerifyTable(4, "Joined ALL distinguishes empty lists from NULL rows", TRUE, {{1}, {2}, {4}, {6}})

    SELECT o.Id FROM comp_outer o WHERE o.Id = 1 AND (SELECT DISTINCT k.Moment ;
        FROM comp_inner i LEFT JOIN comp_map k ON i.CustId = k.CustId WHERE i.CustId = 3) IS NULL INTO CURSOR comp_res
    VerifyTable(1, "A blank DateTime becomes NULL in a nullable output field", TRUE, {{1}})

    VAR probes := SqlOptimizationCount("JoinedExistsExecutions")
    SELECT o.Id FROM comp_outer o LEFT JOIN comp_inner i ON o.Id = i.CustId ;
        WHERE o.Id <= 2 AND EXISTS (SELECT 1 FROM comp_map k LEFT JOIN comp_map j ON k.CustId = j.CustId ;
            WHERE i.CustId IS NULL) INTO CURSOR comp_res
    VerifySqlOptimization("JoinedExistsExecutions", probes)
    VerifyTable(1, "Joined EXISTS preserves NULL from the enclosing LEFT JOIN", TRUE, {{2}})

    scalar := SqlOptimizationCount("JoinedScalarExecutions")
    lists := SqlOptimizationCount("JoinedValueListExecutions")
    SELECT o.Id, (SELECT k.Label FROM comp_inner i JOIN comp_map k ON i.CustId = k.CustId WHERE i.CustId = 1) AS Label, ;
        (SELECT COUNT(*) FROM comp_inner i JOIN comp_map k ON i.CustId = k.CustId) AS Hits ;
        FROM comp_outer o WHERE o.Id IN ;
        (SELECT k.Answer + 1 FROM comp_inner i JOIN comp_map k ON i.CustId = k.CustId) INTO CURSOR comp_res
    VerifyTable(1, "Character fields, aggregates and expressions retain normal execution", TRUE, {{3, "ok", 3}})
    TRY
        SET OPTIMIZE OFF
        SELECT (SELECT k.Answer FROM comp_inner i JOIN comp_map k ON i.CustId = k.CustId WHERE i.CustId = 1) AS Hit ;
            FROM comp_outer o WHERE o.Id IN (SELECT k.Answer FROM comp_inner i JOIN comp_map k ON i.CustId = k.CustId) ;
            INTO CURSOR comp_res
        VerifyTable(1, "SET OPTIMIZE OFF retains the subquery cursors", TRUE, {{2}})
    FINALLY
        SET OPTIMIZE ON
    END TRY
    Xunit.Assert.Equal(scalar, SqlOptimizationCount("JoinedScalarExecutions"))
    Xunit.Assert.Equal(lists, SqlOptimizationCount("JoinedValueListExecutions"))
    RETURN

FUNCTION TestOuterAndGroupedJoinOptimization(disableOptimizations AS LOGIC) AS VOID
    TRY
        SET DELETED OFF
        // 1. Zero-copy LEFT JOIN preserves CDX indexes on the right table so IndexJoin fires!
        CREATE CURSOR oj_left (Id I, Region C(4))
        CREATE CURSOR oj_right (Id I, LeftId I, Val I)
        FOR LOCAL i := 1 AS INT TO 20
            INSERT INTO oj_left VALUES (i, IIF(i <= 3, "EU  ", "US  "))
        NEXT
        FOR LOCAL i := 1 AS INT TO 100
            INSERT INTO oj_right VALUES (i, i, i * 10)
        NEXT
        SELECT oj_left
        INDEX ON Region TAG oj_reg
        OrdSetFocus(0)
        SELECT oj_right
        INDEX ON LeftId TAG oj_lid
        OrdSetFocus(0)

        VAR indexBefore := SqlOptimizationCount("IndexJoins")
        VAR preBefore := SqlOptimizationCount("WherePrefilteredJoins")
        VAR streamed := SqlOptimizationCount("StreamingOuterJoins")
        SELECT l.Id, r.Val FROM oj_left l LEFT JOIN oj_right r ON l.Id = r.LeftId ;
            WHERE l.Region = "EU  " ORDER BY l.Id INTO CURSOR oj_res
        VerifySqlOptimization("IndexJoins", indexBefore)
        VerifySqlOptimization("WherePrefilteredJoins", preBefore)
        VerifySqlOptimization("StreamingOuterJoins", streamed)
        VerifyTable(3, "Zero-copy LEFT JOIN with indexed right table must activate IndexJoin", TRUE, ;
            { {1, 10}, {2, 20}, {3, 30} })

        // Verify unmatched rows still return NULL with IndexJoin active.
        INSERT INTO oj_left VALUES (999, "EU  ")
        indexBefore := SqlOptimizationCount("IndexJoins")
        SELECT l.Id, r.Val FROM oj_left l LEFT JOIN oj_right r ON l.Id = r.LeftId ;
            WHERE l.Region = "EU  " ORDER BY l.Id INTO CURSOR oj_res
        VerifySqlOptimization("IndexJoins", indexBefore)
        VerifyTable(4, "Indexed LEFT JOIN must still preserve unmatched rows with NULL", TRUE, ;
            { {1, 10}, {2, 20}, {3, 30}, {999, NULL} })

        streamed := SqlOptimizationCount("StreamingOuterJoins")
        // 2. Grouped join tree activates HashJoin (subtree-to-subtree) and IndexJoin (indexed leaf right).
        CREATE CURSOR gj_l (Id I)
        CREATE CURSOR gj_m (Id I)
        CREATE CURSOR gj_r (Id I)
        INSERT INTO gj_l VALUES (1)
        INSERT INTO gj_l VALUES (2)
        INSERT INTO gj_l VALUES (3)
        INSERT INTO gj_m VALUES (2)
        INSERT INTO gj_r VALUES (2)
        INSERT INTO gj_r VALUES (3)

        VAR grouped := SqlOptimizationCount("StreamingGroupedJoins")
        VAR hashBefore := SqlOptimizationCount("HashJoins")
        SELECT l.Id, m.Id, r.Id FROM gj_l l ;
            LEFT JOIN (gj_m m RIGHT JOIN gj_r r ON m.Id = r.Id) ON l.Id = r.Id ;
            ORDER BY l.Id INTO CURSOR oj_res
        Xunit.Assert.Equal(IIF(disableOptimizations, 0, 1), SqlOptimizationCount("StreamingGroupedJoins") - grouped)
        Xunit.Assert.Equal(IIF(disableOptimizations, 0, 2), SqlOptimizationCount("HashJoins") - hashBefore)
        VerifyTable(3, "Grouped LEFT/RIGHT join must use HashJoin at both join nodes", TRUE, ;
            { {1, NULL, NULL}, {2, 2, 2}, {3, NULL, 3} })

        // Only one pair passes the non-equality scan over the hashed subtree.
        grouped := SqlOptimizationCount("StreamingGroupedJoins")
        hashBefore := SqlOptimizationCount("HashJoins")
        SELECT l.Id, m.Id, r.Id FROM gj_l l ;
            FULL JOIN (gj_m m RIGHT JOIN gj_r r ON m.Id = r.Id) ON l.Id < m.Id INTO CURSOR oj_res
        VerifySqlOptimization("StreamingGroupedJoins", grouped)
        Xunit.Assert.Equal(IIF(disableOptimizations, 0, 1), SqlOptimizationCount("HashJoins") - hashBefore)
        VerifyTable(4, "Grouped scan preserves both unmatched sides and nested NULLs", TRUE, ;
            {{1, 2, 2}, {2, NULL, NULL}, {3, NULL, NULL}, {NULL, NULL, 3}})

        // A grouped pair already has its own lookup when the SELECT access plan is built.
        indexBefore := SqlOptimizationCount("IndexJoins")
        SELECT l.Id, r.Val FROM (gj_l l JOIN oj_right r ON l.Id = r.LeftId) INTO CURSOR oj_res
        Xunit.Assert.Equal(IIF(disableOptimizations, 0, 1), SqlOptimizationCount("IndexJoins") - indexBefore)
        VerifyTable(3, "Single lookup for a parenthesized pair", TRUE, {{1, 10}, {2, 20}, {3, 30}})

        // Grouped tree with indexed leaf right operand activates IndexJoin.
        grouped := SqlOptimizationCount("StreamingGroupedJoins")
        indexBefore := SqlOptimizationCount("IndexJoins")
        SELECT l.Id, r.Val FROM (gj_l l LEFT JOIN gj_m m ON l.Id = m.Id) ;
            LEFT JOIN oj_right r ON l.Id = r.LeftId ;
            ORDER BY l.Id INTO CURSOR oj_res
        VerifySqlOptimization("StreamingGroupedJoins", grouped)
        VerifySqlOptimization("IndexJoins", indexBefore)
        VerifyTable(3, "Grouped join tree with larger indexed right leaf must activate IndexJoin", TRUE, ;
            { {1, 10}, {2, 20}, {3, 30} })

        // Comma + RIGHT JOIN activates HashJoin on the RIGHT JOIN subtree.
        hashBefore := SqlOptimizationCount("HashJoins")
        SELECT l.Id, m.Id, r.Id FROM gj_l l, gj_m m RIGHT JOIN gj_r r ON m.Id = r.Id ;
            ORDER BY l.Id, r.Id INTO CURSOR oj_res
        VerifySqlOptimization("HashJoins", hashBefore)
        VerifyTable(6, "Comma + RIGHT JOIN must activate HashJoin on the RIGHT JOIN group", TRUE, ;
            { {1, 2, 2}, {1, NULL, 3}, {2, 2, 2}, {2, NULL, 3}, {3, 2, 2}, {3, NULL, 3} })

        // Two right rows share m. WHERE discards the ON match without making it unmatched.
        grouped := SqlOptimizationCount("StreamingGroupedJoins")
        SELECT r.Id, COUNT(*) AS RowCount FROM gj_l l FULL JOIN (gj_m m CROSS JOIN gj_r r) ;
            ON l.Id = m.Id AND r.Id = 2 WHERE l.Id IS NULL OR l.Id <> 2 ;
            GROUP BY r.Id ORDER BY r.Id INTO CURSOR oj_res
        VerifySqlOptimization("StreamingGroupedJoins", grouped)
        VerifyTable(2, "Track matches by grouped row before WHERE", TRUE, {{NULL, 2}, {3, 1}})

        // Unmatched rows from an intermediate FULL JOIN must reach the final indexed lookup.
        VAR multi := SqlOptimizationCount("StreamingMultiTableJoins")
        indexBefore := SqlOptimizationCount("IndexJoins")
        hashBefore := SqlOptimizationCount("HashJoins")
        SELECT l.Id, m.Id, r.Id, o.Val FROM gj_l l LEFT JOIN gj_m m ON l.Id = m.Id ;
            FULL JOIN gj_r r ON m.Id = r.Id LEFT JOIN oj_right o ON r.Id = o.LeftId INTO CURSOR oj_res
        Xunit.Assert.Equal(IIF(disableOptimizations, 0, 1), SqlOptimizationCount("StreamingMultiTableJoins") - multi)
        VerifySqlOptimization("HashJoins", hashBefore)
        VerifySqlOptimization("IndexJoins", indexBefore)
        VerifyTable(4, "Mixed join preserves match order and extends the whole prefix", TRUE, ;
            {{1, NULL, NULL, NULL}, {2, 2, 2, 20}, {3, NULL, NULL, NULL}, {NULL, NULL, 3, 30}})

        multi := SqlOptimizationCount("StreamingMultiTableJoins")
        SELECT l.Id, m.Id, r.Id FROM gj_l l JOIN gj_m m ON l.Id = m.Id AND l.Id = 1 ;
            RIGHT JOIN gj_r r ON m.Id = r.Id INTO CURSOR oj_res
        VerifySqlOptimization("StreamingMultiTableJoins", multi)
        VerifyTable(2, "RIGHT JOIN after an empty prefix", TRUE, {{NULL, NULL, 2}, {NULL, NULL, 3}})

        // RIGHT emits one match and one right-only row. The next FULL JOIN
        // matches the latter and then emits a new right-only row of its own.
        multi := SqlOptimizationCount("StreamingMultiTableJoins")
        SELECT l.Id, m.Id, r.Id, o.Id FROM gj_l l LEFT JOIN gj_m m ON l.Id = m.Id ;
            RIGHT JOIN gj_r r ON m.Id = r.Id FULL JOIN oj_left o ON r.Id = o.Id ;
            WHERE o.Id <= 3 INTO CURSOR oj_res
        VerifySqlOptimization("StreamingMultiTableJoins", multi)
        VerifyTable(3, "Successive right-only rows keep independent NULLs", TRUE, ;
            {{2, 2, 2, 2}, {NULL, NULL, 3, 3}, {NULL, NULL, NULL, 1}})

        // The intermediate three rows outnumber the two indexed right rows.
        SELECT gj_r
        INDEX ON Id TAG gj_id
        OrdSetFocus(0)
        indexBefore := SqlOptimizationCount("IndexJoins")
        hashBefore := SqlOptimizationCount("HashJoins")
        SELECT DISTINCT TOP 2 l.Id, r.Id FROM gj_l l LEFT JOIN gj_m m ON l.Id = m.Id ;
            LEFT JOIN gj_r r ON l.Id = r.Id ORDER BY l.Id DESC INTO CURSOR oj_res
        Xunit.Assert.Equal(indexBefore, SqlOptimizationCount("IndexJoins"))
        Xunit.Assert.Equal(IIF(disableOptimizations, 0, 2), SqlOptimizationCount("HashJoins") - hashBefore)
        VerifyTable(2, "Keep hash lookup for a smaller indexed right side", TRUE, {{3, 3}, {2, 2}})

        // 3. Preserve eager outer join evaluation for early exits, expressions and work area state.
        multi := SqlOptimizationCount("StreamingMultiTableJoins")
        grouped := SqlOptimizationCount("StreamingGroupedJoins")
        SELECT TOP 1 l.Id FROM gj_l l LEFT JOIN gj_m m ON l.Id = m.Id ;
            LEFT JOIN gj_r r ON l.Id = r.Id INTO CURSOR oj_res
        VerifyTable(1, "Unordered TOP over a join chain", TRUE, {{1}})
        SELECT l.Id, r.Id FROM gj_l l LEFT JOIN (gj_m m JOIN gj_r r ON m.Id + 1 = r.Id) ;
            ON l.Id = m.Id INTO CURSOR oj_res
        VerifyTable(3, "Computed ON in a nested join", TRUE, {{1, NULL}, {2, 3}, {3, NULL}})
        Xunit.Assert.Equal(multi, SqlOptimizationCount("StreamingMultiTableJoins"))
        Xunit.Assert.Equal(grouped, SqlOptimizationCount("StreamingGroupedJoins"))
        SELECT TOP 1 l.Id FROM gj_l l LEFT JOIN gj_m m ON l.Id = m.Id INTO CURSOR oj_res
        VerifyTable(1, "Unordered TOP", TRUE, {{1}})
        SELECT m.Id FROM gj_l l LEFT JOIN gj_m m ON l.Id + 1 = m.Id INTO CURSOR oj_res
        VerifyTable(3, "Computed ON operand", TRUE, {{2}, {NULL}, {NULL}})
        SELECT l.Id FROM gj_l l LEFT JOIN gj_m m ON l.Id = m.Id WHERE SqlVolatileProbe(l.Id) = 2 INTO CURSOR oj_res
        VerifyTable(1, "Volatile WHERE", TRUE, {{2}})
        SELECT gj_m
        DbSetFilter("Id > 2")
        SELECT m.Id FROM gj_l l LEFT JOIN gj_m m ON l.Id = m.Id INTO CURSOR oj_res
        VerifyTable(3, "Filtered right source", TRUE, {{NULL}, {NULL}, {NULL}})
        SELECT m.Id, l.Id FROM gj_m m FULL JOIN gj_l l ON m.Id = l.Id INTO CURSOR oj_res
        VerifyTable(3, "Filtered left source", TRUE, {{NULL, 1}, {NULL, 2}, {NULL, 3}})
        SELECT gj_m
        DbClearFilter()
        SELECT gj_l
        INDEX ON Id TAG byid DESCENDING
        SELECT l.Id FROM gj_l l LEFT JOIN gj_m m ON l.Id = m.Id INTO CURSOR oj_res
        VerifyTable(3, "Left source order", TRUE, {{3}, {2}, {1}})
        SELECT l.Id, r.Id FROM gj_l l RIGHT JOIN gj_r r ON l.Id = r.Id INTO CURSOR oj_res
        VerifyTable(2, "RIGHT JOIN retains left match order", TRUE, {{3, 3}, {2, 2}})
        Xunit.Assert.Equal(streamed, SqlOptimizationCount("StreamingOuterJoins"))
    FINALLY
        FOREACH VAR aliasName IN <STRING>{"oj_left", "oj_right", "oj_res", "gj_l", "gj_m", "gj_r"}
            IF Used(aliasName)
                DbCloseArea(aliasName)
            ENDIF
        NEXT
    END TRY
    RETURN


FUNCTION TestTinyJoinCrossover() AS VOID
    LOCAL savedDeleted := SetDeleted() AS LOGIC
    CREATE CURSOR tiny_join_l (Id I, K I NULL)
    CREATE CURSOR tiny_join_r (Id I, K I NULL)
    TRY
        INSERT INTO tiny_join_l VALUES (1, 7)
        INSERT INTO tiny_join_l VALUES (2, 7)
        INSERT INTO tiny_join_l VALUES (3, .NULL.)
        INSERT INTO tiny_join_l VALUES (4, 9)
        VAR hashes := SqlOptimizationCount("HashJoins")
        VAR indexes := SqlOptimizationCount("IndexJoins")
        SELECT l.Id FROM tiny_join_l l JOIN tiny_join_r r ON l.K = r.K INTO CURSOR tiny_join_res
        VerifyTable(0, "Empty inner source", TRUE)
        INSERT INTO tiny_join_r VALUES (11, 7)
        INSERT INTO tiny_join_r VALUES (12, 7)
        INSERT INTO tiny_join_r VALUES (13, .NULL.)
        INSERT INTO tiny_join_r VALUES (14, 8)
        DbSelectArea("tiny_join_r")
        IF !DbCreateOrder("TinyKey",, "K")
            THROW Exception{"Could not create tiny join index"}
        ENDIF
        OrdSetFocus(0)

        SELECT l.Id, r.Id FROM tiny_join_l l JOIN tiny_join_r r ON l.K = r.K AND r.Id < 12 ;
            WHERE l.Id >= 2 ORDER BY l.Id INTO CURSOR tiny_join_res
        VerifyTable(1, "Tiny join applies residual predicates", TRUE, {{2, 11}})
        SELECT l.Id, r.Id FROM tiny_join_l l, tiny_join_r r WHERE l.K = r.K ;
            ORDER BY l.Id, r.Id INTO CURSOR tiny_join_res
        Xunit.Assert.Equal(4, (INT)_TALLY)
        VerifyTable(4, "Tiny comma join preserves duplicate matches and excludes NULLs", TRUE, ;
            {{1, 11}, {1, 12}, {2, 11}, {2, 12}})
        SELECT TOP 1 l.Id, r.Id FROM tiny_join_l l JOIN tiny_join_r r ON l.K = r.K INTO CURSOR tiny_join_res
        VerifyTable(1, "Tiny join preserves traversal order", TRUE, {{1, 11}})
        Xunit.Assert.Equal(hashes, SqlOptimizationCount("HashJoins"))
        Xunit.Assert.Equal(indexes, SqlOptimizationCount("IndexJoins"))

        DbSelectArea("tiny_join_r")
        OrdSetFocus("TinyKey")
        SELECT l.Id FROM tiny_join_l l JOIN tiny_join_r r ON l.K = r.K INTO CURSOR tiny_join_res
        VerifyTable(4, "Active order retains index lookup", TRUE)
        VerifySqlOptimization("IndexJoins", indexes)
        DbSelectArea("tiny_join_r")
        Xunit.Assert.True(OrdSetFocus() == "TINYKEY")
        OrdSetFocus(0)

        indexes := SqlOptimizationCount("IndexJoins")
        INSERT INTO tiny_join_r VALUES (15, 9)
        SELECT l.Id, r.Id FROM tiny_join_l l JOIN tiny_join_r r ON l.K = r.K ;
            ORDER BY l.Id, r.Id INTO CURSOR tiny_join_res
        VerifyTable(5, "Larger join preserves matching pairs", TRUE, {{1, 11}, {1, 12}, {2, 11}, {2, 12}, {4, 15}})
        VerifySqlOptimization("IndexJoins", indexes)

        DbSelectArea("tiny_join_r")
        DbGoTo(5)
        Xunit.Assert.True(RLock())
        DbDelete()
        DbUnlock()
        FOREACH VAR deletedOn IN <LOGIC>{FALSE, TRUE}
            SetDeleted(deletedOn)
            SELECT l.Id, r.Id FROM tiny_join_l l JOIN tiny_join_r r ON l.K = r.K WHERE r.Id >= 12 ;
                ORDER BY l.Id, r.Id INTO CURSOR tiny_join_res
            IF deletedOn
                VerifyTable(2, "Tiny join honors SET DELETED ON", TRUE, {{1, 12}, {2, 12}})
            ELSE
                VerifyTable(3, "Tiny join honors SET DELETED OFF", TRUE, {{1, 12}, {2, 12}, {4, 15}})
            ENDIF
        NEXT
    FINALLY
        SetDeleted(savedDeleted)
    END TRY
    RETURN

FUNCTION TestSmallerLeftHashJoin() AS VOID
    CREATE CURSOR small_hash_l (Id I, K I NULL, Part I NULL)
    CREATE CURSOR small_hash_r (Id I, K I NULL, Part I NULL)
    // Interleave distinct and partially NULL keys before revisiting the first bucket.
    INSERT INTO small_hash_l VALUES (10, 2, 8)
    INSERT INTO small_hash_l VALUES (15, 2, 9)
    INSERT INTO small_hash_l VALUES (16, 2, NULL)
    INSERT INTO small_hash_l VALUES (30, NULL, 8)
    INSERT INTO small_hash_l VALUES (20, 2, 8)
    INSERT INTO small_hash_r VALUES (1, 2, 8)
    INSERT INTO small_hash_r VALUES (3, 2, 9)
    INSERT INTO small_hash_r VALUES (4, NULL, 8)
    INSERT INTO small_hash_r VALUES (0, 2, NULL)
    INSERT INTO small_hash_r VALUES (2, 2, 8)
    FOR VAR i := 5 TO 30
        INSERT INTO small_hash_r VALUES (i, i, 8)
    NEXT
    LOCAL before := SqlOptimizationCount("LeftBuildHashJoins") AS INT
    SELECT l.Id AS Lid, r.Id AS Rid FROM small_hash_l l JOIN small_hash_r r ;
        ON l.K = r.K AND l.Part = r.Part INTO CURSOR SmallHashResult
    Xunit.Assert.Equal(5, (INT)_TALLY)
    VerifySqlOptimization("LeftBuildHashJoins", before)
    VerifyTable(5, "Duplicate composite keys preserve left-major order", TRUE, {{10,1},{10,2},{15,3},{20,1},{20,2}})
    before := SqlOptimizationCount("LeftBuildHashJoins")
    SELECT TOP 2 l.Id AS Lid, r.Id AS Rid FROM small_hash_l l, small_hash_r r ;
        WHERE l.K = r.K AND l.Part = r.Part AND l.Id + r.Id > 11 INTO CURSOR SmallHashResult
    VerifySqlOptimization("LeftBuildHashJoins", before)
    VerifyTable(2, "Comma join preserves residual predicate and TOP order", TRUE, {{10,2},{15,3}})
    before := SqlOptimizationCount("LeftBuildHashJoins")
    VAR hashes := SqlOptimizationCount("HashJoins")
    SELECT r.Id AS Rid, l.Id AS Lid FROM small_hash_r r JOIN small_hash_l l ;
        ON r.K = l.K AND r.Part = l.Part AND r.Id + l.Id > 11 INTO CURSOR SmallHashResult
    VerifySqlOptimization("HashJoins", hashes)
    Xunit.Assert.Equal(before, SqlOptimizationCount("LeftBuildHashJoins"))
    VerifyTable(4, "Right build rechecks residuals for repeated keys", TRUE, {{1,20},{3,15},{2,10},{2,20}})
    before := SqlOptimizationCount("LeftBuildHashJoins")
    SELECT l.Id FROM small_hash_l l JOIN small_hash_r r ON l.K = r.Part ;
        INTO CURSOR SmallHashResult
    VerifySqlOptimization("LeftBuildHashJoins", before)
    VerifyTable(0, "Left build with no matching keys", TRUE)
    DbSelectArea("small_hash_r")
    DbGoTo(1)
    __DbDelete()
    SET DELETED ON
    SELECT l.Id AS Lid, r.Id AS Rid FROM small_hash_l l JOIN small_hash_r r ;
        ON l.K = r.K AND l.Part = r.Part INTO CURSOR SmallHashResult
    VerifyTable(3, "Left build honors SET DELETED ON", TRUE, {{10,2},{15,3},{20,2}})
    SET DELETED OFF
    DbSelectArea("small_hash_r")
    INDEX ON K TAG SmallHashK
    before := SqlOptimizationCount("LeftBuildHashJoins")
    SELECT l.Id AS Lid, r.Id AS Rid FROM small_hash_l l JOIN small_hash_r r ;
        ON l.K = r.K AND l.Part = r.Part INTO CURSOR SmallHashResult
    Xunit.Assert.Equal(before, SqlOptimizationCount("LeftBuildHashJoins"))
    VerifyTable(5, "Join includes deleted records under SET DELETED OFF", TRUE, {{10,1},{10,2},{15,3},{20,1},{20,2}})
    DbSelectArea("small_hash_r")
    Xunit.Assert.True(DbCreateOrder("HashId",, "Id"))
    OrdSetFocus(0)
    FOR VAR i := 40 TO 46
        INSERT INTO small_hash_l VALUES (i, i, 8)
    NEXT
    before := SqlOptimizationCount("LeftBuildHashJoins")
    SELECT r.Id AS Rid, l.Id AS Lid FROM small_hash_r r JOIN small_hash_l l ;
        ON r.K = l.K AND r.Part = l.Part WHERE r.Id BETWEEN 1 AND 2 INTO CURSOR SmallHashResult
    VerifySqlOptimization("LeftBuildHashJoins", before)
    VerifyTable(4, "Indexed WHERE candidates can make the larger source the smaller build", TRUE, ;
        {{1, 10}, {1, 20}, {2, 10}, {2, 20}})
    RETURN
