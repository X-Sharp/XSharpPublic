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

    // Test 2: AND of independent single-table conditions (KEY TEST FOR PHASE 1)
    LOCAL multiTablePlansBefore := SqlOptimizationCount("MultiTableCandidatePlans") AS INT
    LOCAL disabledFallbacksBefore := SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") AS INT
    SELECT * FROM TableA, TableB WHERE TableA.ID = 2 .AND. TableB.SKU = 103
    VerifySqlOptimization("MultiTableCandidatePlans", multiTablePlansBefore)
    LOCAL optimizationsDisabled := FALSE AS LOGIC
    AppContext.TryGetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, OUT optimizationsDisabled)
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

    // Test 5: Cross-table comparison (not optimizable)
    LOCAL volatileFallbacksBefore := SqlOptimizationCount("AccessPlanFallbackVolatilePredicate") AS INT
    disabledFallbacksBefore := SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled")
    SELECT * FROM TableA, TableB WHERE TableA.ID = INT(TableB.SKU / 100)
    IF optimizationsDisabled
        IF SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") <= disabledFallbacksBefore .OR. ;
           SqlOptimizationCount("AccessPlanFallbackVolatilePredicate") != volatileFallbacksBefore
            THROW Exception{"Unexpected fallback classification with optimizations disabled"}
        ENDIF
    ELSE
        IF SqlOptimizationCount("AccessPlanFallbackVolatilePredicate") <= volatileFallbacksBefore .OR. ;
           SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") != disabledFallbacksBefore
            THROW Exception{"Function-based multi-table predicate should use the safe volatile fallback"}
        ENDIF
    ENDIF
    VerifyTable(2, "Test 5 failed", FALSE)

    // Test 5b: A bare cross-table comparison has no single-table candidates.
    LOCAL noCandidateFallbacksBefore := SqlOptimizationCount("AccessPlanFallbackNoSelectiveCandidates") AS INT
    disabledFallbacksBefore := SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled")
    SELECT * FROM TableA, TableB WHERE TableA.ID = TableB.SKU
    IF optimizationsDisabled
        IF SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") <= disabledFallbacksBefore .OR. ;
           SqlOptimizationCount("AccessPlanFallbackNoSelectiveCandidates") != noCandidateFallbacksBefore
            THROW Exception{"Unexpected fallback classification with optimizations disabled"}
        ENDIF
    ELSE
        IF SqlOptimizationCount("AccessPlanFallbackNoSelectiveCandidates") <= noCandidateFallbacksBefore .OR. ;
           SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") != disabledFallbacksBefore
            THROW Exception{"Unselective cross-table comparison should report a safe fallback"}
        ENDIF
    ENDIF
    VerifyTable(2, "Test 5b failed", FALSE)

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
    LOCAL disabled := FALSE AS LOGIC
    AppContext.TryGetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, OUT disabled)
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
        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i) AND EXISTS (SELECT e.Id FROM bitmap_inner e WHERE e.Id = p.Id)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(2, "Membership bitmap should retain the complete correlated WHERE", TRUE, {{4}, {2}})
        IF SqlOptimizationCount("ExistsExecutions") - existsBefore != IIF(disabled, 5, 2)
            THROW Exception{"Membership bitmap should reduce correlated EXISTS executions"}
        ENDIF

        LOCAL scalarBefore := SqlOptimizationCount("ScalarExecutions") AS INT
        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_outer p WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i WHERE i.Id = 4) AND 1 = (SELECT COUNT(*) FROM bitmap_inner e WHERE e.Id = p.Id)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(1, "Membership candidates should retain the correlated scalar predicate", TRUE, {{4}})
        IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(disabled, 5, 1)
            THROW Exception{"Membership bitmap should reduce correlated scalar executions"}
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
        before := SqlOptimizationCount("MembershipBitmaps")
        SELECT p.Id FROM bitmap_temporal_outer p ;
            WHERE p.Id IN (SELECT i.Id FROM bitmap_inner i) AND ;
                  EXISTS (SELECT e.Id FROM bitmap_temporal_inner e WHERE e.Id = p.Id AND ;
                      e.Dte = p.Dte AND e.Stamp = p.Stamp AND e.Active = p.Active)
        VerifySqlOptimization("MembershipBitmaps", before)
        VerifyTable(2, "Date/datetime/logical correlated EXISTS should stay eligible for membership pruning", TRUE, ;
            {{4}, {2}})
        IF SqlOptimizationCount("ExistsExecutions") - temporalExistsBefore != IIF(disabled, 3, 2)
            THROW Exception{"Composite temporal EXISTS should run only for membership candidates when optimized"}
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
        VerifyTable(3, "Indexed OR preserves results for a function in the residual", TRUE, {{1}, {3}, {6}})
        IF SqlOptimizationCount("IndexedOrPlans") != plans
            THROW Exception{"Indexed OR should leave function calls to ordinary WHERE evaluation"}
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
            "indexed_or_miss", "indexed_or_function", "indexed_or_empty", "indexed_or_ordered", "indexed_or_rows"}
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
            __SqlSelect("SELECT Id FROM typed_bitmap_rows WHERE " + predicate + ;
                " OR Units = 1 ORDER BY Id INTO CURSOR typed_bitmap_result")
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

