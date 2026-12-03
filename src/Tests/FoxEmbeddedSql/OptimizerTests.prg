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

#include "foxcmd.xh"

FUNCTION TestQueryOptimizer() AS VOID
    ? "Testing Query Optimizer functionality..."

    CREATE CURSOR test_optimizer_table ;
        (Id N(5), Name Character(20), Age N(3), City Character(20))

    IF !Used()
        THROW Exception{"Failed: Failed to create optimizer test table"}
    ENDIF

    IF Verbose
        ? "Created test table for optimizer testing"
    ENDIF

    INSERT INTO test_optimizer_table VALUES (1, "John Doe", 30, "New York")
    INSERT INTO test_optimizer_table VALUES (2, "Jane Smith", 25, "Boston")
    INSERT INTO test_optimizer_table VALUES (3, "Bob Johnson", 35, "New York")
    INSERT INTO test_optimizer_table VALUES (4, "Alice Brown", 30, "Chicago")
    INSERT INTO test_optimizer_table VALUES (5, "Charlie Wilson", 40, "New York")

    // Test simple WHERE clause first
    IF Verbose
        ? "Testing simple WHERE clause..."
    ENDIF

    SELECT * FROM test_optimizer_table WHERE Age > 25
    VerifyTable(4, "Failed: Expected 4 records from simple WHERE", TRUE)

    // Test complex WHERE clause that would benefit from optimization
    IF Verbose
        ? "Testing complex WHERE clause with optimizer..."
    ENDIF

    SELECT * FROM test_optimizer_table WHERE Age > 25 .AND. City = "New York"
    VerifyTable(3, "Failed: Expected 3 records from complex WHERE", TRUE)

    // Test with index optimization - create an index on Age field
    IF Verbose
        ? "Testing index optimization..."
    ENDIF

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
    IF Verbose
        ? "SELECT * FROM test_optimizer_table WHERE Age > 25"
    ENDIF

    SELECT * FROM test_optimizer_table WHERE Age > 25
    VerifyTable(4, "Failed: Expected 4 records from indexed WHERE", TRUE)

    // Test with equality condition on indexed field
    IF Verbose
        ? "Testing equality condition with index..."
        ? "SELECT * FROM test_optimizer_table WHERE Age = 30"
    ENDIF

    SELECT * FROM test_optimizer_table WHERE Age = 30
    VerifyTable(2, "Failed: Expected 2 records from equality WHERE", TRUE)

    // Test with multiple conditions where one uses index
    IF Verbose
        ? "Testing multiple conditions with index..."
        ? "SELECT * FROM test_optimizer_table WHERE Age = 30 .AND. City = 'New York'"
    ENDIF

    SELECT * FROM test_optimizer_table WHERE Age = 30 .AND. City = "New York"
    VerifyTable(1, "Failed: Expected 1 record from indexed multi-condition WHERE", TRUE)

    // Clear the index and test without optimization for comparison
    IF Verbose
        ? "Testing without index (clearing index)..."
        ? "SELECT * FROM test_optimizer_table WHERE Age > 25 (without index)"
    ENDIF

    DbSetIndex(NULL)

    SELECT * FROM test_optimizer_table WHERE Age > 25
    VerifyTable(4, "Failed: Expected 4 records from simple WHERE (no index)", TRUE)

    USE IN test_optimizer_table

    RETURN

FUNCTION QueryOptimizerIndexSeekCount() AS INT
    RETURN QueryOptimizerDiagnostic("IndexEqualitySeeks")

FUNCTION QueryOptimizerDiagnostic(name AS STRING) AS INT
    VAR diagnostics := System.Reflection.Assembly.Load("XSharp.Data"):GetType( ;
        "XSharp.Data.Query.QueryOptimizerDiagnostics", TRUE)
    VAR counter := diagnostics:GetField(name, ;
        System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.NonPublic)
    RETURN (INT)counter:GetValue(NULL)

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
    ? ""
    ? "=== Testing Multi-Table Query Optimizer ==="
    ? ""

    CREATE CURSOR TableA (ID N(5), Value C(10))
    CREATE CURSOR TableB (SKU N(5), Price N(8,2))

    IF Verbose
        ? "Created test tables:"
    ENDIF

    INSERT INTO TableA VALUES (1, "Item A1")
    INSERT INTO TableA VALUES (2, "Item A2")
    INSERT INTO TableA VALUES (3, "Item A3")

    INSERT INTO TableB VALUES (103, 9.99)
    INSERT INTO TableB VALUES (105, 19.99)
    INSERT INTO TableB VALUES (403, 29.99)
    INSERT INTO TableB VALUES (1, 39.99)
    INSERT INTO TableB VALUES (2, 49.99)

    IF Verbose
        ? "TableA:", DbSelectArea("TableA"), "records:", RecCount()
        ? "TableB:", DbSelectArea("TableB"), "records:", RecCount()
    ENDIF

    // Test 1: Single-table WHERE (baseline)
    Title("Test 1: Single-table WHERE")
    SELECT * FROM TableA WHERE ID = 2
    VerifyTable(1, "Test 1 failed", FALSE)

    // Test 2: AND of independent single-table conditions (KEY TEST FOR PHASE 1)
    Title("Test 2: AND of independent single-table conditions")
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
    Title("Test 3: OR of independent single-table conditions")
    // Explanation: Cross join creates 15 rows. TableA.ID=1 matches 5 rows, TableB.SKU=105 matches 3 rows, overlap is 1 row
    // Total matching = 5 + 3 - 1 (overlap) = 7 unique rows
    SELECT * FROM TableA, TableB WHERE TableA.ID = 1 .OR. TableB.SKU = 105
    VerifyTable(7, "Test 3 failed", FALSE)

    // Test 4: Multiple AND conditions across tables
    Title("Test 4: Multiple independent single-table conditions")
    SELECT * FROM TableA, TableB WHERE TableA.ID = 2 .AND. TableA.Value = "Item A2" .AND. TableB.SKU = 103
    VerifyTable(1, "Test 4 failed", FALSE)

    // Test 5: Cross-table comparison (not optimizable)
    Title("Test 5: Cross-table comparison")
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
    Title("Test 5b: Cross-table predicate fallback")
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
    Title("Test 6: Complex nested conditions")
    SELECT * FROM TableA, TableB WHERE (TableA.ID = 1 .OR. TableA.ID = 2) .AND. TableB.SKU >= 103
    VerifyTable(6, "Test 6 failed", FALSE)

    // Test 7: Range operators with independent tables
    Title("Test 7: Range operators")
    SELECT * FROM TableA, TableB WHERE TableA.ID > 1 .AND. TableB.Price < 25
    VerifyTable(4, "Test 7 failed", FALSE)

    Title("All tests completed successfully")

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

FUNCTION TestMembershipBitmapBenchmark() AS VOID
    CREATE CURSOR bm_bench_outer (Id I)
    CREATE CURSOR bm_bench_inner (Id I)
    FOR LOCAL rowIndex := 1 AS INT TO 80
        INSERT INTO bm_bench_outer VALUES (rowIndex)
    NEXT
    INSERT INTO bm_bench_inner VALUES (1)
    INSERT INTO bm_bench_inner VALUES (2)
    LOCAL switchName := EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch AS STRING
    LOCAL previousSwitch := FALSE AS LOGIC
    LOCAL switchWasSet := AppContext.TryGetSwitch(switchName, OUT previousSwitch) AS LOGIC
    LOCAL timer := Stopwatch{} AS Stopwatch
    LOCAL optimizedMilliseconds AS INT64
    LOCAL baselineMilliseconds AS INT64
    TRY
        AppContext.SetSwitch(switchName, FALSE)
        SELECT COUNT(*) AS Matches FROM bm_bench_outer p WHERE p.Id IN (SELECT i.Id FROM bm_bench_inner i) AND EXISTS (SELECT e.Id FROM bm_bench_inner e WHERE e.Id = p.Id) INTO CURSOR BmBenchResult
        USE IN BmBenchResult
        AppContext.SetSwitch(switchName, TRUE)
        SELECT COUNT(*) AS Matches FROM bm_bench_outer p WHERE p.Id IN (SELECT i.Id FROM bm_bench_inner i) AND EXISTS (SELECT e.Id FROM bm_bench_inner e WHERE e.Id = p.Id) INTO CURSOR BmBenchResult
        USE IN BmBenchResult

        AppContext.SetSwitch(switchName, FALSE)
        LOCAL before := SqlOptimizationCount("MembershipBitmaps") AS INT
        LOCAL candidatesBefore := SqlOptimizationCount("MembershipCandidates") AS INT
        LOCAL scannedBefore := SqlOptimizationCount("MembershipScanned") AS INT
        timer:Restart()
        SELECT COUNT(*) AS Matches FROM bm_bench_outer p WHERE p.Id IN (SELECT i.Id FROM bm_bench_inner i) AND EXISTS (SELECT e.Id FROM bm_bench_inner e WHERE e.Id = p.Id) INTO CURSOR BmBenchResult
        timer:Stop()
        optimizedMilliseconds := timer:ElapsedMilliseconds
        VerifySqlOptimization("MembershipBitmaps", before)
        GO TOP
        IF (LONG)FieldGet(1) != 2 .OR. SqlOptimizationCount("MembershipCandidates") - candidatesBefore != 2 .OR. ;
           SqlOptimizationCount("MembershipScanned") - scannedBefore != 80
            THROW Exception{"Membership benchmark returned incorrect results or candidate counts"}
        ENDIF
        USE IN BmBenchResult

        AppContext.SetSwitch(switchName, TRUE)
        timer:Restart()
        SELECT COUNT(*) AS Matches FROM bm_bench_outer p WHERE p.Id IN (SELECT i.Id FROM bm_bench_inner i) AND EXISTS (SELECT e.Id FROM bm_bench_inner e WHERE e.Id = p.Id) INTO CURSOR BmBenchResult
        timer:Stop()
        baselineMilliseconds := timer:ElapsedMilliseconds
        GO TOP
        IF (LONG)FieldGet(1) != 2
            THROW Exception{"Baseline membership benchmark returned an incorrect count"}
        ENDIF
        IF Verbose
            ? "Membership bitmap milliseconds (optimized, baseline):", optimizedMilliseconds, baselineMilliseconds, "candidates: 2/80"
        ENDIF
    FINALLY
        AppContext.SetSwitch(switchName, IIF(switchWasSet, previousSwitch, FALSE))
        IF Used("BmBenchResult")
            USE IN BmBenchResult
        ENDIF
        IF Used("bm_bench_outer")
            USE IN bm_bench_outer
        ENDIF
        IF Used("bm_bench_inner")
            USE IN bm_bench_inner
        ENDIF
    END TRY
    RETURN

FUNCTION TestSparseOptimizationBenchmark() AS VOID
    CREATE CURSOR sparse_left (Id N(5), MatchFlag N(1))
    CREATE CURSOR sparse_right (Id N(5), MatchFlag N(1))

    FOR LOCAL rowIndex := 1 AS INT TO 100
        INSERT INTO sparse_left VALUES (rowIndex, IIF(rowIndex <= 2, 1, 0))
        INSERT INTO sparse_right VALUES (rowIndex, IIF(rowIndex <= 2, 1, 0))
    NEXT

    LOCAL query := "SELECT COUNT(*) AS PairCount FROM sparse_left a CROSS JOIN sparse_right b WHERE a.MatchFlag = 1 AND b.MatchFlag = 1 INTO CURSOR SparseResult" AS STRING
    LOCAL switchName := EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch AS STRING
    LOCAL previousSwitch := FALSE AS LOGIC
    LOCAL switchWasSet := AppContext.TryGetSwitch(switchName, OUT previousSwitch) AS LOGIC
    LOCAL optimizedMilliseconds AS INT64
    LOCAL baselineMilliseconds AS INT64
    LOCAL timer := Stopwatch{} AS Stopwatch

    TRY
        AppContext.SetSwitch(switchName, FALSE)
        timer:Restart()
        __SqlSelect(query)
        timer:Stop()
        optimizedMilliseconds := timer:ElapsedMilliseconds
        GO TOP
        IF (LONG)FieldGet(1) != 4
            THROW Exception{"Optimized sparse join returned an incorrect count"}
        ENDIF

        AppContext.SetSwitch(switchName, TRUE)
        timer:Restart()
        __SqlSelect(query)
        timer:Stop()
        baselineMilliseconds := timer:ElapsedMilliseconds
        GO TOP
        IF (LONG)FieldGet(1) != 4
            THROW Exception{"Baseline sparse join returned an incorrect count"}
        ENDIF

        IF Verbose
            ? "Sparse join milliseconds (optimized, baseline):", optimizedMilliseconds, baselineMilliseconds
        ENDIF
    FINALLY
        AppContext.SetSwitch(switchName, IIF(switchWasSet, previousSwitch, FALSE))
        IF Used("SparseResult")
            USE IN SparseResult
        ENDIF
        IF Used("sparse_left")
            USE IN sparse_left
        ENDIF
        IF Used("sparse_right")
            USE IN sparse_right
        ENDIF
    END TRY
    RETURN

FUNCTION TestCorrelatedInOptimizationBenchmark() AS VOID
    CREATE CURSOR correlated_bench_parent (Id I NULL)
    CREATE CURSOR correlated_bench_child (Id I NULL)
    FOR LOCAL rowIndex := 1 AS INT TO 200
        INSERT INTO correlated_bench_parent VALUES (rowIndex)
        INSERT INTO correlated_bench_child VALUES (rowIndex)
    NEXT

    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM correlated_bench_parent p WHERE p.Id IN (SELECT c.Id FROM correlated_bench_child c WHERE c.Id = p.Id) INTO CURSOR CorrelatedBenchResult" AS STRING
    LOCAL switchName := EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch AS STRING
    LOCAL previousSwitch := FALSE AS LOGIC
    LOCAL switchWasSet := AppContext.TryGetSwitch(switchName, OUT previousSwitch) AS LOGIC
    LOCAL optimizedMilliseconds AS INT64
    LOCAL baselineMilliseconds AS INT64
    LOCAL timer := Stopwatch{} AS Stopwatch

    TRY
        // Warm both code paths before collecting timings so first-use/JIT costs
        // do not dominate the comparison.
        AppContext.SetSwitch(switchName, FALSE)
        __SqlSelect(query)
        USE IN CorrelatedBenchResult

        AppContext.SetSwitch(switchName, TRUE)
        __SqlSelect(query)
        USE IN CorrelatedBenchResult

        AppContext.SetSwitch(switchName, FALSE)
        LOCAL plansBefore := SqlOptimizationCount("CorrelatedInPlans") AS INT
        timer:Restart()
        __SqlSelect(query)
        timer:Stop()
        VerifySqlOptimization("CorrelatedInPlans", plansBefore)
        optimizedMilliseconds := timer:ElapsedMilliseconds
        GO TOP
        IF (LONG)FieldGet(1) != 200
            THROW Exception{"Optimized correlated IN returned an incorrect count"}
        ENDIF
        USE IN CorrelatedBenchResult

        AppContext.SetSwitch(switchName, TRUE)
        plansBefore := SqlOptimizationCount("CorrelatedInPlans")
        timer:Restart()
        __SqlSelect(query)
        timer:Stop()
        VerifySqlOptimization("CorrelatedInPlans", plansBefore)
        baselineMilliseconds := timer:ElapsedMilliseconds
        GO TOP
        IF (LONG)FieldGet(1) != 200
            THROW Exception{"Baseline correlated IN returned an incorrect count"}
        ENDIF

        IF Verbose
            ? "Correlated IN milliseconds (optimized, baseline):", optimizedMilliseconds, baselineMilliseconds
        ENDIF
    FINALLY
        AppContext.SetSwitch(switchName, IIF(switchWasSet, previousSwitch, FALSE))
        IF Used("CorrelatedBenchResult")
            USE IN CorrelatedBenchResult
        ENDIF
        IF Used("correlated_bench_parent")
            USE IN correlated_bench_parent
        ENDIF
        IF Used("correlated_bench_child")
            USE IN correlated_bench_child
        ENDIF
    END TRY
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

FUNCTION TestRushmoreMultiTagBenchmark() AS VOID
    CREATE CURSOR rm_bench_tbl (Id I, Category I, Score I, Tag C(10))
    FOR LOCAL rowIndex := 1 AS INT TO 2000
        INSERT INTO rm_bench_tbl VALUES (rowIndex, rowIndex % 100, rowIndex, "T" + AllTrim(Str(rowIndex % 10)))
    NEXT
    DbSelectArea("rm_bench_tbl")
    IF !DbCreateOrder("CatTag",, "Category") .OR. !DbCreateOrder("ScoreTag",, "Score")
        THROW Exception{"Failed to create Rushmore benchmark orders"}
    ENDIF
    // No active order: exercises multi-tag Rushmore discovery, index-only
    // bitmap construction, and direct RecordBitmap.NextMatch + DbGoto skips.
    OrdSetFocus(0)

    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM rm_bench_tbl WHERE Category = 42 AND Score >= 1500 INTO CURSOR RmMultiTagBenchResult" AS STRING
    LOCAL switchName := EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch AS STRING
    LOCAL previousSwitch := FALSE AS LOGIC
    LOCAL switchWasSet := AppContext.TryGetSwitch(switchName, OUT previousSwitch) AS LOGIC
    LOCAL optimizedMilliseconds AS INT64
    LOCAL baselineMilliseconds AS INT64
    LOCAL timer := Stopwatch{} AS Stopwatch

    TRY
        AppContext.SetSwitch(switchName, FALSE)
        __SqlSelect(query)
        USE IN RmMultiTagBenchResult

        AppContext.SetSwitch(switchName, TRUE)
        __SqlSelect(query)
        USE IN RmMultiTagBenchResult

        AppContext.SetSwitch(switchName, FALSE)
        LOCAL seeksBefore := QueryOptimizerIndexSeekCount() AS INT
        timer:Restart()
        __SqlSelect(query)
        timer:Stop()
        optimizedMilliseconds := timer:ElapsedMilliseconds
        LOCAL seeksUsed := QueryOptimizerIndexSeekCount() - seeksBefore AS INT
        IF seeksUsed < 2
            THROW Exception{"Rushmore multi-tag benchmark expected at least 2 index seeks; got " + seeksUsed:ToString()}
        ENDIF
        GO TOP
        IF (LONG)FieldGet(1) != 5
            THROW Exception{"Optimized Rushmore multi-tag benchmark returned an incorrect count"}
        ENDIF
        USE IN RmMultiTagBenchResult

        AppContext.SetSwitch(switchName, TRUE)
        seeksBefore := QueryOptimizerIndexSeekCount()
        timer:Restart()
        __SqlSelect(query)
        timer:Stop()
        baselineMilliseconds := timer:ElapsedMilliseconds
        IF QueryOptimizerIndexSeekCount() != seeksBefore
            THROW Exception{"Baseline Rushmore multi-tag benchmark should not perform index seeks"}
        ENDIF
        GO TOP
        IF (LONG)FieldGet(1) != 5
            THROW Exception{"Baseline Rushmore multi-tag benchmark returned an incorrect count"}
        ENDIF

        IF Verbose
            ? "Rushmore multi-tag milliseconds (optimized, baseline):", optimizedMilliseconds, baselineMilliseconds, "seeks:", seeksUsed
        ENDIF
    FINALLY
        AppContext.SetSwitch(switchName, IIF(switchWasSet, previousSwitch, FALSE))
        IF Used("RmMultiTagBenchResult")
            USE IN RmMultiTagBenchResult
        ENDIF
        IF Used("rm_bench_tbl")
            USE IN rm_bench_tbl
        ENDIF
    END TRY
    RETURN

FUNCTION TestIndexJoinBenchmark() AS VOID
    CREATE CURSOR idx_join_bench_left (Id I, JoinId I)
    CREATE CURSOR idx_join_bench_right (JoinId I, Val I, Active L)
    FOR LOCAL rowIndex := 1 AS INT TO 200
        INSERT INTO idx_join_bench_left VALUES (rowIndex, rowIndex)
    NEXT
    FOR LOCAL rowIndex := 1 AS INT TO 400
        INSERT INTO idx_join_bench_right VALUES (rowIndex, rowIndex * 10, (rowIndex % 2) == 0)
    NEXT
    DbSelectArea("idx_join_bench_right")
    IF !DbCreateOrder("JoinIdTag",, "JoinId")
        THROW Exception{"Failed to create index join benchmark order"}
    ENDIF
    OrdSetFocus("JoinIdTag")

    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM idx_join_bench_left lhs INNER JOIN idx_join_bench_right rhs ON lhs.JoinId = rhs.JoinId AND rhs.Active = .T. INTO CURSOR IdxJoinBenchResult" AS STRING
    LOCAL switchName := EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch AS STRING
    LOCAL previousSwitch := FALSE AS LOGIC
    LOCAL switchWasSet := AppContext.TryGetSwitch(switchName, OUT previousSwitch) AS LOGIC
    LOCAL optimizedMilliseconds AS INT64
    LOCAL baselineMilliseconds AS INT64
    LOCAL timer := Stopwatch{} AS Stopwatch

    TRY
        AppContext.SetSwitch(switchName, FALSE)
        __SqlSelect(query)
        USE IN IdxJoinBenchResult

        AppContext.SetSwitch(switchName, TRUE)
        __SqlSelect(query)
        USE IN IdxJoinBenchResult

        AppContext.SetSwitch(switchName, FALSE)
        LOCAL joinsBefore := SqlOptimizationCount("IndexJoins") AS INT
        timer:Restart()
        __SqlSelect(query)
        timer:Stop()
        optimizedMilliseconds := timer:ElapsedMilliseconds
        VerifySqlOptimization("IndexJoins", joinsBefore)
        GO TOP
        IF (LONG)FieldGet(1) != 100
            THROW Exception{"Optimized index join benchmark returned an incorrect count"}
        ENDIF
        USE IN IdxJoinBenchResult

        AppContext.SetSwitch(switchName, TRUE)
        joinsBefore := SqlOptimizationCount("IndexJoins")
        timer:Restart()
        __SqlSelect(query)
        timer:Stop()
        baselineMilliseconds := timer:ElapsedMilliseconds
        VerifySqlOptimization("IndexJoins", joinsBefore)
        GO TOP
        IF (LONG)FieldGet(1) != 100
            THROW Exception{"Baseline index join benchmark returned an incorrect count"}
        ENDIF

        IF Verbose
            ? "Index join milliseconds (optimized, baseline):", optimizedMilliseconds, baselineMilliseconds
        ENDIF
    FINALLY
        AppContext.SetSwitch(switchName, IIF(switchWasSet, previousSwitch, FALSE))
        IF Used("IdxJoinBenchResult")
            USE IN IdxJoinBenchResult
        ENDIF
        IF Used("idx_join_bench_left")
            USE IN idx_join_bench_left
        ENDIF
        IF Used("idx_join_bench_right")
            USE IN idx_join_bench_right
        ENDIF
    END TRY
    RETURN

FUNCTION TestAutoIncHashJoinBenchmark() AS VOID
    CREATE CURSOR autoinc_bench_parent (Id I AUTOINC, Name C(10), Tag C(4))
    CREATE CURSOR autoinc_bench_child (ParentId I, Val I)
    FOR LOCAL rowIndex := 1 AS INT TO 250
        INSERT INTO autoinc_bench_parent(Name, Tag) VALUES ("P" + AllTrim(Str(rowIndex)), "A")
        INSERT INTO autoinc_bench_child VALUES (rowIndex, rowIndex * 5)
    NEXT

    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM autoinc_bench_parent p INNER JOIN autoinc_bench_child c ON p.Id = c.ParentId INTO CURSOR AutoIncHashBenchResult" AS STRING
    LOCAL switchName := EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch AS STRING
    LOCAL previousSwitch := FALSE AS LOGIC
    LOCAL switchWasSet := AppContext.TryGetSwitch(switchName, OUT previousSwitch) AS LOGIC
    LOCAL optimizedMilliseconds AS INT64
    LOCAL baselineMilliseconds AS INT64
    LOCAL timer := Stopwatch{} AS Stopwatch

    TRY
        AppContext.SetSwitch(switchName, FALSE)
        __SqlSelect(query)
        USE IN AutoIncHashBenchResult

        AppContext.SetSwitch(switchName, TRUE)
        __SqlSelect(query)
        USE IN AutoIncHashBenchResult

        AppContext.SetSwitch(switchName, FALSE)
        LOCAL joinsBefore := SqlOptimizationCount("HashJoins") AS INT
        timer:Restart()
        __SqlSelect(query)
        timer:Stop()
        optimizedMilliseconds := timer:ElapsedMilliseconds
        VerifySqlOptimization("HashJoins", joinsBefore)
        GO TOP
        IF (LONG)FieldGet(1) != 250
            THROW Exception{"Optimized AUTOINC hash join benchmark returned an incorrect count"}
        ENDIF
        USE IN AutoIncHashBenchResult

        AppContext.SetSwitch(switchName, TRUE)
        joinsBefore := SqlOptimizationCount("HashJoins")
        timer:Restart()
        __SqlSelect(query)
        timer:Stop()
        baselineMilliseconds := timer:ElapsedMilliseconds
        VerifySqlOptimization("HashJoins", joinsBefore)
        GO TOP
        IF (LONG)FieldGet(1) != 250
            THROW Exception{"Baseline AUTOINC hash join benchmark returned an incorrect count"}
        ENDIF

        IF Verbose
            ? "AUTOINC hash join milliseconds (optimized, baseline):", optimizedMilliseconds, baselineMilliseconds
        ENDIF
    FINALLY
        AppContext.SetSwitch(switchName, IIF(switchWasSet, previousSwitch, FALSE))
        IF Used("AutoIncHashBenchResult")
            USE IN AutoIncHashBenchResult
        ENDIF
        IF Used("autoinc_bench_parent")
            USE IN autoinc_bench_parent
        ENDIF
        IF Used("autoinc_bench_child")
            USE IN autoinc_bench_child
        ENDIF
    END TRY
    RETURN

FUNCTION TestGroupedExpressionBenchmark() AS VOID
    CREATE CURSOR grp_bench_tbl (GrpKey C(16), Val I)
    FOR LOCAL g := 1 AS INT TO 500
        LOCAL lbl := IIF(g % 2 == 0, "O'Grp" + AllTrim(Str(g)), "Grp" + AllTrim(Str(g))) AS STRING
        INSERT INTO grp_bench_tbl VALUES (lbl, g)
        INSERT INTO grp_bench_tbl VALUES (lbl, g * 2)
        INSERT INTO grp_bench_tbl VALUES (lbl, g * 3)
    NEXT

    LOCAL query := "SELECT GrpKey, SUM(Val) AS TotalVal, AVG(Val) AS AvgVal, COUNT(*) AS Cnt FROM grp_bench_tbl GROUP BY GrpKey HAVING SUM(Val) >= 300 ORDER BY TotalVal DESC INTO CURSOR GrpBenchResult" AS STRING
    LOCAL timer := Stopwatch{} AS Stopwatch
    LOCAL elapsedMilliseconds AS INT64

    TRY
        // Warm up single-compile grouped expression evaluation before timing.
        __SqlSelect(query)
        USE IN GrpBenchResult

        timer:Restart()
        __SqlSelect(query)
        timer:Stop()
        elapsedMilliseconds := timer:ElapsedMilliseconds
        IF RecCount() != 451
            THROW Exception{"Grouped expression benchmark expected 451 groups; got " + RecCount():ToString()}
        ENDIF
        GO TOP
        IF (LONG)FieldGet(2) != 3000 .OR. (LONG)FieldGet(4) != 3
            THROW Exception{"Grouped expression benchmark returned an unexpected top group"}
        ENDIF

        IF Verbose
            ? "Grouped expression milliseconds (500 groups / 1500 rows):", elapsedMilliseconds
        ENDIF
    FINALLY
        IF Used("GrpBenchResult")
            USE IN GrpBenchResult
        ENDIF
        IF Used("grp_bench_tbl")
            USE IN grp_bench_tbl
        ENDIF
    END TRY
    RETURN

