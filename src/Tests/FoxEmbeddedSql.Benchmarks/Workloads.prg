USING System
USING XSharp.VFP

#include "FoxProSql.xh"

FUNCTION SparseOptimizationBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR sparse_left (Id N(5), MatchFlag N(1))
    CREATE CURSOR sparse_right (Id N(5), MatchFlag N(1))

    FOR LOCAL rowIndex := 1 AS INT TO 100
        INSERT INTO sparse_left VALUES (rowIndex, IIF(rowIndex <= 2, 1, 0))
        INSERT INTO sparse_right VALUES (rowIndex, IIF(rowIndex <= 2, 1, 0))
    NEXT

    LOCAL query := "SELECT COUNT(*) AS PairCount FROM sparse_left a CROSS JOIN sparse_right b WHERE a.MatchFlag = 1 AND b.MatchFlag = 1 INTO CURSOR SparseResult" AS STRING

    ReportBenchmark(query, "SparseResult", warmups, iterations, ;
        { => VerifyResultCount(4) }, TRUE)
    RETURN

FUNCTION CorrelatedInOptimizationBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR correlated_bench_parent (Id I NULL)
    CREATE CURSOR correlated_bench_child (Id I NULL)
    FOR LOCAL rowIndex := 1 AS INT TO 200
        INSERT INTO correlated_bench_parent VALUES (rowIndex)
        INSERT INTO correlated_bench_child VALUES (rowIndex)
    NEXT

    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM correlated_bench_parent p WHERE p.Id IN (SELECT c.Id FROM correlated_bench_child c WHERE c.Id = p.Id) INTO CURSOR CorrelatedBenchResult" AS STRING

    ReportBenchmark(query, "CorrelatedBenchResult", warmups, iterations, ;
        { => VerifyResultCount(200) }, TRUE, { disabled => CheckOptimizerCounter("CorrelatedInPlans") })
    RETURN

FUNCTION MembershipBitmapBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR bm_bench_outer (Id I)
    CREATE CURSOR bm_bench_inner (Id I)
    FOR LOCAL rowIndex := 1 AS INT TO 80
        INSERT INTO bm_bench_outer VALUES (rowIndex)
    NEXT
    INSERT INTO bm_bench_inner VALUES (1)
    INSERT INTO bm_bench_inner VALUES (2)

    LOCAL query := "SELECT COUNT(*) AS Matches FROM bm_bench_outer p WHERE p.Id IN (SELECT i.Id FROM bm_bench_inner i) AND EXISTS (SELECT e.Id FROM bm_bench_inner e WHERE e.Id = p.Id) INTO CURSOR BmBenchResult" AS STRING

    ReportBenchmark(query, "BmBenchResult", warmups, iterations, ;
        { => VerifyResultCount(2) }, TRUE, { disabled => CheckMembershipCounters(disabled) })
    RETURN

FUNCTION RushmoreMultiTagBenchmark(warmups AS INT, iterations AS INT) AS VOID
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

    ReportBenchmark(query, "RmMultiTagBenchResult", warmups, iterations, ;
        { => VerifyResultCount(5) }, TRUE, { disabled => CheckRushmoreSeeks(disabled) })
    RETURN

FUNCTION IndexJoinBenchmark(warmups AS INT, iterations AS INT) AS VOID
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

    ReportBenchmark(query, "IdxJoinBenchResult", warmups, iterations, ;
        { => VerifyResultCount(100) }, TRUE, { disabled => CheckOptimizerCounter("IndexJoins") })
    RETURN

FUNCTION AutoIncHashJoinBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR autoinc_bench_parent (Id I AUTOINC, Name C(10), Tag C(4))
    CREATE CURSOR autoinc_bench_child (ParentId I, Val I)
    FOR LOCAL rowIndex := 1 AS INT TO 250
        INSERT INTO autoinc_bench_parent(Name, Tag) VALUES ("P" + AllTrim(Str(rowIndex)), "A")
        INSERT INTO autoinc_bench_child VALUES (rowIndex, rowIndex * 5)
    NEXT

    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM autoinc_bench_parent p INNER JOIN autoinc_bench_child c ON p.Id = c.ParentId INTO CURSOR AutoIncHashBenchResult" AS STRING

    ReportBenchmark(query, "AutoIncHashBenchResult", warmups, iterations, ;
        { => VerifyResultCount(250) }, TRUE, { disabled => CheckOptimizerCounter("HashJoins") })
    RETURN

FUNCTION GroupedExpressionBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR grp_bench_tbl (GrpKey C(16), Val I)
    FOR LOCAL g := 1 AS INT TO 500
        LOCAL lbl := IIF(g % 2 == 0, "O'Grp" + AllTrim(Str(g)), "Grp" + AllTrim(Str(g))) AS STRING
        INSERT INTO grp_bench_tbl VALUES (lbl, g)
        INSERT INTO grp_bench_tbl VALUES (lbl, g * 2)
        INSERT INTO grp_bench_tbl VALUES (lbl, g * 3)
    NEXT

    LOCAL query := "SELECT GrpKey, SUM(Val) AS TotalVal, AVG(Val) AS AvgVal, COUNT(*) AS Cnt FROM grp_bench_tbl GROUP BY GrpKey HAVING SUM(Val) >= 300 ORDER BY TotalVal DESC INTO CURSOR GrpBenchResult" AS STRING

    ReportBenchmark(query, "GrpBenchResult", warmups, iterations, { => VerifyGroupedResult() }, FALSE)
    RETURN

FUNCTION VerifyGroupedResult() AS VOID
    IF RecCount() != 451
        THROW Exception{"Expected 451 groups, got " + RecCount():ToString()}
    ENDIF
    DbGoTop()
    IF (LONG)FieldGet(2) != 3000 .OR. (LONG)FieldGet(4) != 3
        THROW Exception{"Grouped expression benchmark returned an unexpected top group"}
    ENDIF
    RETURN

FUNCTION VerifyResultCount(expected AS INT) AS VOID
    IF RecCount() != 1
        THROW Exception{"Expected a single aggregate row"}
    ENDIF
    DbGoTop()
    LOCAL actual := (INT)FieldGet(1) AS INT
    IF actual != expected
        THROW Exception{i"Expected aggregate count {expected}, got {actual}"}
    ENDIF
    RETURN

// Capture counters before executing SQL and validate their deltas after timing.
FUNCTION CheckOptimizerCounter(name AS STRING) AS Action
    LOCAL previous := SqlOptimizationCount(name) AS INT
    RETURN { => VerifySqlOptimization(name, previous) }

FUNCTION CheckMembershipCounters(disabled AS LOGIC) AS Action
    IF disabled
        RETURN NULL
    ENDIF
    LOCAL bitmaps := SqlOptimizationCount("MembershipBitmaps") AS INT
    LOCAL candidates := SqlOptimizationCount("MembershipCandidates") AS INT
    LOCAL scanned := SqlOptimizationCount("MembershipScanned") AS INT
    RETURN { => VerifyMembershipCounters(bitmaps, candidates, scanned) }

FUNCTION VerifyMembershipCounters(bitmaps AS INT, candidates AS INT, scanned AS INT) AS VOID
    VerifySqlOptimization("MembershipBitmaps", bitmaps)
    IF SqlOptimizationCount("MembershipCandidates") - candidates != 2 .OR. ;
       SqlOptimizationCount("MembershipScanned") - scanned != 80
        THROW Exception{"Expected the membership bitmap to select 2 of 80 candidate rows"}
    ENDIF
    RETURN

FUNCTION CheckRushmoreSeeks(disabled AS LOGIC) AS Action
    LOCAL previous := QueryOptimizerIndexSeekCount() AS INT
    RETURN { => VerifyRushmoreSeeks(previous, disabled) }

FUNCTION VerifyRushmoreSeeks(previous AS INT, disabled AS LOGIC) AS VOID
    LOCAL seeks := QueryOptimizerIndexSeekCount() - previous AS INT
    IF (disabled .AND. seeks != 0) .OR. (!disabled .AND. seeks < 2)
        THROW Exception{i"Unexpected number of Rushmore index seeks: {seeks}"}
    ENDIF
    RETURN
