USING System
USING System.Collections.Generic
USING System.Diagnostics
USING XSharp.VFP

#include "FoxProSql.xh"

FUNCTION NtxAccessBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    VAR path := System.IO.Path.Combine(SetDefault(), "ntx_data.dbf")
    IF !DbCreate(path, {{"id", "N", 8, 0}}, "DBFNTX", TRUE, "ntx_data")
        THROW Exception{"Cannot create DBFNTX source"}
    ENDIF
    FOR VAR row := 1 TO 20000
        DbAppend()
        FieldPut(1, row % 10000)
    NEXT
    DbCommit()
    Console.WriteLine("  DBFNTX aggregate")
    ReportBenchmark("SELECT COUNT(1) AS total FROM ntx_data INTO CURSOR hits", "hits", warmups, iterations, ;
        { => VerifyResultCount(20000) }, FALSE)
    DbSelectArea("ntx_data")
    IF !DbCreateIndex(path + ".ntx", "id", {|| FieldGet(1)}, FALSE)
        THROW Exception{"Cannot create NTX order"}
    ENDIF
    OrdSetFocus(0)
    Console.WriteLine("  DBFNTX equality")
    ReportBenchmark("SELECT COUNT(*) AS total FROM ntx_data WHERE id=4001 INTO CURSOR hits", "hits", warmups, iterations, ;
        { => VerifyResultCount(2) }, FALSE)
    Console.WriteLine("  DBFNTX membership")
    ReportBenchmark("SELECT COUNT(*) AS total FROM ntx_data WHERE id IN (202,4001,9811) INTO CURSOR hits", ;
        "hits", warmups, iterations, { => VerifyResultCount(6) }, FALSE)
    Console.WriteLine("  DBFNTX bounded range")
    ReportBenchmark("SELECT COUNT(*) AS total FROM ntx_data WHERE id BETWEEN 4001 AND 4050 INTO CURSOR hits", ;
        "hits", warmups, iterations, { => VerifyResultCount(100) }, FALSE)
    CREATE CURSOR wanted (id N(8))
    FOR VAR n := 1 TO 10
        INSERT INTO wanted VALUES (n)
    NEXT
    Console.WriteLine("  DBFNTX join")
    ReportBenchmark("SELECT COUNT(*) AS total FROM wanted w JOIN ntx_data d ON d.id=w.id INTO CURSOR hits", ;
        "hits", warmups, iterations, { => VerifyResultCount(20) }, FALSE)
    RETURN

FUNCTION SourceAndSchemaSetupBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR setup_left (Id I, A C(4), B C(4), C1 C(4), D1 C(4), E C(4), F1 C(4), G C(4))
    CREATE CURSOR setup_right (Id I, A C(4), B C(4), C1 C(4), D1 C(4), E C(4), F1 C(4), G C(4))
    INSERT INTO setup_left VALUES (1, "a", "b", "c", "d", "e", "f", "g")
    INSERT INTO setup_right VALUES (1, "a", "b", "c", "d", "e", "f", "g")

    ReportBenchmark("SELECT l.*, r.* FROM setup_left l JOIN setup_right r ON l.Id = r.Id INTO CURSOR SetupResult", ;
        "SetupResult", warmups, iterations, { => VerifySourceAndSchemaSetup() }, FALSE)
    RETURN

STATIC FUNCTION VerifySourceAndSchemaSetup() AS VOID
    VerifyResultCount(1)
    IF FCount() != 16
        THROW Exception{"Unexpected wildcard field count"}
    ENDIF
    RETURN

FUNCTION StatementSetupBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    VAR fields := "col1 I"
    FOR VAR n := 2 TO 64
        fields += i", col{n} I"
    NEXT
    __SqlCreateCursor("CREATE CURSOR setup_wide (" + fields + ")")
    CREATE CURSOR setup_keys (id I, grp I)
    VAR target := " INTO CURSOR setup_out"
    LOCAL measure := { query, columns, lastName =>
        Console.WriteLine("  " + query)
        ReportBenchmark(query + target, "setup_out", warmups, iterations, { =>
            IF _TALLY != 0 .OR. RecCount() != 0 .OR. FCount() != columns .OR. !String.Equals(FieldName((DWORD)columns), lastName, StringComparison.OrdinalIgnoreCase)
                THROW Exception{"Unexpected empty result schema for " + query}
            ENDIF
        }, FALSE)
    } AS Action<STRING, INT, STRING>
    measure("SELECT col64 FROM setup_wide", 1, "COL64")
    measure("SELECT w.*, k.* FROM setup_wide w JOIN setup_keys k ON w.col1 = k.id", 66, "GRP")
    measure("SELECT w.*, (SELECT k.grp FROM setup_keys k WHERE k.id = w.col1) AS hit FROM setup_wide w", 65, "HIT")

    // Both probes match the eight odd IDs. Only the two-group probe can reuse scalar results.
    FOR VAR n := 1 TO 16
        INSERT INTO setup_keys VALUES (n, 1 + (n - 1) % 2)
        IF n % 2 == 1
            INSERT INTO setup_wide (col1) VALUES (n)
        ENDIF
    NEXT
    FOREACH VAR key IN <STRING>{"grp", "id"}
        VAR hits := SqlOptimizationCount("CorrelatedScalarCacheHits")
        VAR query := "SELECT COUNT(*) FROM setup_keys k WHERE 2 = " + ;
            i"(SELECT COUNT(*) + 1 FROM setup_wide w WHERE w.col1 = k.{key})"
        Console.WriteLine("  " + query)
        ReportBenchmark(query + target, "setup_out", warmups, iterations, { => VerifyResultCount(8) }, FALSE, ;
            { disabled => CheckOptimizerCounter("CorrelatedScalarCachePlans") })
        IF SqlOptimizationCount("CorrelatedScalarCacheHits") - hits != IIF(key == "grp", 14, 0) * (warmups + iterations)
            THROW Exception{"Unexpected scalar cache hits for " + query}
        ENDIF
    NEXT
    RETURN

FUNCTION StreamingProjectionBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR stream_bench (Id I, Label C(16))
    FOR LOCAL rowIndex := 1 AS INT TO 20000
        INSERT INTO stream_bench VALUES (rowIndex, "projection")
    NEXT

    ReportBenchmark("SELECT Id, Label FROM stream_bench INTO CURSOR StreamResult", ;
        "StreamResult", warmups, iterations, { => VerifyStreamingProjection(20000) }, FALSE)
    RETURN

FUNCTION MacroStringCountsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR macro_rows (label C(6), qty N(6,2))
    FOR VAR n := 1 TO 10000
        INSERT INTO macro_rows VALUES ("abcdef", IIF(n % 2 == 1, 2.9, 1.9))
    NEXT

    BenchmarkFoxArrayModes({ =>
        ReportBenchmark("SELECT LEFT(label,qty)+RIGHT(label,qty) AS part FROM macro_rows INTO CURSOR macro_out", ;
            "macro_out", warmups, iterations, { => VerifyMacroStringCounts() }, FALSE)
    })
    RETURN

STATIC FUNCTION BenchmarkFoxArrayModes(measure AS Action) AS VOID
    VAR options := ((XSharp.Runtime.MacroCompiler)RuntimeState.MacroCompiler):Options
    VAR previous := options:FoxParenArrayAccess
    TRY
        FOREACH VAR fox2 IN <LOGIC>{FALSE, TRUE}
            options:FoxParenArrayAccess := fox2
            Console.WriteLine("  " + IIF(fox2, "/fox2+", "/fox2-"))
            measure()
        NEXT
    FINALLY
        options:FoxParenArrayAccess := previous
    END TRY
    RETURN

STATIC FUNCTION VerifyMacroStringCounts() AS VOID
    IF RecCount() != 10000 .OR. (STRING)FieldGet(1) != "abef"
        THROW Exception{"Unexpected macro projection"}
    ENDIF
    DbGoBottom()
    IF ((STRING)FieldGet(1)):TrimEnd() != "af"
        THROW Exception{"Unexpected fractional string count"}
    ENDIF
    RETURN

FUNCTION NestedStringsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR str_rows (id I, label C(6), qty N(6,2) NULL)
    FOR VAR n := 1 TO 10000
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, "abcdef")
        FieldPut(3, IIF(n % 4 == 0, (USUAL).NULL., (USUAL)2.9))
    NEXT

    BenchmarkFoxArrayModes({ =>
        Console.WriteLine("  Single function")
        ReportBenchmark("SELECT LEFT(label,qty) FROM str_rows INTO CURSOR str_out", ;
            "str_out", warmups, iterations, { => VerifyStringPart("ab") }, FALSE)
        Console.WriteLine("  Nested projection")
        ReportBenchmark("SELECT RIGHT(LEFT(label,qty),1), PADL(STR(id,6),10,'0'), " + ;
            "LEFT(PADR(label,20),10), RIGHT(REPLICATE(label,3),5) FROM str_rows INTO CURSOR str_out", ;
            "str_out", warmups, iterations, { =>
                IF (STRING)FieldGet(2) != "0000     1" .OR. (STRING)FieldGet(3) != "abcdef    " .OR. ;
                    (STRING)FieldGet(4) != "bcdef"
                    THROW Exception{"Unexpected nested string projection"}
                ENDIF
                VerifyStringPart("b")
            }, FALSE)
        Console.WriteLine("  Nested predicate")
        ReportBenchmark("SELECT id FROM str_rows WHERE RIGHT(LEFT(label,qty),1)=='b' INTO CURSOR str_out", ;
            "str_out", warmups, iterations, { =>
                IF RecCount() != 7500 .OR. (INT)FieldGet(1) != 1
                    THROW Exception{"Unexpected nested string filter"}
                ENDIF
            }, FALSE)
    })
    RETURN

STATIC FUNCTION VerifyStringPart(expected AS STRING) AS VOID
    IF RecCount() != 10000 .OR. (STRING)FieldGet(1) != expected
        THROW Exception{"Unexpected string projection"}
    ENDIF
    DbGoBottom()
    IF !IsNull(FieldGet(1))
        THROW Exception{"Expected a NULL string"}
    ENDIF
    RETURN

FUNCTION DirectFieldsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR exact_rows (id I, rev I, grp I, qty N(8,2), label C(16), score I)
    FOREACH VAR rows IN <INT>{16, 10000}
        FOR VAR n := (INT)RecCount() + 1 TO rows
            DbAppend()
            FieldPut(1, n)
            FieldPut(2, 10001 - n)
            FieldPut(3, (n - 1) % 10)
            FieldPut(4, n + 0.25)
            FieldPut(5, "row " + n:ToString())
            FieldPut(6, n % 100)
        NEXT
        FOREACH VAR columns IN <STRING>{"id", "id, rev, grp, qty, label, score, rev AS rev2, label AS label2", "id + 0 AS calc"}
            Console.WriteLine(i"  {rows} rows, {columns}")
            VAR wide := columns:Contains(",")
            ReportBenchmark(i"SELECT {columns} FROM exact_rows INTO CURSOR exact_out", "exact_out", warmups, iterations, { =>
                VerifyStreamingProjection(rows)
                IF wide .AND. (FCount() != 8 .OR. (INT)FieldGet(7) != 10001 - rows .OR. ;
                    RTrim((STRING)FieldGet(8)) != "row " + rows:ToString())
                    THROW Exception{"Unexpected repeated projection values"}
                ENDIF
            }, FALSE)
        NEXT
        DbSelectArea("exact_rows")
    NEXT

    INDEX ON id TAG byid
    OrdSetFocus(0)
    ReportBitmapRows(warmups, iterations, "id <= 9000 AND rev > 5000 AND rev <= 7500", 2501, 1, 2500)
    ReportBitmapRows(warmups, iterations, "id <= 9000 ORDER BY rev", 9000, -1, 9000)
    ReportExactAggregate(warmups, iterations, "SUM(id), MAX(id)", <INT>{50005000, 10000})
    VAR query := "SELECT grp, SUM(id), AVG(id), MIN(id), MAX(id) FROM exact_rows GROUP BY grp ORDER BY grp"
    Console.WriteLine("  " + query)
    ReportBenchmark(query + " INTO CURSOR exact_out", "exact_out", warmups, iterations, { =>
        VerifyTopRows(10)
        FOR VAR g := 0 TO 9
            DbGoTo(g + 1)
            IF (INT)FieldGet(1) != g .OR. (INT)FieldGet(2) != (4996 + g) * 1000 .OR. ;
                (INT)FieldGet(3) != 4996 + g .OR. (INT)FieldGet(4) != 1 + g .OR. (INT)FieldGet(5) != 9991 + g
                THROW Exception{"Unexpected grouped aggregate values"}
            ENDIF
        NEXT
    }, FALSE)
    RETURN

FUNCTION DirectJoinFieldsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(1200)
    SELECT id, rev, grp, bucket FROM exact_rows WHERE id <= 2 INTO CURSOR pair_keys READWRITE
    SELECT id, rev, grp FROM pair_keys INTO CURSOR last_keys READWRITE
    VAR target := " INTO CURSOR exact_out"
    VAR pair := " FROM exact_rows a JOIN pair_keys b ON a.bucket = b.grp"
    Console.WriteLine("  Hash join")
    ReportBenchmark("SELECT COUNT(*)" + pair + target, "exact_out", warmups, iterations, ;
        { => VerifyResultCount(1200) }, TRUE, { disabled => CheckOptimizerCounter("HashJoins") })
    SELECT id FROM exact_rows INTO CURSOR lookup_keys
    Console.WriteLine("  Index join")
    ReportBenchmark("SELECT COUNT(*) FROM lookup_keys b JOIN exact_rows a ON b.id = a.rev" + target, ;
        "exact_out", warmups, iterations, { => VerifyResultCount(1200) }, FALSE, { disabled => CheckOptimizerCounter("IndexJoins") })

    Console.WriteLine("  Repeated join expression analysis")
    ReportBenchmark("SELECT a.id + b.id AS total, a.rev + b.rev AS revsum FROM pair_keys a " + ;
        "JOIN last_keys b ON a.id = b.id AND b.rev > 0 WHERE a.id > 0 ORDER BY total" + target, ;
        "exact_out", warmups, iterations, { => VerifyTopRows(2) }, TRUE)

    // Two rows per lookup keep the unoptimized three-way product small.
    VAR joins := pair + " JOIN last_keys c ON b.bucket = c.grp"
    Console.WriteLine("  Three-way residual")
    ReportBenchmark("SELECT COUNT(*)" + joins + " WHERE a.id < a.rev AND b.id > c.id" + target, ;
        "exact_out", warmups, iterations, { => VerifyResultCount(300) }, TRUE)
    Console.WriteLine("  Three-way projection")
    ReportBenchmark("SELECT a.id, a.rev, a.grp, a.bucket, b.id, b.rev, c.id, c.rev" + joins + target, ;
        "exact_out", warmups, iterations, { =>
            VerifyStreamingProjection(1200)
            FOR VAR n := 1 TO 1200
                DbGoTo(n)
                VAR g := n % 2
                VerifyJoinFields(<INT>{n, 1201 - n, (n - 1) % 100, g, g + 1, 1200 - g, 2 - g, 1199 + g})
            NEXT
        }, TRUE)
    Console.WriteLine("  Repeated group inputs")
    ReportBenchmark("SELECT a.bucket, SUM(a.id), MAX(a.id), SUM(a.id), SUM(b.id), SUM(c.id)" + joins + ;
        " GROUP BY a.bucket ORDER BY 1" + target, "exact_out", warmups, iterations, { =>
            VerifyTopRows(2)
            FOR VAR g := 0 TO 1
                DbGoTo(g + 1)
                VAR total := 600 * (601 - g)
                VerifyJoinFields(<INT>{g, total, 1200 - g, total, 600 * (g + 1), 600 * (2 - g)})
            NEXT
        }, TRUE)
    RETURN

STATIC FUNCTION VerifyJoinFields(expected AS INT[]) AS VOID
    IF FCount() != expected:Length
        THROW Exception{"Unexpected joined field count"}
    ENDIF
    FOR VAR i := 1 TO expected:Length
        IF (INT)FieldGet(i) != expected[i]
            THROW Exception{i"Unexpected joined value in column {i}"}
        ENDIF
    NEXT
    RETURN

FUNCTION StreamingUnionAllBenchmark(warmups AS INT, iterations AS INT) AS VOID
    // Both branches contain the same rows for IDs 5001 through 10000.
    CREATE CURSOR union_src (Id I, ShiftedId I, C1 I, C2 I, C3 I, C4 I, C5 I, C6 I, C7 I)
    FOR VAR n := 1 TO 10000
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, n + 5000)
        FOR VAR col := 3 TO 9
            FieldPut(col, n % 5000 + col)
        NEXT
    NEXT
    FOREACH VAR extra IN <STRING>{"", ",C1,C2,C3,C4,C5,C6,C7"}
        VAR columns := IIF(extra:Length == 0, 1, 8)
        Console.WriteLine(i"  20000 rows x {columns} cols")
        VAR query := i"SELECT Id{extra} FROM union_src UNION ALL SELECT ShiftedId{extra} FROM union_src INTO CURSOR union_result"
        ReportBenchmark(query, "union_result", warmups, iterations, { =>
            IF _TALLY != 20000 .OR. RecCount() != 20000 .OR. FCount() != columns
                THROW Exception{"Unexpected UNION ALL result size"}
            ENDIF
            FOREACH VAR row IN <INT>{1, 5001, 10000, 10001, 15000, 20000}
                DbGoTo(row)
                VAR expected := IIF(row <= 10000, row, row - 5000)
                IF (INT)FieldGet(1) != expected .OR. (columns == 8 .AND. (INT)FieldGet(8) != expected % 5000 + 9)
                    THROW Exception{i"Unexpected UNION ALL result at row {row}"}
                ENDIF
            NEXT
        }, TRUE, { disabled => CheckOptimizerCounter("StreamingUnionAll") })
    NEXT
    RETURN

FUNCTION BufferedUnionBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(1024, TRUE)
    FOREACH VAR extra IN <STRING>{"", ",rev,grp,bucket,descr"}
        FOREACH VAR branches IN <INT>{2, 8, 16}
            // Disjoint ranges grow the prefix on every UNION. The mixed chain repeats each range twice.
            VAR mixed := branches == 8
            VAR query := i"SELECT id{extra} FROM exact_rows"
            VAR offset := 0
            FOR VAR n := 1 TO branches - 1
                VAR keepDuplicates := mixed .AND. n % 2 == 0
                IF !mixed .OR. keepDuplicates
                    offset += 1024
                ENDIF
                query += IIF(keepDuplicates, " UNION ALL ", " UNION ") + i"SELECT id + {offset}{extra} FROM exact_rows"
            NEXT
            VAR count := offset + 1024
            VAR label := i"{branches} branches, {count} unique rows, id{extra}"
            ReportResultRows(warmups, iterations, query, count, 1, 1, label)
            IF branches == 16
                ReportResultRows(warmups, iterations, query + " ORDER BY 1 DESC", count, count, -1, label + " ordered")
            ENDIF
        NEXT
    NEXT
    RETURN

FUNCTION DistinctRowsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(20000)
    VAR ids := "SELECT DISTINCT id FROM exact_rows"
    ReportResultRows(warmups, iterations, ids, 20000, 1, 1)
    ReportResultRows(warmups, iterations, "SELECT DISTINCT grp FROM exact_rows", 100, 0, 1)
    ReportResultRows(warmups, iterations, ids + " ORDER BY 1", 20000, 1, 1)
    ReportResultRows(warmups, iterations, ids + " ORDER BY id DESC", 20000, 20000, -1)
    ReportResultRows(warmups, iterations, ids + " ORDER BY rev", 20000, 20000, -1)
    ReportResultRows(warmups, iterations, "SELECT DISTINCT grp FROM exact_rows ORDER BY grp DESC", 100, 99, -1)

    VAR topIds := "SELECT DISTINCT TOP 10 id FROM exact_rows ORDER BY "
    ReportResultRows(warmups, iterations, topIds + "id DESC", 10, 20000, -1)
    ReportResultRows(warmups, iterations, topIds + "id", 10, 1, 1)
    ReportResultRows(warmups, iterations, topIds + "grp", 200, 1, 100)
    // The final partial cycle has better scores for groups 0 through 94. Only the first score counts.
    ReportResultRows(warmups, iterations, "SELECT DISTINCT TOP 10 grp FROM exact_rows WHERE id <= 19995 ORDER BY rev", 10, 99, -1)
    ReportResultRows(warmups, iterations, "SELECT DISTINCT MAX(grp) FROM exact_rows GROUP BY id ORDER BY 1", 100, 0, 1)
    ReportResultRows(warmups, iterations, "SELECT DISTINCT MAX(rev) FROM exact_rows GROUP BY id ORDER BY 1", 20000, 1, 1)

    ReportResultRows(warmups, iterations, "SELECT DISTINCT grp,bucket,grp AS g,bucket AS b FROM exact_rows", 100, 0, 1)
    ReportResultRows(warmups, iterations, "SELECT DISTINCT id,rev,grp,bucket FROM exact_rows", 20000, 1, 1)
    RETURN

FUNCTION TopPercentBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(20000)
    SELECT id, rev, grp FROM exact_rows INTO CURSOR no_tags
    FOREACH VAR source IN <STRING>{"no_tags", "exact_rows"}
        FOREACH VAR pct IN <INT>{1, 12, 80}
            VAR query := i"SELECT TOP {pct} PERCENT id,rev,grp FROM {source} ORDER BY id DESC"
            ReportResultRows(warmups, iterations, query, pct * 200, 20000, -1)
        NEXT
        // The cutoff falls inside the first group of 200 tied keys.
        ReportResultRows(warmups, iterations, i"SELECT TOP 0.5 PERCENT id FROM {source} ORDER BY grp", 200, 1, 100)
    NEXT
    ReportResultRows(warmups, iterations, "SELECT TOP 1 PERCENT id FROM exact_rows WHERE id <= 5000 ORDER BY id DESC", 50, 5000, -1)
    RETURN

FUNCTION GroupedResultsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(20000)
    FOREACH VAR threshold IN <INT>{0, 100, 20000}
        VAR query := "SELECT SUM(rev) AS total,id FROM exact_rows GROUP BY id"
        IF threshold > 0
            query += i" HAVING SUM(rev) <= {threshold}"
        ENDIF
        ReportResultRows(warmups, iterations, query + " ORDER BY 1", IIF(threshold == 0, 20000, threshold), 1, 1)
    NEXT

    // rev decreases with each group. Ascending order evicts a row on every offer after the first ten.
    FOREACH VAR ordering IN <STRING>{"2", "total", "2 DESC", "MIN(grp)"}
        VAR query := "SELECT TOP 10 id, SUM(rev) AS total FROM exact_rows GROUP BY id ORDER BY " + ordering
        Console.WriteLine("  " + query)
        ReportBenchmark(query + " INTO CURSOR exact_out", "exact_out", warmups, iterations, { =>
            VAR ties := ordering == "MIN(grp)"
            VAR count := IIF(ties, 200, 10)
            VerifyTopRows(count)
            FOR VAR n := 1 TO count
                DbGoTo(n)
                VAR expected := IIF(ties, 1 + (n - 1) * 100, IIF(ordering == "2 DESC", n, 20001 - n))
                IF (INT)FieldGet(1) != expected .OR. (INT)FieldGet(2) != 20001 - expected
                    THROW Exception{i"Unexpected grouped TOP row {n}"}
                ENDIF
            NEXT
        }, FALSE)
    NEXT
    // The fixed-width text key must produce the same implicit MACHINE order as the numeric key.
    FOREACH VAR key IN <STRING>{"rev", "STR(rev, 5)"}
        VAR query := "SELECT grp, MAX(rev) AS high FROM exact_rows GROUP BY grp, " + key
        Console.WriteLine("  " + query)
        ReportBenchmark(query + " INTO CURSOR exact_out", "exact_out", warmups, iterations, { =>
            VerifyTopRows(20000)
            FOR VAR g := 0 TO 99
                FOR VAR n := 1 TO 200
                    DbGoTo(g * 200 + n)
                    IF (INT)FieldGet(1) != g .OR. (INT)FieldGet(2) != n * 100 - g
                        THROW Exception{"Unexpected implicit group order"}
                    ENDIF
                NEXT
            NEXT
        }, FALSE)
    NEXT
    RETURN

FUNCTION GroupedCountsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(20000)
    LOCAL measure := { key, projection, columns =>
        VAR query := i"SELECT {key}, {projection} FROM exact_rows GROUP BY {key} ORDER BY 1"
        Console.WriteLine("  " + query)
        ReportBenchmark(query + " INTO CURSOR exact_out", "exact_out", warmups, iterations, { =>
            VAR unique := key == "id"
            VAR count := IIF(unique, 20000, 100)
            VerifyTopRows(count)
            FOR VAR n := 1 TO count
                DbGoTo(n)
                IF FCount() != columns .OR. (INT)FieldGet(1) != IIF(unique, n, n - 1)
                    THROW Exception{i"Unexpected group at row {n}"}
                ENDIF
                FOR VAR col := 2 TO columns
                    IF (INT)FieldGet(col) != IIF(unique, 1, 200)
                        THROW Exception{i"Unexpected grouped count at row {n}, column {col}"}
                    ENDIF
                NEXT
            NEXT
        }, FALSE)
    } AS Action<STRING, STRING, INT>
    FOREACH VAR key IN <STRING>{"grp", "id"}
        measure(key, "COUNT(*) AS hits", 2)
        measure(key, "COUNT(1) AS hits", 2)
        measure(key, "COUNT(id) AS hits", 2)
        measure(key, "COUNT(*) AS hits, COUNT(1) AS ones, COUNT(id) AS ids", 4)
    NEXT
    RETURN

// Keep forced collections out of timed samples. HAVING rejects all but one group.
STATIC GLOBAL groupProbeCalls AS INT
STATIC GLOBAL groupProbeBytes := INT64[]{3} AS INT64[]

FUNCTION SqlGroupMemoryProbe(id AS INT) AS INT
    groupProbeCalls++
    IF groupProbeCalls == 1 .OR. groupProbeCalls == 10000 .OR. groupProbeCalls == 20000
        VAR slot := IIF(groupProbeCalls == 1, 1, IIF(groupProbeCalls == 10000, 2, 3))
        groupProbeBytes[slot] := GC.GetTotalMemory(TRUE)
    ENDIF
    RETURN id

FUNCTION GroupedRetentionBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(20000)
    VAR first := List<REAL8>{iterations}
    VAR middle := List<REAL8>{iterations}
    VAR last := List<REAL8>{iterations}
    FOR VAR sample := -warmups TO iterations - 1
        groupProbeCalls := 0
        VAR before := GC.GetTotalMemory(TRUE)
        __SqlSelect("SELECT id, SUM(rev), MAX(bucket), MIN(grp) FROM exact_rows GROUP BY id " + ;
            "HAVING SqlGroupMemoryProbe(id) = 20000 INTO CURSOR exact_out")
        DbSelectArea("exact_out")
        VerifyTopRows(1)
        DbGoTop()
        IF groupProbeCalls != 20000 .OR. (INT)FieldGet(1) != 20000
            THROW Exception{"Unexpected grouped retention sample"}
        ENDIF
        DbCloseArea()
        IF sample >= 0
            first:Add((REAL8)(groupProbeBytes[1] - before))
            middle:Add((REAL8)(groupProbeBytes[2] - before))
            last:Add((REAL8)(groupProbeBytes[3] - before))
        ENDIF
    NEXT
    Console.WriteLine(i"  Median live heap increase in bytes at groups 1, 10000, 20000: " + ;
        i"{SampleMedian(first):F0}, {SampleMedian(middle):F0}, {SampleMedian(last):F0}")
    RETURN

STATIC FUNCTION CreateTemporaryInput(rows AS INT, payload := NULL AS STRING) AS VOID
    IF String.IsNullOrEmpty(payload)
        // At 256 bytes per record, 4094 rows plus the DBF header fit in 1 MiB and 4095 spill.
        CREATE CURSOR temp_input (Id I, Label C(251))
        payload := "projection"
    ELSE
        CREATE CURSOR temp_input (Id I, Notes M)
    ENDIF
    FOR VAR n := 1 TO rows
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, payload)
    NEXT
    DbGoTop()
    RETURN

FUNCTION TemporaryCursorBenchmark(rows AS INT, derived AS LOGIC, warmups AS INT, iterations AS INT, ;
        readOnlyResult := FALSE AS LOGIC, selfReplacing := FALSE AS LOGIC) AS VOID
    CreateTemporaryInput(rows)
    VAR source := IIF(derived, "(SELECT Id, Label FROM temp_input) d", "temp_input")
    LOCAL prepare := NULL AS Func<LOGIC, Action>
    IF selfReplacing
        source := "TempResult"
        // Each sample closes its result. Recreate the source outside the timed query.
        prepare := { disabled =>
            SELECT Id, Label FROM temp_input INTO CURSOR TempResult READWRITE
            VAR area := VoDbGetSelect()
            RETURN { =>
                IF VoDbGetSelect() != area
                    THROW Exception{"Result cursor changed work area"}
                ENDIF
            }
        }
    ENDIF
    VAR query := "SELECT Id, Label FROM " + source + " INTO CURSOR TempResult" + IIF(readOnlyResult, "", " READWRITE")
    VAR fileBacked := FALSE
    ReportBenchmark(query, "TempResult", warmups, iterations, { =>
        VerifyStreamingProjection(rows)
        IF (LOGIC)DbInfo(DBI_READONLY) != readOnlyResult
            THROW Exception{"Unexpected result cursor access mode"}
        ENDIF
        fileBacked := System.IO.File.Exists((STRING)DbInfo(DBI_FULLPATH))
    }, FALSE, prepare)
    Console.WriteLine(i"  {rows} rows, result DBF on disk = {fileBacked}")
    RETURN

FUNCTION TemporaryCursorMemoBenchmark(rows AS INT, memoSize AS INT, warmups AS INT, iterations AS INT) AS VOID
    VAR payload := STRING{c'x', memoSize}
    CreateTemporaryInput(rows, payload)
    VAR dbfOnDisk := FALSE
    VAR fptOnDisk := FALSE
    ReportBenchmark("SELECT Id, Notes FROM temp_input INTO CURSOR TempResult", "TempResult", warmups, iterations, { =>
        VerifyStreamingProjection(rows)
        IF (STRING)FieldGet(2) != payload
            THROW Exception{"Unexpected memo projection"}
        ENDIF
        VAR path := DBF()
        dbfOnDisk := System.IO.File.Exists(path)
        fptOnDisk := System.IO.File.Exists(System.IO.Path.ChangeExtension(path, ".fpt"))
    }, FALSE)
    Console.WriteLine(i"  {rows} rows, {memoSize} bytes per memo, DBF on disk = {dbfOnDisk}, FPT on disk = {fptOnDisk}")
    RETURN

STATIC FUNCTION CreateTemporaryIndexes(cdxCount := 1 AS INT) AS VOID
    // At 16384 rows the wide key spills the CDX even on a narrow DBF.
    INDEX ON STR(Id, 8) + REPLICATE("x", 64) TAG bywide
    IF cdxCount == 2
        VAR idBag := System.IO.Path.Combine(SetDefault(), "alias_ids.cdx")
        INDEX ON Id TAG byid OF (idBag) ADDITIVE
    ELSE
        INDEX ON Id TAG byid
    ENDIF
    RETURN

STATIC FUNCTION SeekTemporaryIndex(rows AS INT) AS VOID
    FOR VAR n := 1 TO 256
        IF !DbSeek(1 + (n * 97) % rows)
            THROW Exception{"Missing CDX key"}
        ENDIF
    NEXT
    RETURN

FUNCTION TemporaryCursorCdxBenchmark(rows AS INT, warmups AS INT, iterations AS INT) AS VOID
    CreateTemporaryInput(rows)
    VAR builds := List<REAL8>{iterations}
    VAR seeks := List<REAL8>{iterations}
    VAR updates := List<REAL8>{iterations}
    VAR allocations := List<REAL8>{iterations}
    VAR allocated := AllocationCounter()
    VAR timer := Stopwatch{}
    VAR fileBacked := FALSE
    FOR VAR sample := -warmups TO iterations - 1
        SELECT Id FROM temp_input INTO CURSOR cdx_work READWRITE
        VAR path := DBF()
        VAR indexPath := System.IO.Path.ChangeExtension(path, ".cdx")
        TRY
            VAR before := IIF(allocated == NULL, 0L, allocated())
            timer:Restart()
            CreateTemporaryIndexes()
            timer:Stop()
            IF sample >= 0
                IF allocated != NULL
                    allocations:Add((REAL8)(allocated() - before))
                ENDIF
                builds:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
            fileBacked := System.IO.File.Exists(indexPath)
            timer:Restart()
            SeekTemporaryIndex(rows)
            timer:Stop()
            IF sample >= 0
                seeks:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
            timer:Restart()
            FOR VAR n := 1 TO 32
                DbGoTo(n)
                FieldPut(1, rows + n)
            NEXT
            DbCommit()
            timer:Stop()
            IF sample >= 0
                updates:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
            IF DbSeek(32) .OR. !DbSeek(rows + 32) .OR. RecNo() != 32 .OR. ;
                    !Seek(Str(rows + 32, 8) + Replicate("x", 64), "cdx_work", "bywide") .OR. RecNo() != 32
                THROW Exception{"Unexpected CDX keys after update"}
            ENDIF
            IF System.IO.File.Exists(path)
                THROW Exception{"Unexpected DBF spill"}
            ENDIF
        FINALLY
            DbCloseArea("cdx_work")
        END TRY
        IF System.IO.File.Exists(indexPath)
            THROW Exception{"Temporary CDX survived close"}
        ENDIF
    NEXT
    Console.WriteLine(i"  {rows} rows, CDX on disk = {fileBacked}")
    Console.WriteLine(i"  Median ms, build two tags {SampleMedian(builds):F3}, 256 seeks {SampleMedian(seeks):F3}, 32 updates {SampleMedian(updates):F3}")
    IF allocations:Count > 0
        Console.WriteLine(i"  Median {SampleMedian(allocations):F0} allocated bytes building indexes")
    ENDIF
    RETURN

FUNCTION SqlFiltersBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(2048)
    FOREACH VAR filtered IN <LOGIC>{FALSE, TRUE}
        Console.WriteLine(IIF(filtered, "  Alias-qualified filter", "  No filter"))
        DbSelectArea("exact_rows")
        IF filtered
            // Match every row so earlier runtimes perform the same work, including the self-join.
            DbSetFilter("exact_rows->id > 0")
        ENDIF
        TRY
            ReportExactAggregate(warmups, iterations, "SUM(bucket)", <INT>{1024})
            MeasureCursorAliases("Indexed self-join", "SELECT COUNT(*) FROM exact_rows a JOIN exact_rows b ON a.id = b.id", ;
                { => VerifyResultCount(2048) }, warmups, iterations)
            DbSelectArea("exact_rows")
            ReportCandidateDml(warmups, iterations, "id = 1024", <INT>{1024}, TRUE)
        FINALLY
            DbSelectArea("exact_rows")
            DbClearFilter()
        END TRY
    NEXT
    RETURN

FUNCTION ExclusiveTableAliasesBenchmark(rows AS INT, warmups AS INT, iterations AS INT) AS VOID
    CreateTemporaryInput(rows)
    SELECT * FROM temp_input INTO TABLE alias_input
    USE alias_input ALIAS alias_src EXCLUSIVE
    IF !RuntimeState.Workareas:CurrentWorkarea:Exclusive
        THROW Exception{"Expected an exclusive table"}
    ENDIF
    MeasureTableAliases(rows, warmups, iterations, "", FALSE)
    RETURN

FUNCTION TemporaryCursorAliasesBenchmark(rows AS INT, warmups AS INT, iterations AS INT, ;
        memoSize := 0 AS INT, cdxCount := 0 AS INT) AS VOID
    VAR memoText := STRING{c'x', memoSize}
    CreateTemporaryInput(rows, memoText)
    IF cdxCount > 0
        SELECT * FROM temp_input INTO CURSOR alias_src READWRITE
        CreateTemporaryIndexes(cdxCount)
        IF BagCount() != cdxCount .OR. (INT)OrdNumber() != 2
            THROW Exception{"Unexpected CDX count or controlling tag"}
        ENDIF
        VAR indexOnDisk := System.IO.File.Exists(System.IO.Path.ChangeExtension(DBF(), ".cdx"))
        Console.WriteLine(i"  Open CDXs = {cdxCount}, structural CDX on disk = {indexOnDisk}")
    ELSE
        SELECT * FROM temp_input INTO CURSOR alias_src
    ENDIF
    MeasureTableAliases(rows, warmups, iterations, memoText, cdxCount > 0)
    RETURN

STATIC FUNCTION MeasureTableAliases(rows AS INT, warmups AS INT, iterations AS INT, memoText AS STRING, indexed AS LOGIC) AS VOID
    IF memoText:Length > 0
        Console.WriteLine(i"  {memoText.Length} bytes per memo")
    ENDIF
    VAR fileBacked := System.IO.File.Exists(DBF())
    Console.WriteLine(i"  {rows} rows, source DBF on disk = {fileBacked}")
    VAR scan := "SELECT COUNT(*) AS matches FROM alias_src a"
    VAR pairs := " JOIN alias_src b ON a.Id = b.Id"
    VAR join := scan + pairs
    LOCAL verify := { => VerifyResultCount(rows) } AS Action
    MeasureCursorAliases("Single source", scan + " WHERE a.Id > 0", verify, warmups, iterations)
    MeasureCursorAliases("Self-join", join, verify, warmups, iterations)
    IF memoText:Length > 0
        MeasureCursorAliases("Self-join with memo projection", "SELECT b.Notes FROM alias_src a" + pairs, { =>
            IF RecCount() != rows .OR. (STRING)FieldGet(1) != memoText
                THROW Exception{"Unexpected memo projection"}
            ENDIF
        }, warmups, iterations)
    ENDIF
    MeasureCursorAliases("Three-way self-join", join + " JOIN alias_src c ON b.Id = c.Id", verify, warmups, iterations)
    // Unordered TOP bounds the number of correlated probes on the full-sized source.
    MeasureCursorAliases("Correlated EXISTS", "SELECT TOP 3 a.Id FROM alias_src a WHERE EXISTS (SELECT 1 FROM alias_src b WHERE b.Id > a.Id)", ;
        { => VerifyStreamingProjection(3) }, warmups, iterations)
    IF indexed
        MeasureIndexedReader(rows, warmups, iterations)
    ENDIF
    RETURN

STATIC FUNCTION MeasureIndexedReader(rows AS INT, warmups AS INT, iterations AS INT) AS VOID
    DbSelectArea("alias_src")
    VAR writer := RuntimeState.Workareas:CurrentWorkarea
    IF writer:Info(XSharp.RDD.Enums.DbInfo.DBI_CURSORSTORAGE, NULL) == NULL
        Console.WriteLine("  Indexed readers unavailable")
        RETURN
    ENDIF
    VAR opens := List<REAL8>{iterations}
    VAR seeks := List<REAL8>{iterations}
    VAR refreshes := List<REAL8>{iterations}
    VAR timer := Stopwatch{}
    DbGoTo(rows)
    FOR VAR sample := -warmups TO iterations - 1
        timer:Restart()
        IF !CoreDb.UseCursorAgain(TRUE, writer, "alias_reader")
            THROW InvalidOperationException{"Could not attach an indexed reader"}
        ENDIF
        timer:Stop()
        TRY
            IF sample >= 0
                opens:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
            OrdSetFocus("byid")
            timer:Restart()
            SeekTemporaryIndex(rows)
            timer:Stop()
            IF sample >= 0
                seeks:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
            timer:Restart()
            // Alternating the last key restores the initial data after each sample.
            FOR VAR n := 1 TO 32
                VAR key := rows + n % 2
                IF !writer:PutValue(1, key) .OR. !writer:GoCold() .OR. !DbSeek(key) .OR. RecNo() != rows
                    THROW Exception{"Indexed reader missed a key change"}
                ENDIF
            NEXT
            timer:Stop()
            IF sample >= 0
                refreshes:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
        FINALLY
            DbCloseArea("alias_reader")
            DbSelectArea("alias_src")
        END TRY
    NEXT
    Console.WriteLine(i"  Reader median ms, open {SampleMedian(opens):F3}, 256 seeks {SampleMedian(seeks):F3}, 32 updates with seek {SampleMedian(refreshes):F3}")
    RETURN

STATIC FUNCTION MeasureCursorAliases(label AS STRING, query AS STRING, verify AS Action, warmups AS INT, iterations AS INT) AS VOID
    query += " INTO CURSOR AliasResult"
    // Count intermediate cursors in a separate execution to keep notifications out of the timings.
    LOCAL copies := 0 AS INT
    LOCAL observe := { sender, args =>
        IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileCreate .AND. ;
            !String.Equals(sender:Alias, "AliasResult", StringComparison.OrdinalIgnoreCase)
            copies++
        ENDIF
    } AS XSharp.DbNotifyEventHandler
    CoreDb.Notify += observe
    TRY
        __SqlSelect(query)
        verify()
        DbCloseArea("AliasResult")
    FINALLY
        CoreDb.Notify -= observe
    END TRY
    Console.WriteLine(i"  {label}, intermediate cursors created = {copies}")
    ReportBenchmark(query, "AliasResult", warmups, iterations, verify, FALSE)
    RETURN

STATIC FUNCTION VerifyStreamingProjection(expected AS INT) AS VOID
    IF _TALLY != expected .OR. RecCount() != expected .OR. (INT)FieldGet(1) != 1
        THROW Exception{"Unexpected streaming projection result"}
    ENDIF
    DbGoBottom()
    IF (INT)FieldGet(1) != expected
        THROW Exception{"Unexpected final streaming projection row"}
    ENDIF
    RETURN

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

    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR member_feed (id I, probe I)
    FOR VAR n := 1 TO 20000
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, n % 2)
    NEXT
    CREATE CURSOR member_rows (id I, item I NULL)
    LOCAL measure := { label, op, expected =>
        Console.WriteLine(i"  {op} over 20000 keys, {label}")
        VAR counter := IIF(op == "= ALL", "CorrelatedQuantifiedPlans", "CorrelatedInPlans")
        ReportBenchmark("SELECT COUNT(*) FROM member_feed p WHERE p.probe " + op + ;
            " (SELECT c.item FROM member_rows c WHERE c.id = p.id) INTO CURSOR member_out", ;
            "member_out", warmups, iterations, { => VerifyResultCount(expected) }, FALSE, ;
            { disabled => CheckOptimizerCounter(counter) })
    } AS Action<STRING, STRING, INT>
    INSERT INTO member_rows SELECT id, 0 AS item FROM member_feed
    measure("one value", "IN", 10000)
    measure("one value", "= ALL", 10000)
    INSERT INTO member_rows SELECT id, 0 AS item FROM member_feed
    measure("duplicate values", "IN", 10000)
    INSERT INTO member_rows SELECT id, 1 AS item FROM member_feed
    measure("two distinct values", "IN", 20000)
    UPDATE member_rows SET item = .NULL.
    measure("NULL only", "NOT IN", 0)
    // One large set beside 19,999 groups containing only NULLs and zero.
    INSERT INTO member_rows SELECT id, 0 AS item FROM member_feed
    INSERT INTO member_rows SELECT 1 AS id, id AS item FROM member_feed
    measure("one hot key", "IN", 10001)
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
        { => VerifyResultCount(2) }, TRUE, { disabled => CheckOptimizerCounter("CorrelatedExistsPlans") })
    RETURN

FUNCTION AdaptiveMembershipBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR member_one (id I)
    INSERT INTO member_one VALUES (256)
    CREATE CURSOR member_keys (id I, repeated I NULL)
    VAR literals := List<STRING>{}
    FOR VAR n := 1 TO 256
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, IIF(n == 256, (USUAL).NULL., (USUAL)((n - 1) % 8 + 1)))
        literals:Add(n:ToString())
    NEXT
    CREATE CURSOR member_rows (id I, bucket I)
    FOR VAR n := 1 TO 4096
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, (n - 1) % 256 + 1)
    NEXT

    LOCAL measure := { label, predicate, expected =>
        Console.WriteLine("  " + label)
        ReportBenchmark("SELECT COUNT(*) FROM member_rows p WHERE " + predicate + " INTO CURSOR member_out", ;
            "member_out", warmups, iterations, { => VerifyResultCount(expected) }, TRUE)
    } AS Action<STRING, STRING, INT>
    FOREACH VAR size IN <INT>{2, 15, 16, 32, 256}
        VAR items := String.Join(",", literals:GetRange(0, size))
        measure(i"IN with {size} literals", i"p.id IN ({items})", size)
        IF size == 16
            measure("INLIST with 16 literals", i"INLIST(p.id, {items})", size)
        ENDIF
    NEXT
    VAR keys := "(SELECT k.id FROM member_keys k)"
    VAR repeated := "(SELECT d.repeated FROM member_keys d)"
    measure("Sparse IN", "p.id IN " + keys, 256)
    measure("Dense IN", "p.bucket IN " + keys, 4096)
    measure("Dense NOT IN", "p.id NOT IN " + keys, 3840)
    measure("NOT IN with duplicates and NULL", "p.bucket NOT IN " + repeated, 0)
    measure("Two IN subqueries", "p.id IN " + keys + " AND p.bucket IN " + repeated, 8)
    Console.WriteLine("  One outer row")
    ReportBenchmark("SELECT COUNT(*) FROM member_one p WHERE p.id IN " + keys + " INTO CURSOR member_out", ;
        "member_out", warmups, iterations, { => VerifyResultCount(1) }, TRUE)

    DbSelectArea("member_rows")
    INDEX ON id TAG byid
    OrdSetFocus(0)
    measure("Indexed sparse IN", "p.id IN " + keys, 256)
    measure("Indexed NOT IN", "p.id NOT IN " + keys, 3840)
    RETURN

FUNCTION SubqueryFieldsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(8)
    CREATE CURSOR corr_rows (id I, grp I)
    FOR VAR n := 1 TO 1600
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, (n - 1) % 8)
    NEXT
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{4}, ;
        " p WHERE p.id = (SELECT c.id FROM corr_rows c WHERE c.id = p.id AND c.grp < 4)")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{4}, ;
        " p WHERE 40000 < (SELECT SUM(c.id) FROM corr_rows c WHERE c.grp = p.grp AND c.id <= 800)")
    // The inequality requires an in-memory scan for each outer row.
    VAR clause := " p WHERE p.id IN (SELECT c.id FROM corr_rows c WHERE c.id <= p.id)"
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{8}, clause)
    Console.WriteLine("  SET OPTIMIZE OFF")
    SET OPTIMIZE OFF
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{8}, clause)
    SET OPTIMIZE ON
    RETURN

FUNCTION AdaptiveCorrelationBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(6400)
    CREATE CURSOR corr_keys (id I, grp I)
    // Two matching pairs, a mismatched group and a missing key, repeated out of order.
    FOR VAR n := 1 TO 4
        INSERT INTO corr_keys VALUES (1, 0)
        INSERT INTO corr_keys VALUES (6400, 99)
        INSERT INTO corr_keys VALUES (7, 7)
        INSERT INTO corr_keys VALUES (6401, 100)
    NEXT
    LOCAL measure := { label, predicate, expected =>
        Console.WriteLine("  " + label)
        ReportBenchmark("SELECT COUNT(*) FROM corr_keys p WHERE " + predicate + " INTO CURSOR corr_out", ;
            "corr_out", warmups, iterations, { => VerifyResultCount(expected) }, FALSE)
    } AS Action<STRING, STRING, INT>
    VAR existsById := "EXISTS (SELECT c.id FROM exact_rows c WHERE c.id = p.id)"
    VAR byGroup := " FROM exact_rows c WHERE c.grp = p.grp)"
    measure("Repeated EXISTS hits and misses", existsById, 12)
    measure("IN with 64 rows per key", "p.id IN (SELECT c.id" + byGroup, 8)
    measure("Scalar lookup", "p.grp = (SELECT c.grp FROM exact_rows c WHERE c.id = p.id)", 8)
    measure("COUNT per key", "64 = (SELECT COUNT(*)" + byGroup, 12)
    measure("SUM per key", "64 = (SELECT SUM(c.bucket)" + byGroup, 4)
    measure("Unindexed EXISTS", "EXISTS (SELECT c.id FROM exact_rows c WHERE c.bucket = p.grp)", 4)

    // Compare equivalent key forms before expanding the outer input.
    measure("EXISTS, parenthesized =", "EXISTS (SELECT c.id FROM exact_rows c WHERE ((c.id)) = (p.id))", 12)
    measure("EXISTS, reversed ==", "EXISTS (SELECT c.id FROM exact_rows c WHERE p.id == c.id)", 12)
    VAR reversedGroup := " FROM exact_rows c WHERE (p.grp) == ((c.grp)))"
    measure("IN, reversed parenthesized ==", "p.id IN (SELECT c.id" + reversedGroup, 8)
    measure("COUNT, reversed parenthesized ==", "64 = (SELECT COUNT(*)" + reversedGroup, 12)
    measure("Unindexed EXISTS, reversed =", "EXISTS (SELECT c.id FROM exact_rows c WHERE (p.grp) = (c.bucket))", 4)

    UPDATE exact_rows SET grp = 0 WHERE id <= 6000
    measure("COUNT with a hot key", "6004 = (SELECT COUNT(*)" + byGroup, 4)
    measure("EXISTS with a hot key", "EXISTS (SELECT c.id" + byGroup, 12)
    INSERT INTO corr_keys SELECT id, grp FROM exact_rows
    DbSelectArea("corr_keys")
    INDEX ON id TAG byid
    OrdSetFocus(0)
    measure("Large outer filtered to one row", "p.id = 42 AND " + existsById, 1)
    measure("Large outer filtered to hits and misses", "p.id IN (42, 43, 6401) AND " + existsById, 2)
    measure("Many distinct outer keys", existsById, 6412)
    RETURN

FUNCTION CorrelationReuseBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(1600)
    CREATE CURSOR corr_keys (id I, grp I)
    FOR VAR n := 1 TO 2
        INSERT INTO corr_keys VALUES (1, 0)
        INSERT INTO corr_keys VALUES (1600, 99)
        INSERT INTO corr_keys VALUES (7, 7)
        INSERT INTO corr_keys VALUES (1601, 100)
    NEXT
    VAR byGroup := " FROM exact_rows c WHERE c.grp = p.grp)"
    VAR target := " INTO CURSOR corr_out"
    Console.WriteLine("  Four aggregate projections per key")
    ReportBenchmark("SELECT (SELECT COUNT(*)" + byGroup + " AS hits, (SELECT SUM(c.bucket)" + byGroup + ;
        " AS total, (SELECT MIN(c.id)" + byGroup + " AS lo, (SELECT MAX(c.id)" + byGroup + ;
        " AS hi FROM corr_keys p" + target, "corr_out", warmups, iterations, { =>
        IF RecCount() != 8
            THROW Exception{"Unexpected aggregate row count"}
        ENDIF
        FOREACH VAR first IN <INT>{1, 100, 8}
            IF (INT)FieldGet(1) != 16 .OR. (INT)FieldGet(2) != 16 * (first % 2) .OR. ;
               (INT)FieldGet(3) != first .OR. (INT)FieldGet(4) != first + 1500
                THROW Exception{"Unexpected correlated aggregate values"}
            ENDIF
            DbSkip()
        NEXT
        IF (INT)FieldGet(1) != 0
            THROW Exception{"Unexpected count for a missing group"}
        ENDIF
    }, FALSE)
    FOREACH VAR comparison IN <STRING>{"= ANY", "<> ALL", "< SOME", ">= ALL"}
        Console.WriteLine("  Correlated " + comparison)
        ReportBenchmark("SELECT COUNT(*) FROM corr_keys p WHERE p.id " + comparison + " (SELECT c.id" + ;
            byGroup + target, "corr_out", warmups, iterations, { => VerifyResultCount(4) }, FALSE)
    NEXT

    // No tags. Each parent matches eight interleaved rows by group or one by id.
    SELECT id FROM exact_rows INTO CURSOR corr_feed READWRITE
    CREATE CURSOR corr_rows (id I, grp I)
    FOR VAR n := 1 TO 12800
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, (n - 1) % 1600 + 1)
    NEXT
    LOCAL measure := { projection, columns, hits =>
        Console.WriteLine("  " + projection)
        ReportBenchmark("SELECT " + projection + " FROM corr_feed p" + target, "corr_out", warmups, iterations, { =>
            VerifyTopRows(1600)
            FOR VAR n := 1 TO 1600
                DbGoTo(n)
                IF FCount() != columns .OR. (INT)FieldGet(1) != hits .OR. ;
                   (columns == 3 .AND. ((INT)FieldGet(2) != hits .OR. (INT)FieldGet(3) != hits)) .OR. ;
                   ((columns == 2 .OR. columns == 4) .AND. (INT)FieldGet(2) != 8 * n + 44800) .OR. ;
                   (columns == 4 .AND. ((INT)FieldGet(3) != n .OR. (INT)FieldGet(4) != n + 11200))
                    THROW Exception{i"Unexpected correlated aggregate values for group {n}"}
                ENDIF
            NEXT
        }, FALSE, { disabled => CheckOptimizerCounter("CorrelatedScalarPlans") })
    } AS Action<STRING, INT, INT>
    byGroup := " FROM corr_rows c WHERE c.grp = p.id)"
    VAR count := "(SELECT COUNT(*)" + byGroup + " AS hits"
    VAR literal := "(SELECT COUNT(1)" + byGroup + " AS hits"
    VAR total := ", (SELECT SUM(c.id)" + byGroup + " AS total"
    measure(count, 1, 8)
    measure(literal, 1, 8)
    measure("(SELECT COUNT(c.id)" + byGroup + " AS hits", 1, 8)
    measure("(SELECT COUNT(*) FROM corr_rows c WHERE c.id = p.id) AS hits", 1, 1)
    measure(count + ", (SELECT COUNT(c.id)" + byGroup + " AS ids, (SELECT CNT(1)" + byGroup + " AS ones", 3, 8)
    measure(count + total, 2, 8)
    measure(literal + total, 2, 8)
    measure(count + total + ", (SELECT MIN(c.id)" + byGroup + " AS lo, (SELECT MAX(c.id)" + byGroup + " AS hi", 4, 8)
    RETURN

FUNCTION CorrelationRangesBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(8192)
    SELECT id FROM exact_rows INTO CURSOR corr_rows READWRITE
    INDEX ON id TAG byid
    OrdSetFocus(0)
    VAR child := " FROM corr_rows c WHERE c.id = p.id)"
    VAR hit := " AND EXISTS (SELECT c.id" + child
    VAR narrow := " p WHERE p.id BETWEEN 6101 AND 6132"
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{1}, " p WHERE p.id = 6101" + hit)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{32}, narrow + hit)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{32}, " p WHERE p.id >= 6101 AND p.id < 6133" + hit)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{64}, " p WHERE p.id > 8128" + hit)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{65}, " p WHERE p.id > 8127" + hit)
    VAR query := "SELECT p.id, (SELECT COUNT(*)" + child + " AS hits, (SELECT SUM(c.id)" + child + " AS total FROM exact_rows" + narrow
    Console.WriteLine("  " + query)
    ReportBenchmark(query + " INTO CURSOR corr_out", "corr_out", warmups, iterations, { =>
        VerifyTopRows(32)
        FOR VAR n := 1 TO 32
            DbGoTo(n)
            IF (INT)FieldGet(1) != 6100 + n .OR. (INT)FieldGet(2) != 1 .OR. (INT)FieldGet(3) != 6100 + n
                THROW Exception{"Unexpected correlated aggregate values"}
            ENDIF
        NEXT
    }, FALSE)
    RETURN

FUNCTION CorrelationFilteringBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(16)
    CREATE CURSOR corr_rows (id I, grp I, maybe I NULL)
    FOR VAR n := 1 TO 4096
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, IIF(n <= 3072, 0, 1))
        FieldPut(3, IIF(n % 4 == 0, (USUAL).NULL., (USUAL)n))
    NEXT
    INDEX ON id TAG byid
    INDEX ON grp TAG bygrp
    OrdSetFocus(0)
    VAR hit := " p WHERE EXISTS (SELECT c.id FROM corr_rows c WHERE c.id = p.id AND "
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{8}, hit + "c.id <= 8)")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{8}, hit + "c.id > 8)")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{16}, hit + "c.grp = 0)")
    VAR byGroup := " FROM corr_rows c WHERE c.grp = p.bucket)"
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{8}, " p WHERE 3072 = (SELECT COUNT(*)" + byGroup)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{8}, " p WHERE 3072 = (SELECT COUNT(1)" + byGroup)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{8}, " p WHERE 3072 = (SELECT COUNT(c.id)" + byGroup)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{8}, " p WHERE 2304 = (SELECT COUNT(c.maybe)" + byGroup)
    RETURN

FUNCTION QuantifiedComparisonsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(1600)
    CREATE CURSOR corr_keys (grp I, item I)
    FOR VAR n := 1 TO 128
        INSERT INTO corr_keys VALUES (0, 0)
    NEXT
    // Groups of 16, 800 and a static list of 1600. Zero matches the first inequality in every list.
    FOREACH VAR clause IN <STRING>{" WHERE c.grp = p.grp", " WHERE c.bucket = p.grp", ""}
        FOREACH VAR comparison IN <STRING>{"= ANY", "< ANY", "< ALL"}
            VAR query := "SELECT COUNT(*) FROM corr_keys p WHERE p.item " + comparison + " (SELECT c.id FROM exact_rows c" + clause + ")"
            Console.WriteLine("  " + query)
            ReportBenchmark(query + " INTO CURSOR corr_out", "corr_out", warmups, iterations, ;
                { => VerifyResultCount(IIF(comparison == "= ANY", 0, 128)) }, FALSE)
        NEXT
    NEXT
    RETURN

FUNCTION ExactSelectionBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR exact_rows (id I, bucket I, score I NULL)
    FOR VAR n := 1 TO 20000
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, n % 2)
        FieldPut(3, IIF(n % 100 == 0, (USUAL).NULL., (USUAL)(n - 10000)))
    NEXT
    INDEX ON id TAG byid
    INDEX ON score TAG byscore
    OrdSetFocus(0)

    Console.WriteLine("  Project id WHERE id <= 18000")
    ReportBenchmark("SELECT id FROM exact_rows WHERE id <= 18000 INTO CURSOR exact_out", ;
        "exact_out", warmups, iterations, { => VerifyStreamingProjection(18000) }, FALSE)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{20000})
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{20000}, " WHERE id > 0")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{19936}, " WHERE id BETWEEN 33 AND 19968")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{19935}, " WHERE id > 65")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{200}, " WHERE id <= 200")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{18000}, " WHERE id <= 18000")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{9000}, " WHERE id <= 18000 AND bucket = 1")
    ReportExactAggregate(warmups, iterations, "MIN(id)", <INT>{1})
    ReportExactAggregate(warmups, iterations, "MAX(id)", <INT>{20000})
    ReportExactAggregate(warmups, iterations, "MIN(id), MAX(id)", <INT>{1, 20000})
    ReportExactAggregate(warmups, iterations, "MIN(score), MAX(score)", <INT>{-9999, 9999})
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{200}, " WHERE NVL(score,0) = 0 AND VARTYPE(score) = 'X'")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{10000}, " WHERE EVL(bucket,2) = 2 AND !ISBLANK(score)")
    RETURN

STATIC FUNCTION ReportExactAggregate(warmups AS INT, iterations AS INT, projection AS STRING, ;
        expected AS INT[], whereClause := "" AS STRING) AS VOID
    Console.WriteLine(i"  {projection}{whereClause}")
    VAR query := i"SELECT {projection} FROM exact_rows{whereClause} INTO CURSOR exact_out"
    ReportBenchmark(query, "exact_out", warmups, iterations, { =>
        VerifyResultCount(expected[1])
        IF FCount() != expected:Length
            THROW Exception{"Unexpected aggregate result for " + query}
        ENDIF
        FOR VAR i := 2 TO expected:Length
            IF (INT)FieldGet(i) != expected[i]
                THROW Exception{"Unexpected aggregate value for " + query}
            ENDIF
        NEXT
    }, FALSE)
    RETURN

STATIC FUNCTION PrepareBitmapRows(rows AS INT, wide := FALSE AS LOGIC) AS VOID
    SET OPTIMIZE ON
    SET DELETED OFF
    IF wide
        CREATE CURSOR exact_rows (id I, rev I, grp I, bucket I, descr C(128))
    ELSE
        CREATE CURSOR exact_rows (id I, rev I, grp I, bucket I)
    ENDIF
    FOR VAR n := 1 TO rows
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, rows + 1 - n)
        FieldPut(3, (n - 1) % 100)
        FieldPut(4, n % 2)
        IF wide
            FieldPut(5, "row " + n:ToString())
        ENDIF
    NEXT
    INDEX ON id TAG byid
    INDEX ON rev TAG byrev
    INDEX ON grp TAG bygrp
    OrdSetFocus(0)
    RETURN

FUNCTION DirectAggregatesBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(10000)
    ReportExactAggregate(warmups, iterations, "COUNT(1)", <INT>{10000})
    ReportExactAggregate(warmups, iterations, "COUNT(1)", <INT>{9000}, " WHERE id BETWEEN 101 AND 9100")
    ReportExactAggregate(warmups, iterations, "MIN(id), CNT(1), MAX(id)", <INT>{101, 9000, 9100}, " WHERE id BETWEEN 101 AND 9100")
    ReportExactAggregate(warmups, iterations, "COUNT(bucket)", <INT>{10000})
    ReportExactAggregate(warmups, iterations, "COUNT(*), COUNT(id), CNT(rev)", <INT>{10000, 10000, 10000})
    ReportExactAggregate(warmups, iterations, "COUNT(id), MIN(id), MAX(id)", <INT>{10000, 1, 10000})
    ReportExactAggregate(warmups, iterations, "MIN(id), COUNT(*), MAX(id)", <INT>{101, 9000, 9100}, " WHERE id BETWEEN 101 AND 9100")
    ReportExactAggregate(warmups, iterations, "MIN(id), MAX(grp)", <INT>{1, 99})
    ReportExactAggregate(warmups, iterations, "COUNT(*), MIN(rev), MAX(grp)", <INT>{10000, 1, 99})
    ReportExactAggregate(warmups, iterations, "(SELECT COUNT(bucket) FROM exact_rows WHERE id > 1000) AS hits", ;
        <INT>{9000}, " s WHERE s.id = 1")
    ReportExactAggregate(warmups, iterations, "SUM(id), SUM(id), SUM(id)", <INT>{50005000, 50005000, 50005000})
    VAR query := "SELECT grp, SUM(id) AS total, SUM(id) AS repeated FROM exact_rows " + ;
        "GROUP BY grp HAVING SUM(id) > 500000 ORDER BY SUM(id) DESC"
    Console.WriteLine("  " + query)
    ReportBenchmark(query + " INTO CURSOR exact_out", "exact_out", warmups, iterations, { =>
        VerifyTopRows(50)
        FOR VAR i := 1 TO 50
            DbGoTo(i)
            VAR total := (5051 - i) * 100
            IF (INT)FieldGet(1) != 100 - i .OR. (INT)FieldGet(2) != total .OR. (INT)FieldGet(3) != total
                THROW Exception{"Unexpected grouped aggregate values"}
            ENDIF
        NEXT
    }, FALSE)
    RETURN

FUNCTION SharedAggregatesBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(10001)
    ReportExactAggregate(warmups, iterations, "SUM(id)", <INT>{50015001})
    ReportExactAggregate(warmups, iterations, "SUM(id), AVG(id), COUNT(id)", <INT>{50015001, 5001, 10001})
    ReportExactAggregate(warmups, iterations, "COUNT(DISTINCT id), SUM(DISTINCT id), AVG(DISTINCT id)", <INT>{10001, 50015001, 5001})
    FOREACH VAR count IN <INT>{10001, 100}
        VAR query := "SELECT id, SUM(id) AS total, AVG(id) AS mean, COUNT(id) AS hits FROM exact_rows GROUP BY id"
        IF count == 100
            query += " HAVING SUM(id) <= 100"
        ENDIF
        Console.WriteLine("  " + query)
        ReportBenchmark(query + " ORDER BY id INTO CURSOR exact_out", "exact_out", warmups, iterations, { =>
            VerifyTopRows(count)
            FOR VAR n := 1 TO count
                DbGoTo(n)
                IF (INT)FieldGet(1) != n .OR. (INT)FieldGet(2) != n .OR. (INT)FieldGet(3) != n .OR. (INT)FieldGet(4) != 1
                    THROW Exception{"Unexpected grouped aggregate values"}
                ENDIF
            NEXT
        }, FALSE)
    NEXT
    RETURN

FUNCTION RangeAccessBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(10000)
    FOREACH VAR excluded IN <INT>{0, 64, 65, 100, 1000, 2500, 5000, 7500, 9000, 9900}
        ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{10000 - excluded}, i" WHERE id > {excluded}")
    NEXT
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{100}, " WHERE id <= 100")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{9000}, " WHERE id BETWEEN 501 AND 9500")
    ReportExactAggregate(warmups, iterations, "SUM(id)", <INT>{45004500}, " WHERE grp BETWEEN 5 AND 94")

    // Both ends of the rev index miss the first 500 records.
    ReportBitmapRows(warmups, iterations, "id BETWEEN 501 AND 9500 ORDER BY rev", 9500, -1)
    ReportExactAggregate(warmups, iterations, "MIN(rev), MAX(rev)", <INT>{501, 9500}, " WHERE id BETWEEN 501 AND 9500")
    ReportExactAggregate(warmups, iterations, "(SELECT MIN(rev) FROM exact_rows WHERE id <= 9000) AS lo", ;
        <INT>{1001}, " s WHERE s.id = 1")
    DbCloseArea("exact_rows")

    PrepareTypedBitmapRows()
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{9900}, " WHERE dayval > {^2024-04-09}")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{9000}, " WHERE qty BETWEEN 501.25 AND 9500.25")
    RETURN

STATIC FUNCTION MeasureEqualityRanges(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(6400)
    // Each group starts with 64 rows. Move one row from group 1 to group 0.
    DbGoTo(2)
    FieldPut(3, 0)
    DbGoTop()
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{0}, " WHERE grp = 100 AND rev >= 401")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{1}, " WHERE id = 42 AND rev >= 401")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{59}, " WHERE grp = 1 AND rev >= 401")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{60}, " WHERE grp = 2 AND rev >= 401")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{61}, " WHERE grp = 0 AND rev >= 401")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{60}, " WHERE rev >= 401 AND grp = 2")
    RETURN

FUNCTION EqualityRangeBenchmark(warmups AS INT, iterations AS INT) AS VOID
    MeasureEqualityRanges(warmups, iterations)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{1}, " WHERE id = 42")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{1}, " WHERE rev >= 401 AND id = 42")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{2}, " WHERE id IN (7, 9, 7, .NULL.) AND rev >= 401")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{64}, " WHERE grp = 2")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{65}, " WHERE grp = 0")
    RETURN

FUNCTION AdaptivePointsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(6400)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{3}, " WHERE id IN (6400, 7, 9, 7, .NULL.)")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{3}, " WHERE id = 6400 OR 7 == id OR id = 9 OR id = 7")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{128}, " WHERE grp IN (7, 9)")

    // Both lists exceed the probe budget. Only the last key of the second list matches.
    VAR groups := ""
    VAR misses := ""
    FOR VAR n := 0 TO 79
        groups += n:ToString() + ","
        misses += (100 + n):ToString() + ","
    NEXT
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{5120}, " WHERE grp IN (" + groups + "0)")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{64}, " WHERE grp IN (" + misses + "7)")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{185}, " WHERE grp IN (" + groups + "0) AND id BETWEEN 400 AND 625")

    // Group 0 now has 6,004 rows. Each remaining group still has four.
    UPDATE exact_rows SET grp = 0 WHERE id <= 6000
    VAR mixed := " WHERE grp IN (1, 0, 1, .NULL.)"
    VAR disjunction := " WHERE grp = 0 OR 1 == grp OR grp = 0"
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{6004}, " WHERE grp = 0")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{6008}, " WHERE grp IN (0, 1)")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{6008}, mixed)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{6008}, disjunction)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{506}, mixed + " AND id BETWEEN 5501 AND 6300")
    ReportExactAggregate(warmups, iterations, "SUM(id)", <INT>{18027604}, " WHERE grp = 0")
    ReportExactAggregate(warmups, iterations, "SUM(id)", <INT>{18052212}, mixed)
    ReportExactAggregate(warmups, iterations, "SUM(id)", <INT>{18052212}, disjunction)

    Console.WriteLine("  id, grp" + mixed)
    ReportBenchmark("SELECT id, grp FROM exact_rows" + mixed + " INTO CURSOR exact_out", "exact_out", warmups, iterations, { =>
        VerifyTopRows(6008)
        // The last eight rows alternate groups in physical order, regardless of key order.
        FOR VAR i := 0 TO 7
            DbGoTo(6001 + i)
            IF (INT)FieldGet(1) != 6001 + (i >> 1) * 100 + i % 2 .OR. (INT)FieldGet(2) != i % 2
                THROW Exception{"Unexpected point selection order"}
            ENDIF
        NEXT
    }, FALSE)

    // Multiple long duplicate runs share position validation without materializing either run.
    UPDATE exact_rows SET grp = 1 WHERE grp <> 0
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{6400}, " WHERE grp IN (1, 7, 0, 1)")
    RETURN

FUNCTION CompoundPredicatesBenchmark(warmups AS INT, iterations AS INT) AS VOID
    MeasureEqualityRanges(warmups, iterations)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{20}, " WHERE rev >= 401 AND id BETWEEN 101 AND 120")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{30}, " WHERE id <= 40 AND grp < 30")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{30}, " WHERE grp < 30 AND id <= 40")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{30}, " WHERE id BETWEEN 101 AND 140 AND grp BETWEEN 10 AND 39")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{30}, " WHERE grp BETWEEN 10 AND 39 AND id BETWEEN 101 AND 140")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{30}, " WHERE grp BETWEEN 10 AND 39 AND id <= 40")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{30}, " WHERE id <= 40 AND grp BETWEEN 10 AND 39")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{20}, ;
        " WHERE id BETWEEN 6 AND 5000 AND grp BETWEEN 10 AND 39 AND rev >= 6371")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{5600}, " WHERE id > 400 AND rev > 400")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{0}, " WHERE id <= 1600 AND rev <= 1600")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{3000}, " WHERE id <= 6000 AND bucket = 1")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{6400}, " WHERE id <= 4000 OR id >= 2401")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{3200}, " WHERE id <= 1600 OR id >= 4801")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{4800}, " WHERE id BETWEEN 801 AND 4000 OR id BETWEEN 2401 AND 5600")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{64}, " WHERE grp = 2")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{6000}, " WHERE rev >= 401")
    // Skew the group tag so only the last four blocks contain key 99.
    UPDATE exact_rows SET grp = 0 WHERE id <= 6000
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{2}, " WHERE id BETWEEN 3001 AND 6250 AND grp > 98")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{2}, " WHERE grp > 98 AND id BETWEEN 3001 AND 6250")
    // Key 0 now covers the first 6,000 rows and one odd id in each remaining block.
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{6004}, " WHERE grp = 0")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{1}, " WHERE grp = 0 AND id = 42")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{1}, " WHERE id = 42 AND grp = 0")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{20}, " WHERE grp = 0 AND id BETWEEN 101 AND 120")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{20}, " WHERE id BETWEEN 101 AND 120 AND grp = 0")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{1}, " WHERE grp IN (1, 0, 0, .NULL.) AND id = 42")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{2}, " WHERE grp = 0 AND id IN (42, 6001, 6002)")
    DbSelectArea("exact_rows")
    INDEX ON bucket TAG bybucket
    OrdSetFocus(0)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{1}, " WHERE grp = 0 AND bucket = 1 AND id = 41")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{3004}, " WHERE grp = 0 AND bucket = 1")
    RETURN

STATIC FUNCTION PrepareJoinedRows() AS VOID
    PrepareBitmapRows(3200)
    SELECT id, rev, grp FROM exact_rows INTO CURSOR paired_rows READWRITE
    INDEX ON id TAG byid
    INDEX ON rev TAG byrev
    INDEX ON grp TAG bygrp
    OrdSetFocus(0)
    RETURN

FUNCTION MultiRangeBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareJoinedRows()
    DbSelectArea("exact_rows")
    INDEX ON bucket TAG bybucket
    OrdSetFocus(0)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{20}, " WHERE id <= 2500 AND grp > 9 AND rev >= 3171")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{20}, " WHERE rev >= 3171 AND grp > 9 AND id <= 2500")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{10}, ;
        " WHERE id BETWEEN 6 AND 2500 AND grp BETWEEN 10 AND 39 AND bucket > 0 AND rev >= 3171")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{1260}, ;
        " WHERE id > 200 AND rev > 200 AND grp < 90 AND bucket > 0")
    // The first two ranges intersect in just 25 records.
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{20}, " WHERE id <= 200 AND rev <= 3025 AND grp > 79")
    FOREACH VAR source IN <STRING>{"a", "b"}
        ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{20}, ;
            " a INNER JOIN paired_rows b ON a.id = b.id WHERE " + ;
            i"{source}.id BETWEEN 6 AND 2500 AND {source}.grp BETWEEN 10 AND 39 AND {source}.rev >= 3171")
    NEXT
    UPDATE exact_rows SET grp = 0 WHERE id <= 2800
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{2}, ;
        " WHERE id BETWEEN 1501 AND 3050 AND rev <= 2300 AND grp > 98")
    RETURN

FUNCTION ComparisonPlanningBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR cmp_rows (Id I, Name C(1))
    FOR VAR n := 1 TO 50
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, Chr((DWORD)(97 + (n - 1) % 5)))
    NEXT
    INDEX ON UPPER(Name) TAG byname
    OrdSetFocus(0)
    PRIVATE pcMinimum := "b"
    // The expression bounds merge, while the unindexed Id still needs a residual check.
    VAR query := "SELECT COUNT(*) FROM cmp_rows c WHERE UPPER(m.pcMinimum) <= UPPER(c.Name) " + ;
        "AND UPPER(c.Name) <= 'D' AND UPPER(c.Name) >= 'A' AND c.Id > 25 INTO CURSOR cmp_out"
    ReportBenchmark(query, "cmp_out", warmups, iterations, { => VerifyResultCount(15) }, ;
        TRUE, { disabled => CheckQueryDiagnostic(disabled, "BoundedRangeScans", 1) })
    RETURN

FUNCTION JoinedPredicatesBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareJoinedRows()
    VAR joinClause := " a INNER JOIN paired_rows b ON a.id = b.id WHERE "
    // Both sides have small candidate lists. A comma join materializes them before the product.
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{16}, ;
        " a, paired_rows b WHERE a.id BETWEEN 1 AND 4 AND b.id BETWEEN 5 AND 8")
    FOREACH VAR source IN <STRING>{"a", "b"}
        ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{28}, ;
            joinClause + i"{source}.rev > 400 AND {source}.grp = 7")
        ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{56}, ;
            joinClause + i"{source}.grp IN (7, 8) AND {source}.rev > 400")
        ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{30}, ;
            joinClause + i"{source}.grp BETWEEN 10 AND 39 AND {source}.id <= 40")
    NEXT
    SkewJoinedRows()
    FOREACH VAR source IN <STRING>{"a", "b"}
        ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{1}, ;
            joinClause + i"{source}.grp = 0 AND {source}.id = 42")
        ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{20}, ;
            joinClause + i"{source}.grp IN (0, 1) AND {source}.id BETWEEN 101 AND 120")
    NEXT
    RETURN

STATIC FUNCTION SkewJoinedRows() AS VOID
    UPDATE exact_rows SET grp = 0 WHERE id <= 2800
    UPDATE paired_rows SET grp = 0 WHERE id <= 2800
    RETURN

STATIC FUNCTION PrepareCandidateRows(misses OUT STRING, mixed OUT STRING) AS VOID
    PrepareJoinedRows()
    // Group 0 has 2,804 rows. Each other key still has four.
    SkewJoinedRows()
    misses := "grp IN ("
    FOR VAR n := 100 TO 179
        misses += n:ToString() + ","
    NEXT
    misses += "7)"
    mixed := "grp IN (1, 0, 1, .NULL.)"
    RETURN

FUNCTION AdaptiveJoinCandidatesBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareCandidateRows(OUT VAR misses, OUT VAR mixed)
    VAR pair := " a JOIN paired_rows b ON a.id = b.id"
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{4}, pair + " WHERE b.grp = 7")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{2804}, pair + " WHERE b.grp = 0")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{2808}, pair + " WHERE b." + mixed)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{2808}, pair + " WHERE a.grp = 1 OR a.grp = 0")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{2800}, pair + " AND b.id <= 2800")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{4}, pair + " WHERE b." + misses)
    RETURN

FUNCTION AdaptiveSubqueryCandidatesBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareCandidateRows(OUT VAR misses, OUT VAR mixed)
    VAR existsClause := " a WHERE EXISTS (SELECT b.id FROM paired_rows b WHERE b.id = a.id AND b."
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{4}, existsClause + "grp = 7)")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{2804}, existsClause + "grp = 0)")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{4}, existsClause + misses + ")")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{2808}, ;
        " a WHERE a.id IN (SELECT b.id FROM paired_rows b WHERE b.rev = a.rev AND b." + mixed + ")")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{5}, ;
        " a WHERE (SELECT COUNT(*) FROM paired_rows b WHERE b.id = a.id AND b." + mixed + ;
        " AND b.id BETWEEN 2798 AND 2804) > 0")
    RETURN

FUNCTION AdaptiveDmlCandidatesBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareCandidateRows(OUT VAR misses, OUT VAR mixed)
    DbSelectArea("exact_rows")
    VAR sparse := <INT>{2808, 2908, 3008, 3108}
    VAR boundary := <INT>{2798, 2799, 2800, 2801, 2802}
    FOREACH VAR deleting IN <LOGIC>{FALSE, TRUE}
        ReportCandidateDml(warmups, iterations, "grp = 7", sparse, deleting)
        ReportCandidateDml(warmups, iterations, misses, sparse, deleting)
        ReportCandidateDml(warmups, iterations, mixed + " AND id BETWEEN 2798 AND 2804", boundary, deleting)
    NEXT
    RETURN

FUNCTION AdaptiveDmlBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(6400)
    CREATE CURSOR dml_keys (Id I, Delta I)
    INSERT INTO dml_keys VALUES (6201, 9)
    INSERT INTO dml_keys VALUES (3, 9)
    INSERT INTO dml_keys VALUES (3, 99)
    INSERT INTO dml_keys VALUES (7000, 9)
    CREATE CURSOR dml_source (Id I, Delta I, Hot I, SameKey I)
    FOR VAR n := 1 TO 6400
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, IIF(n <= 4, 9, 99))
        FieldPut(3, IIF(n <= 1600, 7, n))
        FieldPut(4, 7)
    NEXT

    DbSelectArea("exact_rows")
    VAR byId := "dml_source s WHERE exact_rows.id = s.id"
    VAR restricted := byId + " AND exact_rows.id <= 4"
    // Run the unindexed scan before any plan can warm up a full target scan.
    Console.WriteLine("  Unindexed source")
    ReportJoinedDml(warmups, iterations, "dml_source s WHERE exact_rows.id = s.SameKey", <INT>{7}, 6400)
    ReportJoinedDml(warmups, iterations, restricted, <INT>{1, 2, 3, 4}, 4)
    DbSelectArea("dml_source")
    INDEX ON Id TAG byid
    INDEX ON Hot TAG byhot
    OrdSetFocus(0)
    DbSelectArea("exact_rows")
    Console.WriteLine("  Indexed source")
    ReportJoinedDml(warmups, iterations, restricted, <INT>{1, 2, 3, 4}, 4)
    ReportJoinedDml(warmups, iterations, "dml_keys s WHERE exact_rows.id = s.id", <INT>{3, 6201}, 6400)
    ReportJoinedDml(warmups, iterations, byId + " AND s.id <= 4", <INT>{1, 2, 3, 4}, 6400)

    // One distinct key among 512 source rows, then a single target with 1,600 matches.
    VAR hotKey := "dml_source s WHERE exact_rows.id = s.hot"
    ReportJoinedDml(warmups, iterations, hotKey + " AND s.id <= 512", <INT>{7}, 6400)
    ReportJoinedDml(warmups, iterations, hotKey + " AND exact_rows.id = 7", <INT>{7}, 7)
    ReportJoinedDml(warmups, iterations, "exact_rows t, dml_keys s WHERE t.id = s.id", <INT>{3, 6201}, 6400, "t")
    ReportJoinedDml(warmups, iterations, ;
        "dml_keys s, exact_rows t, dml_source f WHERE s.id = t.id AND t.id = f.id AND f.id <= 4", <INT>{3}, 6400, "t")
    RETURN

FUNCTION JoinKeyFilteringBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareJoinedRows()
    SELECT id FROM exact_rows WHERE id <= 32 INTO CURSOR small_keys READWRITE
    VAR smallJoin := " a INNER JOIN small_keys b ON "
    VAR pairJoin := " a INNER JOIN paired_rows b ON "
    VAR byId := pairJoin + "a.id = b.id"
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{32}, smallJoin + "a.id = b.id")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{16}, byId + " WHERE a.id >= 17 AND b.id <= 32")
    // Each right key occurs 32 times. Only keys 1 through 7 match.
    ReportExactAggregate(warmups, iterations, "COUNT(*), SUM(a.id)", <INT>{224, 896}, ;
        pairJoin + "a.id = b.grp WHERE b.grp < 8")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{256}, pairJoin + "a.grp = b.id WHERE b.id <= 8")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{257}, byId + " WHERE b.id <= 257")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{3200}, byId)
    // Compare the same 32 matches without a left tag, then overflow the record budget on one hot key.
    UPDATE exact_rows SET bucket = id
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{32}, smallJoin + "a.bucket = b.id")
    UPDATE exact_rows SET grp = 1 WHERE id <= 2400
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{2656}, smallJoin + "a.grp = b.id")
    RETURN

FUNCTION JoinFilteringBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareJoinedRows()
    SELECT id FROM exact_rows INTO CURSOR third_rows READWRITE
    VAR pairJoin := " a INNER JOIN paired_rows b ON a.id = b.id"
    VAR tripleJoin := pairJoin + " INNER JOIN third_rows c ON b.id = c.id"
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{32}, pairJoin + " AND a.grp = 7")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{32}, pairJoin + " AND b.grp = 7")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{32}, tripleJoin + " AND b.grp = 7")
    // The same 20 matches with the selective term in WHERE and in the last ON.
    VAR ranges := " WHERE b.id <= 2500 AND b.grp > 9"
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{20}, tripleJoin + ranges + " AND b.rev >= 3171")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{20}, tripleJoin + " AND b.rev >= 3171" + ranges)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{2800}, tripleJoin + " AND b.id > 200 AND b.rev > 200")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{1600}, pairJoin + " AND a.bucket = 1")
    ReportExactAggregate(warmups, iterations, "COUNT(*), COUNT(b.id)", <INT>{3200, 32}, ;
        " a LEFT JOIN paired_rows b ON a.id = b.id AND a.grp = 7")
    RETURN

FUNCTION BitmapAccessBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(10000)
    ReportBitmapRows(warmups, iterations, "id > 0 ORDER BY rev", 10000, -1)
    ReportBitmapRows(warmups, iterations, "id <= 9950 ORDER BY rev", 9950, -1)
    ReportBitmapRows(warmups, iterations, "id > 0 ORDER BY rev", 10000, -1, 10000)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{4000}, " WHERE id >= 1001 AND id <= 9000 AND bucket = 0")
    ReportBitmapRows(warmups, iterations, "id >= 1001 ORDER BY id", 1001, 1)
    ReportBitmapRows(warmups, iterations, "id >= 1001 AND id <= 9000 ORDER BY id DESC", 9000, -1)
    ReportExactAggregate(warmups, iterations, "MIN(id)", <INT>{1001}, " WHERE id >= 1001")
    ReportExactAggregate(warmups, iterations, "MAX(id)", <INT>{9000}, " WHERE id <= 9000")
    ReportExactAggregate(warmups, iterations, "MIN(id), MAX(id)", <INT>{1001, 9000}, " WHERE id >= 1001 AND id <= 9000")

    // At 75% the first 2500 keys in the requested order miss the bitmap.
    ReportBitmapRows(warmups, iterations, "id <= 100 ORDER BY rev", 100, -1)
    ReportBitmapRows(warmups, iterations, "id >= 2501 ORDER BY rev DESC", 2501, 1)
    ReportBitmapRows(warmups, iterations, "grp < 90 ORDER BY rev DESC", 1, 1)
    ReportBitmapRows(warmups, iterations, "id <= 100 ORDER BY rev", 100, -1, 100)
    ReportBitmapRows(warmups, iterations, "id >= 2501 ORDER BY rev DESC", 2501, 1, 7500)
    ReportBitmapRows(warmups, iterations, "id <= 9000 ORDER BY rev", 9000, -1, 9000)
    ReportExactAggregate(warmups, iterations, "MIN(rev), MAX(rev)", <INT>{11, 10000}, " WHERE grp < 90")
    ReportExactAggregate(warmups, iterations, "MAX(rev)", <INT>{7500}, " WHERE id >= 2501")
    ReportExactAggregate(warmups, iterations, "SUM(id)", <INT>{5050}, " WHERE id <= 100")
    ReportExactAggregate(warmups, iterations, "SUM(id)", <INT>{46878750}, " WHERE id >= 2501")
    ReportExactAggregate(warmups, iterations, "SUM(id)", <INT>{44959500}, " WHERE grp < 90")
    RETURN

FUNCTION BitmapAccessSparseTopBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(10000)
    ReportBitmapRows(warmups, iterations, "id <= 100 ORDER BY rev", 100, -1)
    ReportBitmapRows(warmups, iterations, "id <= 100 ORDER BY rev", 100, -1, 0, 64)
    RETURN

FUNCTION BitmapAccessAdaptiveBenchmark(warmups AS INT, iterations AS INT) AS VOID
    FOREACH VAR rows IN <INT>{1000, 10000}
        Console.WriteLine(i"  {rows} rows")
        PrepareBitmapRows(rows)
        VAR gap := rows >> 2
        FOREACH VAR limit IN <INT>{1, 10, 32, 33, 64, 256}
            ReportBitmapRows(warmups, iterations, "id > 0 ORDER BY rev", rows, -1, 0, limit)
        NEXT
        // The same 100 matches occur at opposite ends of the requested order.
        ReportBitmapRows(warmups, iterations, "id <= 100 ORDER BY rev DESC", 1, 1)
        ReportBitmapRows(warmups, iterations, "id <= 100 ORDER BY rev", 100, -1)
        ReportBitmapRows(warmups, iterations, i"id > {gap} ORDER BY rev DESC", gap + 1, 1)
        ReportBitmapRows(warmups, iterations, i"id > {gap} ORDER BY rev", rows, -1, 0, 256)
        ReportBitmapRows(warmups, iterations, "grp = 0 ORDER BY rev DESC", 1, 100)
        ReportBitmapRows(warmups, iterations, "grp < 90 ORDER BY rev DESC", 1, 1)
        ReportExactAggregate(warmups, iterations, "MIN(rev), MAX(rev)", <INT>{11, rows}, " WHERE grp < 90")
        ReportExactAggregate(warmups, iterations, "MIN(rev), MAX(rev)", <INT>{1, rows - gap}, i" WHERE id > {gap}")
        ReportExactAggregate(warmups, iterations, "(SELECT MIN(rev) FROM exact_rows WHERE grp < 90) AS lo", ;
            <INT>{11}, " s WHERE s.id = 1")
        DbCloseArea("exact_rows")
    NEXT

    PrepareTypedBitmapRows()
    ReportBitmapRows(warmups, iterations, "dayval >= {^2024-01-21} ORDER BY dayval", 21, 1)
    ReportBitmapRows(warmups, iterations, "qty <= 9000.25 ORDER BY qty DESC", 9000, -1)
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{9000}, " WHERE qty <= 9000.25")
    ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{182}, " WHERE dayval <= {^2024-06-30}")
    RETURN

FUNCTION OrderedAccessBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(3200, TRUE)
    INDEX ON bucket TAG bybucket
    OrdSetFocus(0)
    LOCAL measure := { columns, clause, count, first, stride =>
        VAR ordered := SqlOptimizationCount("IndexOrderedPlans")
        VAR visits := SqlOptimizationCount("IndexOrderedTopRows")
        ReportOrderedRows(warmups, iterations, columns, clause, count, first, stride)
        visits := SqlOptimizationCount("IndexOrderedTopRows") - visits
        IF SqlOptimizationCount("IndexOrderedPlans") > ordered
            VAR peak := SqlOptimizationCount("LastIndexOrderPeak")
            Console.WriteLine(i"  Peak buffered rows {peak}")
        ELSEIF visits > 0
            VAR scanned := visits / (warmups + iterations)
            Console.WriteLine(i"  Indexed rows visited per query {scanned:F0}")
        ENDIF
    } AS Action<STRING, STRING, INT, INT, INT>

    // At 50% selectivity compare a leading gap with evenly spaced matches.
    FOREACH VAR columns IN <STRING>{"id", "id, rev, grp, bucket, descr"}
        measure(columns, "id <= 1600 ORDER BY rev", 1600, 1600, -1)
        measure(columns, "bucket = 0 ORDER BY rev", 1600, 3200, -2)
    NEXT
    measure("id", "id <= 160 ORDER BY rev", 160, 160, -1)
    measure("id", "id > 800 ORDER BY rev", 2400, 3200, -1)
    measure("id, rev, grp, bucket, descr", "id <= 2300 ORDER BY rev", 2300, 2300, -1)

    VAR compound := "bucket = 0 AND id <= 1600"
    VAR spaced := "grp IN (0, 25, 50, 75)"
    VAR ends := "id <= 256 OR id >= 2945"
    measure("TOP 10 id", "id > 1600 ORDER BY rev", 10, 3200, -1)
    measure("TOP 10 id", "id <= 1600 ORDER BY rev", 10, 1600, -1)
    measure("TOP 10 id", "bucket = 0 ORDER BY rev", 10, 3200, -2)
    measure("TOP 10 id", compound + " ORDER BY rev", 10, 1600, -2)
    measure("TOP 10 id", spaced + " ORDER BY rev DESC", 10, 1, 25)
    measure("TOP 10 id", ends + " ORDER BY rev", 10, 3200, -1)
    // All 800 odd IDs tie for first place and retain physical order.
    measure("TOP 10 id", "id <= 1600 ORDER BY bucket DESC", 800, 1, 2)

    ReportExactAggregate(warmups, iterations, "MIN(rev)", <INT>{1}, " WHERE id > 1600")
    ReportExactAggregate(warmups, iterations, "MIN(rev)", <INT>{1601}, " WHERE id <= 1600")
    ReportExactAggregate(warmups, iterations, "MAX(rev)", <INT>{3200}, " WHERE id <= 1600")
    ReportExactAggregate(warmups, iterations, "MIN(rev), MAX(rev)", <INT>{1, 3199}, " WHERE bucket = 0")
    ReportExactAggregate(warmups, iterations, "COUNT(*), MIN(rev), MAX(rev)", <INT>{800, 1601, 3199}, " WHERE " + compound)
    ReportExactAggregate(warmups, iterations, "MIN(id), MAX(rev)", <INT>{1, 3200}, " WHERE " + spaced)
    ReportExactAggregate(warmups, iterations, "COUNT(*), MIN(rev), MAX(rev)", <INT>{512, 1, 3200}, " WHERE " + ends)

    DbCloseArea("exact_rows")
    PrepareBitmapRows(8192, TRUE)
    measure("id, rev, grp, bucket, descr", "id <= 5800 ORDER BY rev", 5800, 5800, -1)
    RETURN

STATIC FUNCTION PrepareTypedBitmapRows() AS VOID
    CREATE CURSOR exact_rows (id I, dayval D, qty N(8,2))
    VAR startDate := SToD("20231231")
    FOR VAR n := 1 TO 10000
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, startDate + n)
        FieldPut(3, n + 0.25)
    NEXT
    INDEX ON dayval TAG byday
    INDEX ON qty TAG byqty
    OrdSetFocus(0)
    RETURN

STATIC FUNCTION ReportBitmapRows(warmups AS INT, iterations AS INT, clause AS STRING, ;
        first AS INT, stride AS INT, fullCount := 0 AS INT, limit := 10 AS INT) AS VOID
    VAR columns := IIF(fullCount == 0, i"TOP {limit} id", "id")
    ReportOrderedRows(warmups, iterations, columns, clause, IIF(fullCount == 0, limit, fullCount), first, stride)
    RETURN

STATIC FUNCTION ReportOrderedRows(warmups AS INT, iterations AS INT, columns AS STRING, clause AS STRING, ;
        count AS INT, first AS INT, stride AS INT) AS VOID
    ReportResultRows(warmups, iterations, i"SELECT {columns} FROM exact_rows WHERE {clause}", ;
        count, first, stride, i"{columns} WHERE {clause}", FALSE)
    RETURN

STATIC FUNCTION ReportResultRows(warmups AS INT, iterations AS INT, query AS STRING, count AS INT, ;
        first AS INT, stride AS INT, label := NULL AS STRING, compareBaseline := TRUE AS LOGIC) AS VOID
    Console.WriteLine("  " + (label ?? query))
    ReportBenchmark(query + " INTO CURSOR exact_out", "exact_out", warmups, iterations, { =>
        VerifyTopRows(count)
        FOR VAR row := 1 TO count
            DbGoTo(row)
            IF (INT)FieldGet(1) != first + (row - 1) * stride
                THROW Exception{i"Unexpected row {row} in {query}"}
            ENDIF
        NEXT
    }, compareBaseline)
    RETURN

FUNCTION RushmoreMultiTagBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR rm_bench_tbl (Id I, Category I, Score I, Tag C(10))
    FOR LOCAL rowIndex := 1 AS INT TO 2000
        INSERT INTO rm_bench_tbl VALUES (rowIndex, rowIndex % 100, rowIndex, "T" + AllTrim(Str(rowIndex % 10)))
    NEXT
    DbSelectArea("rm_bench_tbl")
    IF !DbCreateOrder("CatTag",, "Category") .OR. !DbCreateOrder("ScoreTag",, "Score")
        THROW Exception{"Failed to create Rushmore benchmark orders"}
    ENDIF
    OrdSetFocus(0)

    // Check Score directly on the 20 Category matches, then exercise both indexes on a larger set.
    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM rm_bench_tbl WHERE Category = 42 AND Score >= 1500 INTO CURSOR RmMultiTagBenchResult" AS STRING
    ReportBenchmark(query, "RmMultiTagBenchResult", warmups, iterations, ;
        { => VerifyResultCount(5) }, TRUE, { disabled => CheckRushmoreSeeks(disabled, 1) })
    query := "SELECT COUNT(*) AS MatchCount FROM rm_bench_tbl WHERE Category >= 75 AND Score >= 1500 INTO CURSOR RmMultiTagBenchResult"
    ReportBenchmark(query, "RmMultiTagBenchResult", warmups, iterations, ;
        { => VerifyResultCount(125) }, TRUE, { disabled => CheckRushmoreSeeks(disabled, 2) })
    RETURN

FUNCTION RushmoreNegatedResidualBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR rm_negated_bench (Bucket I, Units I)
    FOR LOCAL rowIndex := 1 AS INT TO 20000
        INSERT INTO rm_negated_bench VALUES (rowIndex % 100, IIF(rowIndex <= 10000, 0, 1))
    NEXT
    DbSelectArea("rm_negated_bench")
    IF !DbCreateOrder("BucketTag",, "Bucket")
        THROW Exception{"Failed to create the negated residual benchmark order"}
    ENDIF
    OrdSetFocus(0)

    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM rm_negated_bench " + ;
        "WHERE Bucket = 42 AND NOT (Bucket = 42 AND Units = 1) INTO CURSOR RmNegatedBenchResult" AS STRING

    ReportBenchmark(query, "RmNegatedBenchResult", warmups, iterations, ;
        { => VerifyResultCount(100) }, TRUE, { disabled => CheckRushmoreSeeks(disabled, 1) })
    RETURN

FUNCTION RushmoreStandaloneNotBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR rm_not_bench (Bucket I, Units I)
    FOR LOCAL rowIndex := 1 AS INT TO 20000
        INSERT INTO rm_not_bench VALUES (IIF(rowIndex <= 18000, 42, 43), IIF(rowIndex <= 17000, 1, 0))
    NEXT
    DbSelectArea("rm_not_bench")
    IF !DbCreateOrder("BucketTag",, "Bucket")
        THROW Exception{"Failed to create the standalone NOT benchmark order"}
    ENDIF
    OrdSetFocus(0)
    DbGoTop()

    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM rm_not_bench " + ;
        "WHERE NOT (Bucket = 42 AND Units = 1) INTO CURSOR RmNotBenchResult" AS STRING
    ReportBenchmark(query, "RmNotBenchResult", warmups, iterations, { => VerifyResultCount(3000) }, ;
        TRUE, { disabled => CheckOptimizerCounter("NegatedBitmapPlans") })
    RETURN

FUNCTION RushmoreIndexedOrBenchmark(indexedMatches AS INT, warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR rm_or_bench (Bucket I, Units I)
    FOR LOCAL rowIndex := 1 AS INT TO 20000
        INSERT INTO rm_or_bench VALUES (IIF(rowIndex <= indexedMatches, 42, 43), IIF(rowIndex == 20000, 1, 0))
    NEXT
    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM rm_or_bench " + ;
        "WHERE Bucket = 42 OR Units = 1 INTO CURSOR RmOrBenchResult" AS STRING
    LOCAL verify := { => VerifyResultCount(indexedMatches + 1) } AS Action
    LOCAL scanTime := MeasureBenchmark(query, "RmOrBenchResult", warmups, iterations, FALSE, verify, NULL) AS REAL8
    Console.WriteLine(i"  No-index median {scanTime:F3} ms")
    DbSelectArea("rm_or_bench")
    IF !DbCreateOrder("BucketTag",, "Bucket")
        THROW Exception{"Failed to create the OR benchmark order"}
    ENDIF
    OrdSetFocus(0)
    DbGoTop()
    IF indexedMatches >= 5000
        ReportBenchmark(query, "RmOrBenchResult", warmups, iterations, verify, ;
            TRUE, { disabled => CheckOptimizerCounter("IndexedOrPlans") })
    ELSE
        ReportBenchmark(query, "RmOrBenchResult", warmups, iterations, verify, TRUE, NULL)
    ENDIF
    RETURN

FUNCTION RushmoreTypedOrBenchmark(warmups AS INT, iterations AS INT) AS VOID
    LOCAL savedAnsi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) AS LOGIC
    CREATE CURSOR rm_typed_or (Qty N(8,2) NULL, DayVal D NULL, Label C(2), Units I)
    TRY
        RuntimeState.SetValue(Set.SqlAnsi, TRUE)
        FOR LOCAL rowIndex := 1 AS INT TO 20000
            LOCAL denseKey := rowIndex <= 18000 AS LOGIC
            INSERT INTO rm_typed_or VALUES (IIF(denseKey, 1.25, 2.5), ;
                IIF(denseKey, {^2024-01-02}, {^2024-01-03}), IIF(denseKey, "AB", "AC"), ;
                IIF(rowIndex == 20000, 1, 0))
        NEXT
        DbSelectArea("rm_typed_or")
        IF !DbCreateOrder("QtyTag",, "Qty") .OR. !DbCreateOrder("DayTag",, "DayVal") .OR. ;
           !DbCreateOrder("LabelTag",, "Label")
            THROW Exception{"Failed to create typed OR orders"}
        ENDIF
        OrdSetFocus(0)
        DbGoTop()
        FOREACH VAR predicate IN <STRING>{"Qty = 1.25", "DayVal = {^2024-01-02}", "Label = 'AB'"}
            Console.WriteLine("  " + predicate)
            LOCAL query := "SELECT COUNT(*) AS MatchCount FROM rm_typed_or WHERE " + predicate + ;
                " OR Units = 1 INTO CURSOR RmTypedOrResult" AS STRING
            ReportBenchmark(query, "RmTypedOrResult", warmups, iterations, { => VerifyResultCount(18001) }, ;
                TRUE, { disabled => CheckOptimizerCounter("IndexedOrPlans") })
        NEXT
    FINALLY
        RuntimeState.SetValue(Set.SqlAnsi, savedAnsi)
        USE IN rm_typed_or
    END TRY
    RETURN

FUNCTION RushmoreBetweenRangeBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR rm_between_bench (Id I, Score I, DayVal D)
    TRY
        FOR LOCAL rowIndex := 1 AS INT TO 20000
            INSERT INTO rm_between_bench VALUES (rowIndex, rowIndex, SToD("20240101") + (rowIndex % 1000))
        NEXT
        DbSelectArea("rm_between_bench")
        IF !DbCreateOrder("ScoreTag",, "Score") .OR. !DbCreateOrder("DayTag",, "DayVal")
            THROW Exception{"Failed to create BETWEEN benchmark orders"}
        ENDIF
        OrdSetFocus(0)
        DbGoTop()

        Console.WriteLine("  Score BETWEEN 10000 AND 10050")
        LOCAL betweenQuery := "SELECT COUNT(*) AS MatchCount FROM rm_between_bench " + ;
            "WHERE Score BETWEEN 10000 AND 10050 INTO CURSOR RmBetweenBenchResult" AS STRING
        ReportBenchmark(betweenQuery, "RmBetweenBenchResult", warmups, iterations, ;
            { => VerifyResultCount(51) }, TRUE, { disabled => CheckOptimizerCounter("RangeCountPlans") })

        Console.WriteLine("  Score >= 10000 AND Score <= 10050")
        LOCAL collapsedQuery := "SELECT COUNT(*) AS MatchCount FROM rm_between_bench " + ;
            "WHERE Score >= 10000 AND Score <= 10050 INTO CURSOR RmBetweenBenchResult" AS STRING
        ReportBenchmark(collapsedQuery, "RmBetweenBenchResult", warmups, iterations, ;
            { => VerifyResultCount(51) }, TRUE, { disabled => CheckOptimizerCounter("RangeCountPlans") })

        Console.WriteLine("  DayVal BETWEEN January 22 noon AND January 23 noon")
        LOCAL dateQuery := "SELECT COUNT(*) AS MatchCount FROM rm_between_bench " + ;
            "WHERE DayVal BETWEEN {^2024-01-22 12:00:00} AND {^2024-01-23 12:00:00} INTO CURSOR RmBetweenBenchResult" AS STRING
        ReportBenchmark(dateQuery, "RmBetweenBenchResult", warmups, iterations, ;
            { => VerifyResultCount(20) }, TRUE, { disabled => CheckDateRangeWork(disabled) })
    FINALLY
        IF Used("rm_between_bench")
            USE IN rm_between_bench
        ENDIF
    END TRY
    RETURN

FUNCTION CheckDateRangeWork(disabled AS LOGIC) AS Action
    VAR checkBounded := CheckQueryDiagnostic(disabled, "BoundedRangeScans", 1)
    VAR previous := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
    RETURN { => VerifyDateRangeWork(checkBounded, previous, disabled) }

FUNCTION VerifyDateRangeWork(checkBounded AS Action, previous AS INT, disabled AS LOGIC) AS VOID
    checkBounded()
    VAR scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned") - previous
    IF (disabled .AND. scanned != 0) .OR. (!disabled .AND. (scanned < 20 .OR. scanned > 21))
        THROW Exception{i"Unexpected number of Date index entries scanned: {scanned}"}
    ENDIF
    RETURN

FUNCTION RushmoreInListBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR rm_in_bench (Id I, Category I)
    TRY
        FOR LOCAL rowIndex := 1 AS INT TO 20000
            INSERT INTO rm_in_bench VALUES (rowIndex, rowIndex % 1000)
        NEXT
        DbSelectArea("rm_in_bench")
        IF !DbCreateOrder("CatTag",, "Category")
            THROW Exception{"Failed to create IN list benchmark order"}
        ENDIF
        OrdSetFocus(0)
        DbGoTop()

        LOCAL query := "SELECT COUNT(*) AS MatchCount FROM rm_in_bench " + ;
            "WHERE Category IN (7, 19, 42, 73) INTO CURSOR RmInBenchResult" AS STRING
        ReportBenchmark(query, "RmInBenchResult", warmups, iterations, ;
            { => VerifyResultCount(80) }, TRUE, { disabled => CheckQueryDiagnostic(disabled, "InListSeeks", 1) })
    FINALLY
        IF Used("rm_in_bench")
            USE IN rm_in_bench
        ENDIF
    END TRY
    RETURN

FUNCTION RushmoreLikePrefixBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR rm_like_bench (Id I, Code C(10))
    VAR saved := RuntimeState.CollationMode
    TRY
        RuntimeState.CollationMode := CollationMode.Ordinal
        FOR LOCAL rowIndex := 1 AS INT TO 20000
            LOCAL bucket := (rowIndex % 500):ToString("D3") AS STRING
            INSERT INTO rm_like_bench VALUES (rowIndex, "P" + bucket + "_" + (rowIndex % 100):ToString("D2"))
        NEXT
        DbSelectArea("rm_like_bench")
        IF !DbCreateOrder("CodeTag",, "Code")
            THROW Exception{"Failed to create LIKE prefix benchmark order"}
        ENDIF
        OrdSetFocus(0)
        DbGoTop()

        LOCAL query := "SELECT COUNT(*) AS MatchCount FROM rm_like_bench " + ;
            "WHERE Code LIKE 'P042%' INTO CURSOR RmLikeBenchResult" AS STRING
        ReportBenchmark(query, "RmLikeBenchResult", warmups, iterations, ;
            { => VerifyResultCount(40) }, TRUE, { disabled => CheckQueryDiagnostic(disabled, "LikePrefixSeeks", 1) })
    FINALLY
        RuntimeState.CollationMode := saved
        IF Used("rm_like_bench")
            USE IN rm_like_bench
        ENDIF
    END TRY
    RETURN

FUNCTION CheckQueryDiagnostic(disabled AS LOGIC, name AS STRING, expectedEnabled AS INT) AS Action
    LOCAL previous := QueryOptimizerDiagnostic(name) AS INT
    LOCAL expected := IIF(disabled, 0, expectedEnabled) AS INT
    RETURN { => VerifyQueryDiagnostic(name, previous, expected) }

FUNCTION VerifyQueryDiagnostic(name AS STRING, previous AS INT, expected AS INT) AS VOID
    LOCAL actual := QueryOptimizerDiagnostic(name) - previous AS INT
    IF actual != expected
        THROW Exception{i"Expected {expected} {name}, got {actual}"}
    ENDIF
    RETURN

FUNCTION IndexJoinBenchmark(warmups AS INT, iterations AS INT, keyCount := 200 AS INT, clustered := FALSE AS LOGIC) AS VOID
    CREATE CURSOR idx_join_bench_left (Id I, JoinId I)
    CREATE CURSOR idx_join_bench_right (JoinId I, Val I, Active L)
    FOR LOCAL rowIndex := 1 AS INT TO 200
        LOCAL joinKey := IIF(clustered, (INT)Math.Floor((rowIndex - 1) * keyCount / 200.0), (rowIndex - 1) % keyCount) + 1 AS INT
        INSERT INTO idx_join_bench_left VALUES (rowIndex, joinKey)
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
        { => VerifyResultCount(100) }, keyCount == 200, ;
        { disabled => CheckIndexJoinCounters(IIF(!disabled .AND. keyCount == 20, 180, 0)) })
    RETURN

STATIC FUNCTION CheckIndexJoinCounters(expectedHits AS INT) AS Action
    VAR joins := SqlOptimizationCount("IndexJoins")
    VAR hits := SqlOptimizationCount("IndexJoinCacheHits")
    RETURN { =>
        VerifySqlOptimization("IndexJoins", joins)
        IF SqlOptimizationCount("IndexJoinCacheHits") - hits != expectedHits
            THROW Exception{i"Expected {expectedHits} cached index join probes"}
        ENDIF
    }

FUNCTION JoinKeySelectionBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(1600)
    // Both grp and rev have 16 rows per key. One bucket holds 75% of the table.
    UPDATE exact_rows SET rev = grp + 1, bucket = IIF(id <= 1200, 0, id)
    INDEX ON bucket TAG bybucket
    OrdSetFocus(0)
    SELECT id, grp, rev, bucket FROM exact_rows WHERE id <= 48 OR id > 1584 INTO CURSOR key_feed READWRITE
    // Reject 16 of the 64 id matches when the full predicate checks grp.
    UPDATE key_feed SET grp = grp + 1 WHERE id <= 16

    LOCAL measure := { predicate, expected =>
        Console.WriteLine("  " + predicate)
        ReportBenchmark("SELECT COUNT(*) AS matches FROM key_feed a JOIN exact_rows b ON " + predicate + ;
            " INTO CURSOR key_result", "key_result", warmups, iterations, { => VerifyResultCount(expected) }, ;
            FALSE, { disabled => CheckOptimizerCounter("IndexJoins") })
    } AS Action<STRING, INT>
    measure("a.id = b.id", 64)
    measure("a.grp = b.grp AND a.id = b.id", 48)
    measure("a.id = b.id AND a.grp = b.grp", 48)
    measure("a.bucket = b.bucket AND a.id = b.id", 64)
    measure("a.grp = b.grp AND a.rev = b.rev", 48 * 16)
    RETURN

FUNCTION JoinKeyRecognitionBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(200, TRUE)
    CREATE CURSOR join_keys (MatchId I, ShortName C(8))
    FOR VAR n := 1 TO 400
        VAR key := (n - 1) % 200 + 1
        DbAppend()
        FieldPut(1, key)
        FieldPut(2, IIF(n <= 100, "skip", "row " + key:ToString()))
    NEXT
    VAR source := " a JOIN join_keys b ON "
    FOREACH VAR indexed IN <LOGIC>{FALSE, TRUE}
        IF indexed
            DbSelectArea("join_keys")
            INDEX ON MatchId TAG bymatch
            OrdSetFocus(0)
        ENDIF
        Console.WriteLine(IIF(indexed, "  CDX", "  Hash"))
        FOREACH VAR predicate IN <STRING>{"a.id = b.MatchId", "(a.id) = (b.MatchId)", "id = MatchId", "a.id == b.MatchId"}
            ReportExactAggregate(warmups, iterations, "COUNT(*), SUM(a.id)", <INT>{400, 40200}, source + predicate)
        NEXT
        ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{400}, " a, join_keys b WHERE (MatchId) == id")
        // The unequal-width text comparison rejects the first match for half the keys.
        ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{300}, source + "a.id = b.MatchId AND a.descr = b.ShortName")
    NEXT
    RETURN

FUNCTION JoinLookupSetupBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR setup_outer (id I)
    CREATE CURSOR setup_inner (id I)
    FOR VAR n := 1 TO 8
        INSERT INTO setup_outer VALUES (n)
        INSERT INTO setup_inner VALUES (n)
    NEXT
    DbSelectArea("setup_outer")
    INDEX ON id TAG byid
    OrdSetFocus(0)
    VAR query := "SELECT l.id FROM setup_outer l JOIN setup_inner r ON l.id = r.id"
    FOREACH VAR indexed IN <LOGIC>{FALSE, TRUE}
        IF indexed
            DbSelectArea("setup_inner")
            INDEX ON id TAG byid
            OrdSetFocus(0)
        ENDIF
        VAR counter := IIF(indexed, "IndexJoins", "HashJoins")
        VAR before := SqlOptimizationCount(counter)
        VAR filtered := SqlOptimizationCount("WherePrefilteredJoins")
        // Both cases exceed the tiny nested-loop threshold.
        ReportResultRows(warmups, iterations, query, 8, 1, 1, counter + " 8 x 8", FALSE)
        ReportResultRows(warmups, iterations, query + " WHERE l.id >= 6", 3, 6, 1, counter + " 3 x 8", FALSE)
        IF SqlOptimizationCount(counter) - before != 2 * (warmups + iterations) .OR. ;
           SqlOptimizationCount("WherePrefilteredJoins") - filtered != warmups + iterations
            THROW Exception{"Unexpected lookup or prefilter selection for " + counter}
        ENDIF
    NEXT
    RETURN

FUNCTION JoinCountsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(200)
    SELECT id, bucket FROM exact_rows INTO CURSOR count_rows READWRITE
    CREATE CURSOR count_runs (id I, bucket I)
    FOR VAR n := 1 TO 10000
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, n % 2)
    NEXT
    VAR pair := " a JOIN count_rows b ON a.bucket = b.bucket"
    FOREACH VAR indexed IN <LOGIC>{FALSE, TRUE}
        IF indexed
            FOREACH VAR tableName IN <STRING>{"count_rows", "count_runs"}
                DbSelectArea(tableName)
                INDEX ON id TAG byid
                INDEX ON bucket TAG bybucket
                OrdSetFocus(0)
            NEXT
        ENDIF
        Console.WriteLine(IIF(indexed, "  CDX", "  Hash"))
        // Two groups of 100 rows each. The residual accepts one triangle per group.
        ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{200}, " a JOIN count_rows b ON a.id = b.id")
        ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{20000}, pair)
        ReportExactAggregate(warmups, iterations, "COUNT(1)", <INT>{20000}, pair)
        ReportExactAggregate(warmups, iterations, "COUNT(a.id), CNT(b.id)", <INT>{20000, 20000}, pair)
        ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{9900}, pair + " AND a.id < b.id")
        // Alternating probes revisit two 5,000-row runs, each larger than the record cache.
        ReportExactAggregate(warmups, iterations, "COUNT(*)", <INT>{1000000}, " a JOIN count_runs b ON a.bucket = b.bucket")
        ReportExactAggregate(warmups, iterations, "COUNT(b.id)", <INT>{198}, " a JOIN count_runs b ON a.grp = b.id")
    NEXT
    RETURN

FUNCTION AdaptiveJoinBenchmark(warmups AS INT, iterations AS INT, multi := FALSE AS LOGIC) AS VOID
    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR join_grid (id I, k1 I, k2 I, linked I, hot I)
    // Rotate k2 in each block so every pair occurs once and both keys stay evenly distributed.
    FOR VAR n := 0 TO 4095
        DbAppend()
        FieldPut(1, n + 1)
        FieldPut(2, n % 64)
        FieldPut(3, (n + (n >> 6)) % 64)
        FieldPut(4, n % 64)
    NEXT
    INDEX ON id TAG byid
    INDEX ON k1 TAG byk1
    INDEX ON k2 TAG byk2
    INDEX ON linked TAG bylink
    OrdSetFocus(0)
    SELECT id, k1, k2, hot FROM join_grid WHERE id <= 1120 INTO CURSOR grid_feed READWRITE
    INDEX ON id TAG byid
    OrdSetFocus(0)

    VAR tail := ""
    IF multi
        // Keep 75% of the middle table under one key. The third table matches each result once.
        UPDATE join_grid SET hot = id WHERE id > 3072
        DbSelectArea("join_grid")
        INDEX ON hot TAG byhot
        OrdSetFocus(0)
        SELECT id FROM grid_feed INTO CURSOR grid_tail READWRITE
        tail := " JOIN grid_tail c ON b.id = c.id"
    ENDIF
    LOCAL measure := { predicate, expected =>
        Console.WriteLine("  " + predicate)
        ReportBenchmark("SELECT COUNT(*) AS matches FROM grid_feed a JOIN join_grid b ON " + predicate + ;
            " INTO CURSOR grid_out", "grid_out", warmups, iterations, { => VerifyResultCount(expected) }, ;
            FALSE, { disabled => CheckJoinStrategy(IIF(multi, 2, 1)) })
    } AS Action<STRING, INT>
    VAR keys := "a.k1 = b.k1 AND a.k2 = b.k2" + tail
    VAR subset := " WHERE a.id <= 352 AND b.id <= 1024"
    IF multi
        measure("a.k1 = b.k1 AND a.id = b.id" + tail, 1120)
        measure("a.hot = b.hot AND a.id = b.id" + tail + " WHERE a.id <= 16", 16)
    ENDIF
    measure(keys, 1120)
    IF !multi
        measure("a.k2 = b.k2 AND a.k1 = b.k1", 1120)
    ENDIF
    measure(keys + subset + " AND b.id > 128", 224)
    measure("a.k1 = b.k1 AND a.k1 = b.linked" + tail + subset, 352 * 16)
    IF multi
        measure("a.id = b.id" + tail, 1120)
        Console.WriteLine("  Indexed third table")
        DbSelectArea("grid_tail")
        INDEX ON id TAG byid
        OrdSetFocus(0)
        measure(keys, 1120)
    ELSE
        measure("a.hot = b.k1 AND a.hot = b.k2" + subset, 352)
        measure(keys + " WHERE a.id <= 16", 16)
    ENDIF
    RETURN

FUNCTION SqlJoinProbe(id AS INT) AS INT
    RETURN id

FUNCTION VolatileJoinBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR probe_mid (id I)
    FOR VAR n := 1 TO 64
        DbAppend()
        FieldPut(1, n)
    NEXT
    SELECT id FROM probe_mid WHERE id <= 32 INTO CURSOR probe_left READWRITE
    SELECT id FROM probe_mid WHERE id <= 32 INTO CURSOR probe_right READWRITE

    ReportBenchmark("SELECT COUNT(*) AS matches FROM probe_left a JOIN probe_mid b ON a.id = b.id " + ;
        "JOIN probe_right c ON b.id = c.id WHERE SqlJoinProbe(c.id) <= 16 INTO CURSOR probe_out", ;
        "probe_out", warmups, iterations, { => VerifyResultCount(16) }, TRUE)
    RETURN

FUNCTION LaterJoinPlanningBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR later_c (id I, k1 I, k2 I, hot I, rid I)
    // Each block of 256 rows covers every pair of keys once.
    FOR VAR n := 0 TO 1023
        DbAppend()
        FieldPut(1, n + 1)
        FieldPut(2, n % 16)
        FieldPut(3, (n >> 4) % 16)
        FieldPut(4, IIF(n < 768, 0, n))
        FieldPut(5, n % 300 + 1)
    NEXT
    INDEX ON id TAG byid
    INDEX ON k1 TAG byk1
    INDEX ON k2 TAG byk2
    INDEX ON hot TAG byhot
    OrdSetFocus(0)
    SELECT id, k1, hot FROM later_c WHERE id <= 624 INTO CURSOR later_a READWRITE
    INDEX ON id TAG byid
    OrdSetFocus(0)
    SELECT id, k2, rid, 1 AS seed FROM later_c INTO CURSOR later_b READWRITE
    SELECT id FROM later_c WHERE id <= 300 INTO CURSOR later_small READWRITE
    INDEX ON id TAG byid
    OrdSetFocus(0)

    LOCAL measure := { clause, expected =>
        Console.WriteLine("  " + clause)
        ReportBenchmark("SELECT COUNT(*) AS matches FROM later_a a JOIN later_b b ON " + clause + ;
            " INTO CURSOR later_out", "later_out", warmups, iterations, { => VerifyResultCount(expected) }, ;
            FALSE, { disabled => CheckJoinStrategy(2) })
    } AS Action<STRING, INT>
    VAR prefix := "a.id = b.id JOIN later_c c ON "
    // A fan-out of 16,384 pairs feeds the smaller indexed table.
    measure("a.k1 = b.k2 JOIN later_c c ON b.id = c.id WHERE a.id <= 256 AND c.id <= 192", 16 * 192)
    measure(prefix + "a.k1 = c.k1 AND b.id = c.id WHERE a.id <= 112", 112)
    measure(prefix + "a.hot = c.hot AND b.id = c.id WHERE a.id <= 48", 48)
    measure(prefix + "a.k1 = c.k1 AND b.k2 = c.k2 WHERE a.id <= 112 AND c.id <= 256", 112)
    // Compare the same 300 keys from a filtered index and an unfiltered table.
    measure(prefix + "b.rid = c.id WHERE c.id <= 300", 624)
    // The only usable index matches all 300 candidates, but the second key rejects 299.
    measure(prefix + "a.hot = c.hot AND b.rid = c.rid WHERE c.id <= 300", 624)
    measure("a.id = b.id JOIN later_small c ON b.rid = c.id", 624)
    // A single driving record yields 1,024 tuples. Compare 300 cycling keys with 16 repeated keys.
    measure("a.id = b.seed JOIN later_small c ON b.rid = c.id WHERE a.id = 1", 1024)
    VAR fanout := "a.id = b.seed JOIN later_c c ON "
    VAR subset := " WHERE a.id = 1 AND c.id <= 512"
    measure(fanout + "b.k2 = c.id" + subset, 960)
    measure(fanout + "a.id = c.id" + subset, 1024)
    measure(fanout + "a.hot = c.id" + subset, 0)
    measure(fanout + "b.rid = c.id" + subset, 1024)
    // The full first buffer repeats one key, then 300 cycling keys exceed the cache capacity.
    UPDATE later_b SET rid = 1 WHERE id <= 256
    Console.WriteLine("  One hot key followed by 300 cycling keys")
    measure(fanout + "b.rid = c.id" + subset, 1024)
    // Each cached hot key returns all 512 candidates. Each right row matches exactly one b.id.
    measure(fanout + "a.hot = c.hot AND b.id = c.rid" + subset, 512)
    FOREACH VAR keyCount IN <INT>{64, 65, 128, 129}
        VAR cycling := keyCount <= 65
        Console.WriteLine(IIF(cycling, i"  One hot key followed by {keyCount} cycling keys", ;
            i"  128 distinct keys, then a burst of {keyCount} new keys after row 512"))
        DbSelectArea("later_b")
        DbGoTop()
        FOR VAR rowIndex := 1 TO 1024
            IF cycling
                FieldPut(3, IIF(rowIndex <= 256, 1, 1 + (rowIndex - 257) % keyCount))
            ELSE
                FieldPut(3, IIF(rowIndex <= 512, Math.Min(rowIndex, 128), 128 + Math.Min(rowIndex - 512, keyCount)))
            ENDIF
            DbSkip()
        NEXT
        measure(fanout + "b.rid = c.id" + subset, 1024)
    NEXT
    RETURN

FUNCTION AdjacentJoinFilteringBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(3200)
    UPDATE exact_rows SET bucket = grp
    SELECT id, grp FROM exact_rows WHERE id <= 300 INTO CURSOR adj_b
    SELECT id FROM adj_b INTO CURSOR adj_a
    SELECT grp FROM adj_b INTO CURSOR adj_c
    SELECT id FROM adj_b WHERE id <= 16 INTO CURSOR adj_d
    LOCAL measure := { clause, expected, joins =>
        Console.WriteLine("  " + clause)
        ReportBenchmark("SELECT COUNT(*) AS matches FROM " + clause + " INTO CURSOR adj_out", ;
            "adj_out", warmups, iterations, { => VerifyResultCount(expected) }, FALSE, { disabled => CheckJoinStrategy(joins) })
    } AS Action<STRING, INT, INT>
    // The final 16 keys retain 48 of the 9,600 three-table matches.
    measure("adj_a a JOIN adj_b b ON a.id = b.id JOIN exact_rows c ON b.grp = c.bucket JOIN adj_d d ON c.id = d.id", 48, 3)
    VAR driver := "exact_rows a JOIN adj_b b ON a.grp = b.grp JOIN adj_d d ON "
    measure(driver + "a.id = d.id", 48, 2)
    // The same keys match 512 driving records by group, exceeding the 400-record budget.
    measure(driver + "a.grp = d.id", 1536, 2)
    // Both produce 144 of 28,800 triples. Joining c through b reserves b's filter for adjacent misses.
    FOREACH VAR key IN <STRING>{"a.grp", "b.grp"}
        measure("adj_b a JOIN exact_rows b ON a.grp = b.bucket JOIN adj_c c ON " + key + ;
            " = c.grp JOIN adj_d d ON b.id = d.id", 144, 3)
    NEXT
    RETURN

FUNCTION JoinReorderingBenchmark(warmups AS INT, iterations AS INT) AS VOID
    PrepareBitmapRows(3200)
    UPDATE exact_rows SET bucket = grp
    SELECT id, grp FROM exact_rows WHERE id <= 300 INTO CURSOR plan_a READWRITE
    SELECT id FROM plan_a WHERE id <= 72 INTO CURSOR plan_d
    SELECT id FROM plan_a WHERE id = 16 INTO CURSOR plan_one
    SELECT id FROM plan_a WHERE id <= 16 INTO CURSOR plan_few
    SELECT grp FROM plan_a WHERE id <= 100 INTO CURSOR plan_all
    LOCAL measure := { query, verify =>
        Console.WriteLine("  " + query)
        ReportBenchmark("SELECT " + query + " INTO CURSOR plan_out", "plan_out", warmups, iterations, verify, FALSE)
    } AS Action<STRING, Action>

    // The 72 driving keys exceed the 64-key filter limit. Only 216 of the 9,600 pairs survive.
    VAR prefix := " FROM plan_a a JOIN exact_rows b ON a.grp = b.bucket JOIN "
    VAR sources := prefix + "plan_d d ON b.id = d.id"
    VAR fields := "a.id AS aid, b.id AS bid"
    measure("COUNT(*)" + sources, { => VerifyResultCount(216) })
    measure(fields + sources, { =>
        VerifyTopRows(216)
        DbGoTo(2)
        VerifyJoinFields(<INT>{2, 2})
        DbGoTo(73)
        VerifyJoinFields(<INT>{101, 1})
        DbGoBottom()
        VerifyJoinFields(<INT>{272, 72})
    })
    measure(fields + prefix + "plan_one d ON a.id = d.id", { =>
        VerifyTopRows(32)
        DbGoBottom()
        VerifyJoinFields(<INT>{16, 3116})
    })

    // No tag on bucket. Compare a shared key, a different field and a lookup with no misses.
    VAR fanout := "COUNT(*) FROM exact_rows a JOIN plan_a b ON "
    VAR tail := " = b.grp JOIN plan_few d ON a.bucket = d.id"
    measure(fanout + "a.bucket" + tail, { => VerifyResultCount(1536) })
    measure(fanout + "a.grp" + tail, { => VerifyResultCount(1536) })
    measure(fanout + "a.grp = b.grp JOIN plan_all d ON a.bucket = d.grp", { => VerifyResultCount(9600) })

    // The same lookup now finds 60 rows per key, exceeding the 4,096-tuple replay limit.
    UPDATE plan_a SET grp = 0 WHERE id <= 58
    UPDATE exact_rows SET bucket = 0 WHERE id <= 72
    Console.WriteLine("  Skewed duplicates")
    measure(fields + sources, { =>
        VerifyTopRows(4320)
        DbGoTo(73)
        VerifyJoinFields(<INT>{2, 1})
        DbGoBottom()
        VerifyJoinFields(<INT>{201, 72})
    })
    RETURN

STATIC FUNCTION CheckJoinStrategy(expected AS INT) AS Action
    VAR before := SqlOptimizationCount("IndexJoins") + SqlOptimizationCount("HashJoins")
    RETURN { =>
        IF SqlOptimizationCount("IndexJoins") + SqlOptimizationCount("HashJoins") != before + expected
            THROW Exception{i"Expected {expected} indexed or hash joins"}
        ENDIF
    }

FUNCTION JoinWhereBitmapIndexJoinBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR jw_bench_orders (Id I, CustId I, Score I)
    CREATE CURSOR jw_bench_customers (Id I, Tier I)
    TRY
        FOR LOCAL i := 1 AS INT TO 400
            INSERT INTO jw_bench_orders VALUES (i, i, i)
        NEXT
        FOR LOCAL i := 1 AS INT TO 800
            INSERT INTO jw_bench_customers VALUES (i, i % 5)
        NEXT
        DbSelectArea("jw_bench_orders")
        IF !DbCreateOrder("ScoreTag",, "Score")
            THROW Exception{"Failed to create jw_bench_orders index"}
        ENDIF
        OrdSetFocus(0)
        DbSelectArea("jw_bench_customers")
        IF !DbCreateOrder("IdTag",, "Id")
            THROW Exception{"Failed to create jw_bench_customers index"}
        ENDIF
        // No active order: exercises Rushmore BETWEEN + multi-tag zero-prescan IndexJoin.
        OrdSetFocus(0)

        LOCAL query := "SELECT COUNT(*) AS MatchCount FROM jw_bench_orders o " + ;
            "INNER JOIN jw_bench_customers c ON o.CustId = c.Id " + ;
            "WHERE o.Score BETWEEN 200 AND 210 INTO CURSOR JwBenchResult" AS STRING
        ReportBenchmark(query, "JwBenchResult", warmups, iterations, ;
            { => VerifyResultCount(11) }, TRUE, { disabled => CheckJoinWhereCounters(disabled) })

        Console.WriteLine("  Indexed cross-table OR")
        LOCAL orQuery := "SELECT COUNT(*) AS MatchCount FROM jw_bench_orders o " + ;
            "INNER JOIN jw_bench_customers c ON o.CustId = c.Id " + ;
            "WHERE (o.Score BETWEEN 200 AND 210 AND c.Id BETWEEN 200 AND 210) " + ;
            "OR (o.Score BETWEEN 300 AND 310 AND c.Id BETWEEN 300 AND 310) INTO CURSOR JwBenchResult" AS STRING
        ReportBenchmark(orQuery, "JwBenchResult", warmups, iterations, ;
            { => VerifyResultCount(22) }, TRUE, { disabled => CheckQueryDiagnostic(disabled, "CrossTableOrCandidatePlans", 1) })

        Console.WriteLine("  Independent indexed OR arms")
        LOCAL measure := { predicate, expected, selective =>
            Console.WriteLine("  " + predicate)
            ReportBenchmark("SELECT COUNT(*) AS MatchCount FROM jw_bench_orders o, jw_bench_customers c " + ;
                "WHERE " + predicate + " INTO CURSOR JwBenchResult", "JwBenchResult", warmups, iterations, ;
                { => VerifyResultCount(expected) }, TRUE, ;
                { disabled => CheckQueryDiagnostic(disabled .OR. !selective, "IndependentCrossTableOrPlans", 1) })
        } AS Action<STRING, INT, LOGIC>
        VAR arms := "(o.Score = 200 OR c.Id = 300 OR o.Score = 350 OR c.Id = 600)"
        measure("o.Score = 200 OR c.Id = 300", 1199, TRUE)
        measure(arms, 2396, TRUE)
        measure(arms + " AND c.Tier = 0", 1116, TRUE)
        measure("o.Score <= 250 AND " + arms + " AND c.Id <= 400", 649, TRUE)
        measure("o.Score <= 200 OR c.Id <= 400", 240000, FALSE)
    FINALLY
        IF Used("jw_bench_orders")
            USE IN jw_bench_orders
        ENDIF
        IF Used("jw_bench_customers")
            USE IN jw_bench_customers
        ENDIF
    END TRY
    RETURN

FUNCTION CheckJoinWhereCounters(disabled AS LOGIC) AS Action
    LOCAL idxPrev := SqlOptimizationCount("IndexJoins") AS INT
    LOCAL prePrev := SqlOptimizationCount("WherePrefilteredJoins") AS INT
    RETURN { =>
        VerifySqlOptimization("IndexJoins", idxPrev)
        VerifySqlOptimization("WherePrefilteredJoins", prePrev)
    }

FUNCTION CommaEquiJoinHashBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR comma_bench_l (Id I, KeyId I)
    CREATE CURSOR comma_bench_r (KeyId I, Val I)
    TRY
        FOR LOCAL i := 1 AS INT TO 300
            INSERT INTO comma_bench_l VALUES (i, i)
            INSERT INTO comma_bench_r VALUES (i, i * 3)
        NEXT

        LOCAL query := "SELECT COUNT(*) AS MatchCount FROM comma_bench_l l, comma_bench_r r " + ;
            "WHERE l.KeyId = r.KeyId INTO CURSOR CommaBenchResult" AS STRING
        ReportBenchmark(query, "CommaBenchResult", warmups, iterations, ;
            { => VerifyResultCount(300) }, TRUE, { disabled => CheckOptimizerCounter("HashJoins") })
    FINALLY
        IF Used("comma_bench_l")
            USE IN comma_bench_l
        ENDIF
        IF Used("comma_bench_r")
            USE IN comma_bench_r
        ENDIF
    END TRY
    RETURN

FUNCTION CardinalityHashOverIndexBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR card_bench_outer (Id I, LookupId I)
    CREATE CURSOR card_bench_inner (LookupId I, Label C(8))
    TRY
        FOR LOCAL i := 1 AS INT TO 2000
            INSERT INTO card_bench_outer VALUES (i, (i % 40) + 1)
        NEXT
        FOR LOCAL i := 1 AS INT TO 40
            INSERT INTO card_bench_inner VALUES (i, "L" + AllTrim(Str(i)))
        NEXT
        DbSelectArea("card_bench_inner")
        IF !DbCreateOrder("LookupTag",, "LookupId")
            THROW Exception{"Failed to create card_bench_inner index"}
        ENDIF
        OrdSetFocus("LookupTag")

        LOCAL query := "SELECT COUNT(*) AS MatchCount FROM card_bench_outer o " + ;
            "INNER JOIN card_bench_inner i ON o.LookupId = i.LookupId INTO CURSOR CardBenchResult" AS STRING
        ReportBenchmark(query, "CardBenchResult", warmups, iterations, ;
            { => VerifyResultCount(2000) }, TRUE, { disabled => CheckOptimizerCounter("HashJoins") })
    FINALLY
        IF Used("card_bench_outer")
            USE IN card_bench_outer
        ENDIF
        IF Used("card_bench_inner")
            USE IN card_bench_inner
        ENDIF
    END TRY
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

FUNCTION GroupedExpressionBenchmark(warmups AS INT, iterations AS INT, useCurrency := FALSE AS LOGIC, implicitOrder := FALSE AS LOGIC) AS VOID
    IF useCurrency
        CREATE CURSOR grp_bench_tbl (GrpKey C(16), Val Y)
    ELSE
        CREATE CURSOR grp_bench_tbl (GrpKey C(16), Val I)
    ENDIF
    FOR LOCAL g := 1 AS INT TO 500
        LOCAL lbl := IIF(g % 2 == 0, "O'Grp" + AllTrim(Str(g)), "Grp" + AllTrim(Str(g))) AS STRING
        INSERT INTO grp_bench_tbl VALUES (lbl, g)
        INSERT INTO grp_bench_tbl VALUES (lbl, g * 2)
        INSERT INTO grp_bench_tbl VALUES (lbl, g * 3)
    NEXT

    LOCAL query := "SELECT GrpKey, SUM(Val) AS TotalVal, AVG(Val) AS AvgVal, COUNT(*) AS Cnt FROM grp_bench_tbl GROUP BY GrpKey HAVING SUM(Val) >= 300" AS STRING
    IF !implicitOrder
        query += " ORDER BY TotalVal DESC"
    ENDIF
    query += " INTO CURSOR GrpBenchResult"

    ReportBenchmark(query, "GrpBenchResult", warmups, iterations, { => VerifyGroupedResult(implicitOrder) }, FALSE)
    RETURN

FUNCTION GroupedPaddedTextBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR grp_padded_bench (GrpKey C(64))
    TRY
        FOR LOCAL groupIndex := 1 AS INT TO 100
            LOCAL label := "Group" + groupIndex:ToString() AS STRING
            FOR LOCAL repeatIndex := 1 AS INT TO 100
                INSERT INTO grp_padded_bench VALUES (label)
            NEXT
        NEXT
        LOCAL query := "SELECT GrpKey, COUNT(*) AS Hits FROM grp_padded_bench " + ;
            "GROUP BY GrpKey ORDER BY GrpKey INTO CURSOR GrpBenchResult" AS STRING
        ReportBenchmark(query, "GrpBenchResult", warmups, iterations, { => VerifyPaddedGroups() }, FALSE)
    FINALLY
        IF Used("grp_padded_bench")
            USE IN grp_padded_bench
        ENDIF
    END TRY
    RETURN

FUNCTION VerifyPaddedGroups() AS VOID
    IF RecCount() != 100
        THROW Exception{"Expected 100 padded text groups"}
    ENDIF
    DbGoTop()
    DO WHILE !Eof()
        IF (LONG)FieldGet(2) != 100
            THROW Exception{"Expected 100 rows per padded text group"}
        ENDIF
        DbSkip()
    ENDDO
    RETURN

FUNCTION VerifyGroupedResult(implicitOrder AS LOGIC) AS VOID
    IF RecCount() != 451
        THROW Exception{"Expected 451 groups, got " + RecCount():ToString()}
    ENDIF
    DbGoTop()
    IF implicitOrder
        LOCAL previous := "" AS STRING
        DO WHILE !Eof()
            VAR key := (STRING)FieldGet(1)
            IF String.CompareOrdinal(previous, key) >= 0
                THROW Exception{"Grouped benchmark returned keys out of order"}
            ENDIF
            previous := key
            DbSkip()
        ENDDO
    ELSEIF (LONG)FieldGet(2) != 3000 .OR. (LONG)FieldGet(4) != 3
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

FUNCTION CheckRushmoreSeeks(disabled AS LOGIC, enabledSeeks AS INT) AS Action
    LOCAL previous := QueryOptimizerIndexSeekCount() AS INT
    LOCAL expected := IIF(disabled, 0, enabledSeeks) AS INT
    RETURN { => VerifyRushmoreSeeks(previous, expected) }

FUNCTION VerifyRushmoreSeeks(previous AS INT, expected AS INT) AS VOID
    LOCAL seeks := QueryOptimizerIndexSeekCount() - previous AS INT
    IF seeks != expected
        THROW Exception{i"Expected {expected} Rushmore index seeks, got {seeks}"}
    ENDIF
    RETURN

FUNCTION RushmoreExpressionIndexBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR rm_expr_bench (Id I, Name C(16))
    TRY
        FOR LOCAL i := 1 AS INT TO 20000
            INSERT INTO rm_expr_bench VALUES (i, IIF(i % 1000 == 42, "Smith           ", "User" + PadL(AllTrim(Str(i)), 6, "0") + "      "))
        NEXT
        DbSelectArea("rm_expr_bench")
        IF !DbCreateOrder("UNameTag",, "UPPER(Name)")
            THROW Exception{"Failed to create UPPER(Name) benchmark order"}
        ENDIF
        OrdSetFocus(0)
        DbGoTop()
        PRIVATE pcBenchName := "smith"
        LOCAL query := "SELECT COUNT(*) AS MatchCount FROM rm_expr_bench WHERE UPPER(Name) = UPPER(m.pcBenchName) INTO CURSOR RmExprBenchResult" AS STRING
        ReportBenchmark(query, "RmExprBenchResult", warmups, iterations, { => VerifyResultCount(20) }, ;
            TRUE, { disabled => CheckQueryDiagnostic(disabled, "ExpressionIndexSeeks", 1) })
    FINALLY
        IF Used("rm_expr_bench")
            USE IN rm_expr_bench
        ENDIF
    END TRY
    RETURN

FUNCTION TemporaryIndexesBenchmark(warmups AS INT, iterations AS INT, correlationOnly := FALSE AS LOGIC) AS VOID
    VAR saved := RuntimeState.SqlOptimizeTemporaryIndexes
    CREATE CURSOR ti_outer (Id I, Hi I)
    CREATE CURSOR ti_inner (Id I, Part I, Note1 C(64), Note2 C(64), Note3 C(64), Note4 C(64))
    TRY
        FOR VAR i := 1 TO 512
            INSERT INTO ti_inner VALUES (i, i % 8, 'first', 'second', 'third', 'fourth')
            IF i <= 128
                INSERT INTO ti_outer VALUES (i, i + 2)
            ENDIF
        NEXT
        VAR correlation := "FROM ti_outer a WHERE EXISTS (SELECT * FROM ti_inner b WHERE b.Id >= a.Id AND b.Id < a.Hi)"
        IF correlationOnly
            RuntimeState.SqlOptimizeTemporaryIndexes := TRUE
            ReportBenchmark("SELECT COUNT(*) " + correlation + " INTO CURSOR ti_result", "ti_result", ;
                warmups, iterations, { => VerifyResultCount(128) }, FALSE, { disabled => CheckOptimizerCounter("TemporaryIndexProbes") })
            RETURN
        ENDIF
        FOREACH VAR enabled IN <LOGIC>{FALSE, TRUE}
            RuntimeState.SqlOptimizeTemporaryIndexes := enabled
            Console.WriteLine(i"  SqlOptimizeTemporaryIndexes = {enabled}")
            LOCAL measure := { query, expected =>
                Console.WriteLine("  " + query)
                ReportBenchmark("SELECT COUNT(*) " + query + " INTO CURSOR ti_result", "ti_result", ;
                    warmups, iterations, { => VerifyResultCount(expected) }, FALSE)
            } AS Action<STRING, INT>
            measure("FROM ti_outer a JOIN ti_inner b ON b.Id >= a.Id AND b.Id < a.Hi", 256)
            measure("FROM ti_outer a JOIN (SELECT Id FROM ti_inner) b ON b.Id >= a.Id AND b.Id < a.Hi", 256)
            measure("FROM ti_outer a JOIN ti_inner b ON b.Id >= a.Id", 57408)
            measure(correlation, 128)
            measure("FROM ti_outer a WHERE (SELECT COUNT(*) FROM ti_inner b WHERE b.Id >= a.Id AND b.Id < a.Hi) = 2", 128)
            VAR ranges := List<STRING>{}
            FOR VAR n := 1 TO 24
                ranges:Add(i"Id BETWEEN {n * 10} AND {n * 10 + 1}")
            NEXT
            measure("FROM ti_inner WHERE " + String.Join(" OR ", ranges), 48)
            Console.WriteLine("  Compound TOP")
            ReportBenchmark("SELECT TOP 8 Id, Part, Note1, Note2, Note3, Note4 FROM ti_inner ORDER BY Part, Id DESC INTO CURSOR ti_result", ;
                "ti_result", warmups, iterations, { =>
                    IF RecCount() != 8 .OR. (INT)FieldGet(1) != 512
                        THROW Exception{"Unexpected temporary TOP result"}
                    ENDIF
                }, FALSE)
        NEXT
    FINALLY
        RuntimeState.SqlOptimizeTemporaryIndexes := saved
        USE IN ti_outer
        USE IN ti_inner
    END TRY
    RETURN

FUNCTION ComplexExpressionIndexBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR saved := RuntimeState.SqlOptimizeExpressionIndexes
    CREATE CURSOR expr_bench (Id I, Code C(6))
    TRY
        FOR VAR i := 1 TO 20000
            INSERT INTO expr_bench VALUES (i, IIF(i % 1000 == 42, "ab1234", "cd1234"))
        NEXT
        DbSelectArea("expr_bench")
        IF !DbCreateOrder("amount",, "Id * 2") .OR. !DbCreateOrder("label",, "UPPER(LEFT(Code, 2)) + RIGHT(Code, 4)")
            THROW Exception{"Failed to create benchmark expression indexes"}
        ENDIF
        OrdSetFocus(0)
        FOREACH VAR enabled IN <LOGIC>{FALSE, TRUE}
            RuntimeState.SqlOptimizeExpressionIndexes := enabled
            Console.WriteLine(i"  SqlOptimizeExpressionIndexes = {enabled}")
            LOCAL measure := { predicate, expected, indexed =>
                Console.WriteLine("  " + predicate)
                VAR query := "SELECT COUNT(*) FROM expr_bench WHERE " + predicate + " INTO CURSOR expr_result"
                ReportBenchmark(query, "expr_result", warmups, iterations, { => VerifyResultCount(expected) }, ;
                    FALSE, { disabled => CheckQueryDiagnostic(disabled, "ExpressionIndexSeeks", IIF(enabled .AND. indexed, 1, 0)) })
            } AS Action<STRING, INT, LOGIC>
            measure("UPPER(LEFT(Code, 2)) + RIGHT(Code, 4) = 'AB1234'", 20, TRUE)
            measure("Id * 2 BETWEEN 20000 AND 20038", 20, TRUE)
            measure("Id * 3 = 30000", 1, FALSE)
        NEXT
    FINALLY
        RuntimeState.SqlOptimizeExpressionIndexes := saved
        IF Used("expr_bench")
            USE IN expr_bench
        ENDIF
    END TRY
    RETURN

FUNCTION RushmoreCompositePrefixBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR rm_comp_bench (Id I, Dept C(4), Code C(6))
    TRY
        FOR LOCAL i := 1 AS INT TO 20000
            LOCAL dept := IIF(i % 1000 == 7, "ENG ", "D" + PadL(AllTrim(Str(i % 50)), 3, "0")) AS STRING
            INSERT INTO rm_comp_bench VALUES (i, dept, PadL(AllTrim(Str(i)), 6, "0"))
        NEXT
        DbSelectArea("rm_comp_bench")
        IF !DbCreateOrder("DeptCode",, "Dept + Code")
            THROW Exception{"Failed to create Dept + Code benchmark order"}
        ENDIF
        OrdSetFocus(0)
        DbGoTop()
        LOCAL query := "SELECT COUNT(*) AS MatchCount FROM rm_comp_bench WHERE Dept = 'ENG' INTO CURSOR RmCompBenchResult" AS STRING
        ReportBenchmark(query, "RmCompBenchResult", warmups, iterations, { => VerifyResultCount(20) }, ;
            TRUE, { disabled => CheckQueryDiagnostic(disabled, "CompositePrefixSeeks", 1) })
    FINALLY
        IF Used("rm_comp_bench")
            USE IN rm_comp_bench
        ENDIF
    END TRY
    RETURN

FUNCTION RushmoreIsNullIndexBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR rm_null_bench (Id I, ShipDate D NULL)
    TRY
        FOR LOCAL i := 1 AS INT TO 20000
            LOCAL vShip := IIF(i % 1000 == 1, (USUAL).NULL., (USUAL)({^2024-01-01} + (i % 365))) AS USUAL
            INSERT INTO rm_null_bench VALUES (i, vShip)
        NEXT
        DbSelectArea("rm_null_bench")
        IF !DbCreateOrder("ShipTag",, "ShipDate")
            THROW Exception{"Failed to create ShipDate nullable benchmark order"}
        ENDIF
        OrdSetFocus(0)
        DbGoTop()
        LOCAL query := "SELECT COUNT(*) AS MatchCount FROM rm_null_bench WHERE ShipDate IS NULL INTO CURSOR RmNullBenchResult" AS STRING
        ReportBenchmark(query, "RmNullBenchResult", warmups, iterations, { => VerifyResultCount(20) }, ;
            TRUE, { disabled => CheckQueryDiagnostic(disabled, "NullIndexScans", 1) })
    FINALLY
        IF Used("rm_null_bench")
            USE IN rm_null_bench
        ENDIF
    END TRY
    RETURN

FUNCTION UnindexedAnsiJoinBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR bench_ansi_left (Id I, Code C(6))
    CREATE CURSOR bench_ansi_right (Id I)
    VAR previousAnsi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
    VAR previousExact := Set(_SET_EXACT)
    TRY
        FOR LOCAL i := 1 AS INT TO 200
            INSERT INTO bench_ansi_left VALUES (i, IIF(i % 2 == 0, "ABC", "AB"))
            INSERT INTO bench_ansi_right VALUES (i)
        NEXT
        RuntimeState.SetValue(Set.SqlAnsi, FALSE)
        Set(_SET_EXACT, TRUE)
        ReportBenchmark("SELECT COUNT(*) AS MatchCount FROM bench_ansi_left l, bench_ansi_right r " + ;
            "WHERE l.Code = 'AB' AND r.Id = 1 INTO CURSOR bench_ansi_result", ;
            "bench_ansi_result", warmups, iterations, { => VerifyResultCount(200) }, TRUE)
    FINALLY
        Set(_SET_EXACT, previousExact)
        RuntimeState.SetValue(Set.SqlAnsi, previousAnsi)
        USE IN bench_ansi_right
        USE IN bench_ansi_left
    END TRY
    RETURN

FUNCTION PureFunctionPrefilteredJoinBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR rm_pf_left (Id I, Region C(4))
    CREATE CURSOR rm_pf_right (Id I, LeftId I, Note C(12))
    TRY
        FOR LOCAL i := 1 AS INT TO 400
            INSERT INTO rm_pf_left VALUES (i, IIF(i <= 25, "EU  ", "US  "))
        NEXT
        FOR LOCAL i := 1 AS INT TO 800
            INSERT INTO rm_pf_right VALUES (i, i, IIF(i % 2 == 0, "Active      ", "            "))
        NEXT
        DbSelectArea("rm_pf_left")
        IF !DbCreateOrder("RegTag",, "Region")
            THROW Exception{"Failed to create rm_pf_left Region order"}
        ENDIF
        OrdSetFocus(0)
        DbSelectArea("rm_pf_right")
        IF !DbCreateOrder("LIdTag",, "LeftId")
            THROW Exception{"Failed to create rm_pf_right LeftId order"}
        ENDIF
        OrdSetFocus(0)
        LOCAL query := "SELECT COUNT(*) AS MatchCount FROM rm_pf_left l INNER JOIN rm_pf_right r ON l.Id = r.LeftId " + ;
            "WHERE l.Region = 'EU' AND !EMPTY(r.Note) INTO CURSOR RmPfJoinBenchResult" AS STRING
        ReportBenchmark(query, "RmPfJoinBenchResult", warmups, iterations, { => VerifyResultCount(12) }, ;
            TRUE, { disabled => CheckOptimizerCounter("WherePrefilteredJoins") })
    FINALLY
        IF Used("rm_pf_left")
            USE IN rm_pf_left
        ENDIF
        IF Used("rm_pf_right")
            USE IN rm_pf_right
        ENDIF
    END TRY
    RETURN


FUNCTION TinyJoinCrossoverBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR tiny_bench_l (Id I)
    CREATE CURSOR tiny_bench_r (Id I)
    FOR VAR key := 1 TO 4
        INSERT INTO tiny_bench_l VALUES (key)
        INSERT INTO tiny_bench_r VALUES (key)
    NEXT
    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM tiny_bench_l l JOIN tiny_bench_r r ON l.Id = r.Id" AS STRING
    LOCAL destination := " INTO CURSOR tiny_bench_res" AS STRING
    Console.WriteLine("  Unindexed 4 x 4")
    ReportBenchmark(query + destination, "tiny_bench_res", warmups, iterations, { => VerifyResultCount(4) }, TRUE)
    DbSelectArea("tiny_bench_r")
    IF !DbCreateOrder("IdTag",, "Id")
        THROW Exception{"Could not create tiny join benchmark index"}
    ENDIF
    OrdSetFocus(0)
    Console.WriteLine("  Indexed 4 x 4")
    ReportBenchmark(query + destination, "tiny_bench_res", warmups, iterations, { => VerifyResultCount(4) }, TRUE)
    FOR VAR key := 5 TO 28
        INSERT INTO tiny_bench_r VALUES (key)
    NEXT
    Console.WriteLine("  Bitmap-prefiltered 4 x 4")
    ReportBenchmark(query + " WHERE r.Id <= 4" + destination, "tiny_bench_res", warmups, iterations, ;
        { => VerifyResultCount(4) }, TRUE)
    Console.WriteLine("  Indexed 4 x 28")
    ReportBenchmark(query + destination, "tiny_bench_res", warmups, iterations, { => VerifyResultCount(4) }, TRUE)
    RETURN

FUNCTION SmallerLeftHashBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR small_hash_l (K I)
    FOR VAR i := 1 TO 32
        INSERT INTO small_hash_l VALUES (i)
    NEXT
    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM small_hash_l l JOIN small_hash_r r ON l.K = r.K INTO CURSOR SmallHashResult" AS STRING
    FOR VAR dense := 0 TO 1
        CREATE CURSOR small_hash_r (K I)
        FOR VAR i := 1 TO 30000
            VAR key := IIF(dense == 0, i, (i % 32) + 1)
            INSERT INTO small_hash_r VALUES (key)
        NEXT
        LOCAL expected := IIF(dense == 0, 32, 30000) AS INT
        Console.WriteLine(IIF(dense == 0, "  Sparse matches", "  Dense matches"))
        ReportBenchmark(query, "SmallHashResult", warmups, iterations, ;
            { => VerifyResultCount(expected) }, FALSE, { disabled => CheckOptimizerCounter("LeftBuildHashJoins") })
        DbCloseArea("small_hash_r")
    NEXT
    RETURN

FUNCTION UnqualifiedCorrelatedExistsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR uce_parent (CustId I)
    CREATE CURSOR uce_child (Cid I, Active L)
    FOR VAR i := 1 TO 200
        INSERT INTO uce_parent VALUES (i)
        INSERT INTO uce_child VALUES (i, (i % 4) == 0)
    NEXT
    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM uce_parent WHERE EXISTS (SELECT 1 FROM uce_child WHERE Cid = CustId AND Active) INTO CURSOR UceBenchResult" AS STRING
    ReportBenchmark(query, "UceBenchResult", warmups, iterations, ;
        { => VerifyResultCount(50) }, TRUE, { disabled => CheckOptimizerCounter("CorrelatedExistsPlans") })
    DbCloseArea("uce_child")
    DbCloseArea("uce_parent")
    RETURN

FUNCTION CorrelatedUnionExistsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR cue_parent (Id I, Code C(6))
    CREATE CURSOR cue_left (Cid I, Active L)
    CREATE CURSOR cue_right (Code C(6), Active L)
    FOR VAR i := 1 TO 120
        LOCAL code := "C" + PadL(AllTrim(Str(i)), 5, "0") AS STRING
        INSERT INTO cue_parent VALUES (i, code)
        INSERT INTO cue_left VALUES (i, (i % 4) == 0)
        INSERT INTO cue_right VALUES (code, (i % 6) == 0)
    NEXT
    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM cue_parent p WHERE EXISTS (" + ;
        "SELECT 1 FROM cue_left l WHERE l.Cid = p.Id AND l.Active UNION " + ;
        "SELECT 1 FROM cue_right r WHERE r.Code = p.Code AND r.Active) INTO CURSOR CueBenchResult" AS STRING
    ReportBenchmark(query, "CueBenchResult", warmups, iterations, ;
        { => VerifyResultCount(40) }, TRUE, { disabled => CheckOptimizerCounter("CorrelatedExistsPlans") })
    DbCloseArea("cue_right")
    DbCloseArea("cue_left")
    DbCloseArea("cue_parent")
    RETURN

FUNCTION CorrelatedUnionInBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR cui_parent (Id I, Code C(6), TargetVal I)
    CREATE CURSOR cui_left (Cid I, Val I)
    CREATE CURSOR cui_right (Code C(6), Val I)
    FOR VAR i := 1 TO 120
        LOCAL code := "C" + PadL(AllTrim(Str(i)), 5, "0") AS STRING
        INSERT INTO cui_parent VALUES (i, code, i * 10)
        INSERT INTO cui_left VALUES (i, IIF((i % 3) == 0, i * 10, -1))
        INSERT INTO cui_right VALUES (code, IIF((i % 5) == 0, i * 10, -2))
    NEXT
    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM cui_parent p WHERE p.TargetVal IN (" + ;
        "SELECT l.Val FROM cui_left l WHERE l.Cid = p.Id UNION " + ;
        "SELECT r.Val FROM cui_right r WHERE r.Code = p.Code) INTO CURSOR CuiBenchResult" AS STRING
    ReportBenchmark(query, "CuiBenchResult", warmups, iterations, ;
        { => VerifyResultCount(56) }, TRUE, { disabled => CheckOptimizerCounter("CorrelatedInPlans") })
    DbCloseArea("cui_right")
    DbCloseArea("cui_left")
    DbCloseArea("cui_parent")
    RETURN

FUNCTION CorrelatedUnionSetupBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR setup_parent (Id I)
    INSERT INTO setup_parent VALUES (1)
    INSERT INTO setup_parent VALUES (2)
    CREATE CURSOR setup_detail (Id I)
    INSERT INTO setup_detail VALUES (1)
    VAR branch := "SELECT d.Id FROM setup_detail d WHERE d.Id = p.Id"
    VAR query := "SELECT COUNT(*) FROM setup_parent p WHERE p.Id = (" + branch
    FOR VAR n := 2 TO 8
        query += " UNION " + branch
    NEXT
    ReportBenchmark(query + ") INTO CURSOR setup_result", "setup_result", warmups, iterations, ;
        { => VerifyResultCount(1) }, FALSE, { disabled => CheckOptimizerCounter("CorrelatedScalarPlans") })
    RETURN

FUNCTION CorrelatedUnionScalarMemoBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR cusm_parent (Id I, K1 I, K2 I)
    CREATE CURSOR cusm_left (K1 I, Amt I)
    CREATE CURSOR cusm_right (K2 I, Amt I)
    FOR VAR i := 1 TO 120
        LOCAL key := ((i - 1) % 10) + 1 AS INT
        INSERT INTO cusm_parent VALUES (i, key, key + 100)
    NEXT
    FOR VAR k := 1 TO 10
        INSERT INTO cusm_left VALUES (k, k * 10)
        INSERT INTO cusm_left VALUES (k, k * 20)
        INSERT INTO cusm_right VALUES (k + 100, k * 30)
    NEXT
    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM cusm_parent p WHERE (" + ;
        "SELECT SUM(l.Amt) FROM cusm_left l WHERE l.K1 = p.K1 GROUP BY l.K1 UNION " + ;
        "SELECT SUM(r.Amt) FROM cusm_right r WHERE r.K2 = p.K2 GROUP BY r.K2) >= 150 INTO CURSOR CusmBenchResult" AS STRING
    ReportBenchmark(query, "CusmBenchResult", warmups, iterations, ;
        { => VerifyResultCount(72) }, TRUE, { disabled => CheckOptimizerCounter("CorrelatedScalarCachePlans") })
    DbCloseArea("cusm_right")
    DbCloseArea("cusm_left")
    DbCloseArea("cusm_parent")
    RETURN

FUNCTION InMemoryCorrelatedScalarBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR imcs_outer (Id I, MinAmt I, Discount I)
    CREATE CURSOR imcs_inner (Id I, Status C(6), Amt I)
    FOR VAR i := 1 TO 150
        INSERT INTO imcs_outer VALUES (i, (i % 15) * 10, 5)
        INSERT INTO imcs_inner VALUES (i, IIF((i % 5) == 0, "OPEN  ", "CLOSED"), i)
    NEXT
    DbSelectArea("imcs_inner")
    IF !DbCreateOrder("StatusTag",, "Status")
        THROW Exception{"Failed to create imcs_inner Status index"}
    ENDIF
    OrdSetFocus(0)
    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM imcs_outer o WHERE (" + ;
        "SELECT MAX(i.Amt) FROM imcs_inner i WHERE i.Status = 'OPEN' AND i.Amt > o.MinAmt) - o.Discount >= 100 INTO CURSOR ImcsBenchResult" AS STRING
    ReportBenchmark(query, "ImcsBenchResult", warmups, iterations, ;
        { => VerifyResultCount(150) }, TRUE, { disabled => CheckOptimizerCounter("InMemoryScalarExecutions") })
    DbCloseArea("imcs_inner")
    DbCloseArea("imcs_outer")
    RETURN

FUNCTION InMemoryCorrelatedInBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR imci_outer (Id I, MinAmt I, TargetVal I)
    CREATE CURSOR imci_inner (Id I, Status C(6), Amt I, TagVal I)
    FOR VAR i := 1 TO 150
        INSERT INTO imci_outer VALUES (i, (i % 15) * 10, i)
        INSERT INTO imci_inner VALUES (i, IIF((i % 5) == 0, "OPEN  ", "CLOSED"), i, i)
    NEXT
    DbSelectArea("imci_inner")
    IF !DbCreateOrder("StatusTag",, "Status")
        THROW Exception{"Failed to create imci_inner Status index"}
    ENDIF
    OrdSetFocus(0)
    LOCAL query := "SELECT COUNT(*) AS MatchCount FROM imci_outer o WHERE o.TargetVal IN (" + ;
        "SELECT i.TagVal FROM imci_inner i WHERE i.Status = 'OPEN' AND i.Amt >= o.MinAmt) INTO CURSOR ImciBenchResult" AS STRING
    ReportBenchmark(query, "ImciBenchResult", warmups, iterations, ;
        { => VerifyResultCount(21) }, TRUE, { disabled => CheckOptimizerCounter("InMemoryValueListExecutions") })
    DbCloseArea("imci_inner")
    DbCloseArea("imci_outer")
    RETURN

FUNCTION ResidualScanBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR residual_rows (Id I, Grp I, Flag I)
    FOR VAR n := 1 TO 10000
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, n % 5)
        FieldPut(3, n % 4)
    NEXT
    INDEX ON Grp TAG group_tag
    OrdSetFocus(0)
    LOCAL measure := { fieldName, predicate, expected =>
        Console.WriteLine(i"  COUNT({fieldName}) WHERE {predicate}")
        ReportBenchmark(i"SELECT COUNT({fieldName}) AS Matches FROM residual_rows WHERE {predicate} INTO CURSOR ResidualResult", ;
            "ResidualResult", warmups, iterations, { => VerifyResultCount(expected) }, TRUE)
    } AS Action<STRING, STRING, INT>
    measure("*", "Flag = 1", 2500)
    measure("*", "Flag IN (1, 3)", 5000)
    measure("*", "Id IN (1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32)", 32)
    measure("*", "Flag IN (1, Grp)", 4000)
    measure("*", "INLIST(Flag, 1, 3)", 5000)
    measure("*", "Grp = 2 AND Flag = 1", 500)
    measure("*", "Grp = 2 AND Flag IN (1, 3)", 1000)
    measure("Id", "Grp = 2 AND Flag IN (1, 3)", 1000)
    RETURN

FUNCTION RepeatedSelectBenchmark(warmups AS INT, iterations AS INT) AS VOID
    // Empty sources isolate planning and cursor setup from result volume.
    CREATE CURSOR planning_rows (Id I, Grp I)
    ReportBenchmark("SELECT COUNT(*) AS Matches FROM planning_rows a JOIN planning_rows b ON a.Grp = b.Grp " + ;
        "WHERE a.Id BETWEEN 10 AND 50 AND b.Id > 2 INTO CURSOR PlanningResult", ;
        "PlanningResult", warmups, iterations, { => VerifyResultCount(0) }, TRUE)
    RETURN

FUNCTION PointEqualitySeekBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR pt_seek (Id I, Val I)
    FOR LOCAL rowNumber := 1 AS INT TO 20000
        DbAppend()
        FieldPut(1, rowNumber)
        FieldPut(2, rowNumber * 3)
    NEXT
    DbSelectArea("pt_seek")
    IF !DbCreateOrder("IdTag",, "Id")
        THROW Exception{"Failed to create PointEqualitySeek index"}
    ENDIF
    OrdSetFocus(0)

    LOCAL query := "SELECT COUNT(*) AS Matches FROM pt_seek WHERE Id = 17500 INTO CURSOR PtSeekResult" AS STRING
    ReportBenchmark(query, "PtSeekResult", warmups, iterations, ;
        { => VerifyResultCount(1) }, TRUE, { disabled => CheckRushmoreSeeks(disabled, 1) })
    DbCloseArea("pt_seek")
    RETURN

FUNCTION NotDeletedFilteredSeekBenchmark(warmups AS INT, iterations AS INT) AS VOID
    LOCAL savedDeleted := SetDeleted() AS LOGIC
    TRY
        CREATE CURSOR nd_seek (Id I, Val I)
        FOR LOCAL rowNumber := 1 AS INT TO 20000
            DbAppend()
            FieldPut(1, rowNumber)
            FieldPut(2, rowNumber * 3)
            IF rowNumber % 10 == 0
                DbDelete()
            ENDIF
        NEXT
        DbSelectArea("nd_seek")
        OrdCondSet("!DELETED()", {|| !Deleted()})
        IF !DbCreateOrder("IdNoDel",, "Id")
            THROW Exception{"Failed to create FOR !DELETED() index"}
        ENDIF
        OrdCondSet()
        OrdSetFocus(0)
        SetDeleted(TRUE)

        LOCAL query := "SELECT COUNT(*) AS Matches FROM nd_seek WHERE Id = 17505 INTO CURSOR NdSeekResult" AS STRING
        ReportBenchmark(query, "NdSeekResult", warmups, iterations, ;
            { => VerifyResultCount(1) }, TRUE, { disabled => CheckRushmoreSeeks(disabled, 1) })
        DbCloseArea("nd_seek")
    FINALLY
        SetDeleted(savedDeleted)
    END TRY
    RETURN

FUNCTION WideTableInsertBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR samples := List<REAL8>{iterations}
    VAR timer := Stopwatch{}
    FOR LOCAL sample := -warmups TO iterations - 1
        CREATE CURSOR wide_ins (C1 I, C2 I, C3 I, C4 I, C5 I, C6 I, C7 I, C8 I, C9 I, C10 I, ;
            C11 I, C12 I, C13 I, C14 I, C15 I, C16 I, C17 I, C18 I, C19 I, C20 I)
        TRY
            timer:Restart()
            FOR LOCAL rowNum := 1 AS INT TO 1000
                INSERT INTO wide_ins (C1, C3, C5, C7, C9, C11, C13, C15, C17, C19) ;
                    VALUES (rowNum, rowNum + 1, rowNum + 2, rowNum + 3, rowNum + 4, ;
                            rowNum + 5, rowNum + 6, rowNum + 7, rowNum + 8, rowNum + 9)
            NEXT
            timer:Stop()
            IF RecCount() != 1000
                THROW Exception{"Unexpected WideTableInsert row count"}
            ENDIF
            IF sample >= 0
                samples:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
        FINALLY
            DbCloseArea("wide_ins")
        END TRY
    NEXT
    Console.WriteLine(i"  Median {SampleMedian(samples):F3} ms (1000 rows x 20 cols)")
    RETURN

STATIC FUNCTION VerifyTopRows(expected AS INT) AS VOID
    IF RecCount() != expected
        THROW Exception{i"Expected {expected} result rows, got {RecCount()}"}
    ENDIF
    RETURN

FUNCTION IndexedOrderByBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    FOREACH VAR physical IN <LOGIC>{FALSE, TRUE}
        IF physical
            Console.WriteLine("  Physical DBF")
            CREATE TABLE ord_input FREE (id I, shuffled I, grp I, samekey I, descr C(64))
        ELSE
            Console.WriteLine("  In-memory cursor")
            CREATE CURSOR ord_input (id I, shuffled I, grp I, samekey I, descr C(64))
        ENDIF
        FOR VAR n := 1 TO 10000
            DbAppend()
            FieldPut(1, n)
            // Coprime stride gives a reproducible permutation of 1..10000.
            FieldPut(2, n * 7919 % 10000 + 1)
            FieldPut(3, (n - 1) % 100)
            FieldPut(4, 1)
            FieldPut(5, "row " + n:ToString())
        NEXT
        INDEX ON id TAG byid
        INDEX ON shuffled TAG byshuffle
        INDEX ON grp TAG bygrp
        INDEX ON samekey TAG bysame
        OrdSetFocus(0)
        ReportIndexedOrderBy(warmups, iterations, "id", "id")
        ReportIndexedOrderBy(warmups, iterations, "shuffled,id,grp,samekey,descr", "shuffled")
        ReportIndexedOrderBy(warmups, iterations, "id", "grp DESC", 100, 10000, 99, 9901)
        ReportIndexedOrderBy(warmups, iterations, "id", "samekey DESC")
        DbSelectArea("ord_input")
        OrdSetFocus("byshuffle")
        ReportIndexedOrderBy(warmups, iterations, "shuffled,id,grp,samekey,descr", "shuffled")
        ReportIndexedOrderBy(warmups, iterations, "shuffled", "shuffled DESC", 10000, 9901, 9900, 1)
        DbCloseArea("ord_input")
    NEXT
    RETURN

STATIC FUNCTION ReportIndexedOrderBy(warmups AS INT, iterations AS INT, columns AS STRING, ordering AS STRING, ;
        first := 1 AS INT, endGroup := 100 AS INT, nextGroup := 101 AS INT, last := 10000 AS INT) AS VOID
    DbSelectArea("ord_input")
    Console.WriteLine(i"  {columns} ORDER BY {ordering} (active order {IndexOrd()})")
    VAR query := i"SELECT {columns} FROM ord_input ORDER BY {ordering} INTO CURSOR ord_result"
    VAR peak := TYPEOF(XSharp.Parsers.SQLParser):Assembly:GetType("XSharp.Data.Sql.SqlOptimizationDiagnostics", TRUE):GetField( ;
        "LastIndexOrderPeak", System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static)
    VAR before := IIF(peak == NULL, 0, SqlOptimizationCount("IndexOrderedPlans"))
    VAR positions := <INT>{1, 100, 101, 10000}
    VAR expected := <INT>{first, endGroup, nextGroup, last}
    ReportBenchmark(query, "ord_result", warmups, iterations, { =>
        VerifyTopRows(10000)
        FOR VAR i := 1 TO positions:Length
            DbGoTo(positions[i])
            IF (INT)FieldGet(1) != expected[i]
                THROW Exception{i"Unexpected ORDER BY result at row {positions[i]}"}
            ENDIF
        NEXT
    }, FALSE)
    IF peak != NULL .AND. SqlOptimizationCount("IndexOrderedPlans") > before
        VAR buffered := (INT)peak:GetValue(NULL)
        Console.WriteLine(i"  Peak buffered rows {buffered}")
    ENDIF
    RETURN

FUNCTION IndexedTopBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR indexed_top (id I, grp I, samekey I, bucket I, descr C(32))
    FOR VAR n := 1 TO 20000
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, n % 100)
        FieldPut(3, 1)
        FieldPut(4, n % 20)
        FieldPut(5, "row " + n:ToString())
    NEXT
    INDEX ON id TAG byid
    INDEX ON grp TAG bygrp
    INDEX ON samekey TAG bysame
    OrdSetFocus(0)

    FOREACH VAR limit IN <INT>{10, 100, 1000, 16000}
        ReportIndexedTop(warmups, iterations, limit, "ORDER BY id", limit, 1, 1)
        ReportIndexedTop(warmups, iterations, limit, "ORDER BY id DESC", limit, 20000, -1)
    NEXT
    ReportIndexedTop(warmups, iterations, 10, "WHERE bucket = 0 ORDER BY id", 10, 20, 20)
    // Both ties at the cutoff and all-equal keys must retain physical row order.
    ReportIndexedTop(warmups, iterations, 10, "ORDER BY grp DESC", 200, 99, 100)
    ReportIndexedTop(warmups, iterations, 10, "ORDER BY samekey", 20000, 1, 1)
    RETURN

STATIC FUNCTION ReportIndexedTop(warmups AS INT, iterations AS INT, limit AS INT, clause AS STRING, ;
        expected AS INT, firstId AS INT, stride AS INT) AS VOID
    Console.WriteLine(i"  TOP {limit} {clause}")
    VAR query := i"SELECT TOP {limit} id,descr FROM indexed_top {clause} INTO CURSOR top_result"
    // Older runtimes used for comparison do not report indexed TOP visits.
    VAR visits := TYPEOF(XSharp.Parsers.SQLParser):Assembly:GetType("XSharp.Data.Sql.SqlOptimizationDiagnostics", TRUE):GetField( ;
        "IndexOrderedTopRows", System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static)
    VAR before := IIF(visits == NULL, 0, (INT)visits:GetValue(NULL))
    ReportBenchmark(query, "top_result", warmups, iterations, { =>
        VerifyTopRows(expected)
        FOREACH VAR row IN <INT>{1, limit, expected}
            DbGoTo(row)
            IF (INT)FieldGet(1) != firstId + (row - 1) * stride
                THROW Exception{i"Unexpected indexed TOP result at row {row}"}
            ENDIF
        NEXT
    }, FALSE)
    IF visits != NULL
        VAR scanned := ((INT)visits:GetValue(NULL) - before) / (warmups + iterations)
        Console.WriteLine(i"  Indexed rows visited per query {scanned:F0}")
    ENDIF
    RETURN

FUNCTION OrderedTopBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR top_input (id I, grp I, descr C(100), amount N(12,2), price Y)
    TRY
        FOR VAR n := 1 TO 20000
            DbAppend()
            FieldPut(1, n)
            FieldPut(2, n % 20)
            FieldPut(3, "wide row " + n:ToString())
            FieldPut(4, n / 100.0)
            FieldPut(5, n / 100.0)
        NEXT
        FOREACH VAR limit IN <INT>{10, 100, 1000}
            FOREACH VAR ordering IN <STRING>{"id", "id DESC", "grp"}
                VAR expected := IIF(ordering == "grp", 1000, limit)
                Console.WriteLine(i"  TOP {limit} ORDER BY {ordering}")
                ReportBenchmark(i"SELECT TOP {limit} id,grp,descr FROM top_input ORDER BY {ordering} INTO CURSOR top_result", ;
                    "top_result", warmups, iterations, { => VerifyTopRows(expected) }, TRUE)
            NEXT
        NEXT
        Console.WriteLine("  TOP 10 ORDER BY grp, id DESC (grp not projected)")
        ReportBenchmark("SELECT TOP 10 id,descr FROM top_input ORDER BY grp,id DESC INTO CURSOR top_result", ;
            "top_result", warmups, iterations, { =>
                VerifyTopRows(10)
                FOR VAR i := 1 TO 10
                    DbGoTo(i)
                    IF (INT)FieldGet(1) != 20000 - (i - 1) * 20
                        THROW Exception{"Unexpected mixed-key TOP order"}
                    ENDIF
                NEXT
            }, TRUE)
        Console.WriteLine("  Numeric and Currency aggregates")
        ReportBenchmark("SELECT grp,SUM(amount),AVG(price) FROM top_input GROUP BY grp INTO CURSOR top_result", ;
            "top_result", warmups, iterations, { => VerifyTopRows(20) }, TRUE)
    FINALLY
        IF Used("top_input")
            USE IN top_input
        ENDIF
    END TRY
    RETURN

FUNCTION TemporaryDiskIndexesBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR saved := RuntimeState.SqlOptimizeTemporaryIndexes
    VAR disk := RuntimeState.SqlOptimizeTemporaryDiskIndexes
    VAR memory := RuntimeState.SqlTemporaryIndexMemoryLimit
    IF !Int32.TryParse(Environment.GetEnvironmentVariable("XSHARP_SQL_DISK_ROWS"), OUT VAR rows) .OR. rows < 2048
        rows := 2048
    ENDIF
    IF !Int64.TryParse(Environment.GetEnvironmentVariable("XSHARP_SQL_DISK_MEMORY"), OUT VAR budget) .OR. budget < 65536
        budget := 65536
    ENDIF
    CREATE CURSOR td_outer (Id I, Hi I, Code C(240), Bucket I, Edge I)
    CREATE CURSOR td_inner (Id I, Code C(240), Delta I)
    TRY
        FOR VAR i := 1 TO rows
            VAR id := (i - 1) % 512 + 1
            VAR code := id:ToString("D4")
            INSERT INTO td_inner VALUES (id, code, 9)
            IF i <= 64
                INSERT INTO td_outer VALUES (i, i + 1, code, 0, IIF(i == 1, 513, i + 1))
            ENDIF
        NEXT
        RuntimeState.SqlTemporaryIndexMemoryLimit := budget
        VAR matches := (rows >> 9) * 64 + Math.Min(rows % 512, 64)
        FOR VAR mode := 0 TO 2
            RuntimeState.SqlOptimizeTemporaryIndexes := mode > 0
            RuntimeState.SqlOptimizeTemporaryDiskIndexes := mode == 2
            Console.WriteLine(i"  {rows} rows, {budget} bytes, temporary = {mode > 0}, disk = {mode == 2}")
            LOCAL measure := { query, expected =>
                VAR builds := SqlOptimizationCount("TemporaryDiskBuilds")
                VAR written := SqlOptimizationBytes("TemporaryBytesWritten")
                VAR reads := SqlOptimizationBytes("TemporaryBytesRead")
                Console.WriteLine("  " + query)
                ReportBenchmark("SELECT COUNT(*) " + query + " INTO CURSOR td_out", "td_out", ;
                    warmups, iterations, { => VerifyResultCount(expected) }, FALSE)
                VAR count := SqlOptimizationCount("TemporaryDiskBuilds") - builds
                VAR output := SqlOptimizationBytes("TemporaryBytesWritten") - written
                VAR input := SqlOptimizationBytes("TemporaryBytesRead") - reads
                VAR peak := SqlOptimizationBytes("TemporaryPeakDisk")
                Console.WriteLine(i"  {count} disk builds, {output} bytes written, {input} bytes read, {peak} peak disk bytes")
            } AS Action<STRING,INT>
            VAR span := "b.Id >= a.Id AND b.Id < a.Hi"
            measure("FROM td_outer a JOIN td_inner b ON " + span, matches)
            measure("FROM td_outer a JOIN (SELECT Id FROM td_inner) b ON " + span, matches)
            measure("FROM td_outer a JOIN td_inner b ON b.Code >= a.Code AND b.Code <= a.Code", matches)
            measure("FROM td_outer a WHERE EXISTS (SELECT * FROM td_inner b WHERE " + span + ")", 64)
            // The first probe spans the entire input, then the remaining probes are selective.
            VAR edgeMatches := matches + rows - ((rows - 1) >> 9) - 1
            VAR edge := "td_inner b ON b.Id >= a.Id AND b.Id < a.Edge"
            measure("FROM td_outer a JOIN " + edge, edgeMatches)
            measure("FROM td_outer a LEFT JOIN " + edge, edgeMatches)
            Console.WriteLine("  Range join with grouped DISTINCT")
            ReportBenchmark("SELECT a.Id, COUNT(DISTINCT b.Code) AS hits FROM td_outer a JOIN td_inner b ON " + ;
                span + " GROUP BY a.Id ORDER BY a.Id INTO CURSOR td_out", "td_out", warmups, iterations, { =>
                    IF RecCount() != 64 .OR. (INT)FieldGet(2) != 1
                        THROW InvalidOperationException{"Incorrect grouped range result"}
                    ENDIF
                }, FALSE)
            DbSelectArea("td_outer")
            ReportJoinedDml(warmups, iterations, "td_inner s WHERE s.Id >= td_outer.Id AND s.Id < td_outer.Hi", ;
                System.Linq.Enumerable.ToArray(System.Linq.Enumerable.Range(1, 64)), 64, "td_outer")
        NEXT
    FINALLY
        RuntimeState.SqlTemporaryIndexMemoryLimit := memory
        RuntimeState.SqlOptimizeTemporaryDiskIndexes := disk
        RuntimeState.SqlOptimizeTemporaryIndexes := saved
        USE IN td_outer
        USE IN td_inner
    END TRY
    RETURN

FUNCTION OrdinaryHashJoinBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR hj_outer (Id I)
    CREATE CURSOR hj_inner (Id I, Seq I)
    TRY
        FOR VAR i := 1 TO 8192
            INSERT INTO hj_outer VALUES (i)
            INSERT INTO hj_inner VALUES (i, i)
        NEXT
        ReportBenchmark("SELECT a.Id, b.Seq FROM hj_outer a JOIN hj_inner b ON a.Id = b.Id INTO CURSOR hj_out", ;
            "hj_out", warmups, iterations, { =>
                IF RecCount() != 8192 .OR. _TALLY != 8192
                    THROW InvalidOperationException{"Incorrect ordinary hash join"}
                ENDIF
            }, ;
            FALSE, { disabled => CheckOptimizerCounter("HashJoins") })
        SELECT Id FROM hj_inner WHERE Id <= 32 INTO CURSOR hj_keys READWRITE
        ReportBenchmark("SELECT COUNT(*) FROM FORCE hj_outer a JOIN hj_inner b ON a.Id = b.Id " + ;
            "JOIN hj_keys k ON a.Id = k.Id INTO CURSOR hj_out", "hj_out", warmups, iterations, ;
            { => VerifyResultCount(32) }, FALSE, { disabled => CheckOptimizerCounter("JoinHashIntersections") })
    FINALLY
        IF Used("hj_keys")
            USE IN hj_keys
        ENDIF
        USE IN hj_outer
        USE IN hj_inner
    END TRY
    RETURN

FUNCTION HashSpillBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR disk := RuntimeState.SqlOptimizeTemporaryDiskIndexes
    VAR memory := RuntimeState.SqlTemporaryIndexMemoryLimit
    CREATE CURSOR hs_input (Id I, Grp I)
    TRY
        FOR VAR i := 1 TO 4096
            INSERT INTO hs_input VALUES (i, i % 64)
        NEXT
        FOREACH VAR budget IN <INT>{0, 16777216, 524288, 65536}
            RuntimeState.SqlTemporaryIndexMemoryLimit := Math.Max(65536, budget)
            RuntimeState.SqlOptimizeTemporaryDiskIndexes := budget != 0
            Console.WriteLine(i"  Spill budget = {budget} (zero disables spilling)")
            LOCAL measure := { query, expected =>
                VAR before := SqlOptimizationBytes("TemporaryBytesWritten")
                VAR reads := SqlOptimizationBytes("TemporaryBytesRead")
                Console.WriteLine("  " + query)
                ReportBenchmark(query + " INTO CURSOR hs_out", "hs_out", warmups, iterations, { =>
                    IF RecCount() != expected .OR. _TALLY != expected
                        THROW InvalidOperationException{"Incorrect hash result"}
                    ENDIF
                }, FALSE)
                VAR bytes := SqlOptimizationBytes("TemporaryBytesWritten") - before
                VAR bytesRead := SqlOptimizationBytes("TemporaryBytesRead") - reads
                VAR resident := SqlOptimizationBytes("TemporaryPeakMemory")
                VAR scratch := SqlOptimizationBytes("TemporaryPeakDisk")
                Console.WriteLine(i"  Peak memory {resident}, disk {scratch}, bytes read {bytesRead}, written {bytes}")
            } AS Action<STRING,INT>
            measure("SELECT Id, COUNT(DISTINCT Grp) AS hits FROM hs_input GROUP BY Id", 4096)
            measure("SELECT Grp, COUNT(DISTINCT Id) AS hits FROM hs_input GROUP BY Grp", 64)
            measure("SELECT DISTINCT Id FROM hs_input", 4096)
            measure("SELECT a.Id FROM hs_input a JOIN hs_input b ON a.Id = b.Id", 4096)
            // Force the small groups and successive UNION sets through the shared budget.
            IF budget == 65536
                RuntimeState.SqlTemporaryIndexMemoryLimit := 4096
            ENDIF
            measure("SELECT Grp, SUM(Id) AS total FROM hs_input GROUP BY Grp ORDER BY total", 64)
            measure("SELECT DISTINCT Grp FROM hs_input UNION SELECT DISTINCT Grp FROM hs_input " + ;
                "UNION SELECT DISTINCT Grp FROM hs_input ORDER BY Grp", 64)
        NEXT
    FINALLY
        RuntimeState.SqlTemporaryIndexMemoryLimit := memory
        RuntimeState.SqlOptimizeTemporaryDiskIndexes := disk
        USE IN hs_input
    END TRY
    RETURN
