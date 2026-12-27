//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Threading
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

// Slots identify the original input sequence, including duplicate materialized rows.
INTERNAL SEALED CLASS SqlTemporaryIndex
    INTERNAL INITONLY Sorted AS SqlSortedIndex
    INTERNAL INITONLY Source AS OBJECT
    INTERNAL INITONLY Records AS IList<LONG>
    INTERNAL INITONLY Keys AS STRING[]
    PRIVATE INITONLY _descending AS LOGIC[]
    INTERNAL PROPERTY Count AS INT GET SELF:Sorted:Count
    INTERNAL PROPERTY MatchLimit AS INT GET SELF:Sorted:MatchLimit

    INTERNAL CONSTRUCTOR(source AS OBJECT, records AS IList<LONG>, keys AS STRING[], sorted AS SqlSortedIndex, descending AS LOGIC[])
        SELF:Source := source
        SELF:Records := records
        SELF:Keys := keys
        SELF:_descending := descending
        SELF:Sorted := sorted
        RETURN

    INTERNAL METHOD SlotAt(ordinal AS INT) AS INT
        RETURN SELF:Sorted:SlotAt(ordinal)

    INTERNAL METHOD TopWithTies(limit AS INT) AS INT
        RETURN SELF:Sorted:TopWithTies(limit)

    // Both point probes and BETWEEN use a half-open interval of sorted slots.
    INTERNAL METHOD Narrow(column AS INT, op AS XTokenType, lower AS USUAL, upper AS USUAL, lo REF INT, hi REF INT) AS VOID
        IF op != XTokenType.LT .AND. op != XTokenType.LTE
            lo := SELF:Sorted:Boundary(column, lower, op == XTokenType.GT, lo, hi)
        ENDIF
        IF op != XTokenType.GT .AND. op != XTokenType.GTE
            hi := SELF:Sorted:Boundary(column, upper, op != XTokenType.LT, lo, hi)
        ENDIF
        RETURN

    INTERNAL METHOD Covers(source AS OBJECT, records AS IList<LONG>, keys AS STRING[], count AS INT, descending AS LOGIC[]) AS LOGIC
        IF !Object.ReferenceEquals(source, SELF:Source) .OR. !Object.ReferenceEquals(records, SELF:Records) .OR. ;
           count != SELF:Count .OR. keys:Length > SELF:Keys:Length .OR. (descending == NULL) != (SELF:_descending == NULL)
            RETURN FALSE
        ENDIF
        FOR VAR i := 1 TO keys:Length
            IF !String.Equals(keys[i], SELF:Keys[i], StringComparison.Ordinal) .OR. ;
               (descending != NULL .AND. (descending:Length != SELF:_descending:Length .OR. descending[i] != SELF:_descending[i]))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    INTERNAL METHOD Collect(lo AS INT, hi AS INT, rows AS List<LONG>, ordered := FALSE AS LOGIC) AS VOID
        SELF:Sorted:Collect(lo, hi, rows, ordered)
        IF SELF:Records != NULL
            FOR VAR i := 0 TO rows:Count - 1
                rows[i] := SELF:Records[rows[i] - 1]
            NEXT
        ENDIF
        RETURN
END CLASS

// Owned by an execution scope, never by reusable syntax or a work area.
INTERNAL SEALED CLASS SqlTemporaryIndexStore
    PRIVATE _storage := SqlTemporaryStorage.Current AS SqlTemporaryStorage
    PRIVATE _indexes := List<SqlTemporaryIndex>{} AS List<SqlTemporaryIndex>

    INTERNAL STATIC PROPERTY Enabled AS LOGIC GET RuntimeState.SqlOptimizeTemporaryIndexes .AND. ;
        RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()

    PRIVATE STATIC METHOD CompareValue(a AS USUAL, b AS USUAL, ordering AS LOGIC) AS INT
        IF UsualType(a) == __UsualType.Long .AND. UsualType(b) == __UsualType.Long
            RETURN ((LONG)a):CompareTo((LONG)b)
        ENDIF
        IF ordering .OR. SqlExpressionPlan.IsUnknown(a) .OR. SqlExpressionPlan.IsUnknown(b)
            RETURN SqlSelectResultRowComparer.CompareKeyValues(a, b)
        ENDIF
        IF UsualType(a) == __UsualType.Logic .AND. UsualType(b) == __UsualType.Logic
            RETURN ((LOGIC)a):CompareTo((LOGIC)b)
        ENDIF
        IF SqlExpressionPlan.CompareValues(a, b, XTokenType.LT) == SqlTriState.True
            RETURN -1
        ENDIF
        RETURN IIF(SqlExpressionPlan.CompareValues(a, b, XTokenType.GT) == SqlTriState.True, 1, 0)

    // Return the variable key width, or reject an incompatible comparison.
    PRIVATE STATIC METHOD KeyReader(plans AS IList<SqlExpressionPlan>, position AS Action<INT>, ;
        descending AS LOGIC[]) AS Func<INT, USUAL[], INT64>
        VAR kinds := DWORD[]{plans:Count}
        VAR widths := INT[]{plans:Count}
        RETURN { slot, row =>
            position(slot)
            LOCAL extra := 0 AS INT64
            FOR VAR i := 1 TO plans:Count
                VAR val := plans[i - 1]:Value()
                row[i] := val
                IF SqlExpressionPlan.IsUnknown(val)
                    LOOP
                ENDIF
                VAR kind := UsualType(val)
                IF kinds[i] != 0 .AND. kinds[i] != kind
                    RETURN -1
                ENDIF
                IF val:IsString
                    VAR width := ((STRING)val):Length
                    // ANSI OFF prefix equality is not transitive across different lengths.
                    IF descending == NULL .AND. kinds[i] != 0 .AND. widths[i] != width .AND. !RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                        RETURN -1
                    ENDIF
                    widths[i] := width
                    extra += 24 + (INT64)2 * width
                ELSEIF val:IsNumeric
                    IF (kind == __UsualType.Float .AND. RuntimeState.FloatDelta != 0) .OR. ;
                       Double.IsNaN((REAL8)val) .OR. Double.IsInfinity((REAL8)val)
                        RETURN -1
                    ENDIF
                ELSEIF kind != __UsualType.Date .AND. kind != __UsualType.DateTime .AND. kind != __UsualType.Logic
                    RETURN -1
                ENDIF
                kinds[i] := kind
            NEXT
            RETURN extra
        }

    // Compare repeated scans against sorting and buffered merge passes. For
    // TOP the saving is the non-key projections avoided on discarded rows.
    PRIVATE METHOD CanSpill(count AS INT, rowBytes AS INT, width AS INT, probes AS LONG, ordering AS LOGIC) AS LOGIC
        IF !RuntimeState.SqlOptimizeTemporaryDiskIndexes
            RETURN FALSE
        ENDIF
        VAR bytes := (INT64)count * rowBytes
        IF SELF:_storage:Memory < 65536 .OR. SELF:_storage:Disk < (INT64)count * (4 + width) * 2
            Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskBudgetRejections)
            RETURN FALSE
        ENDIF
        VAR runs := Math.Max(1.0, (REAL8)bytes * 3 / SELF:_storage:Memory)
        VAR passes := 1 + Math.Ceiling(Math.Log(runs, 4))
        IF IIF(ordering, probes < 2 + passes, probes < Math.Max(32.0, Math.Log(count, 2) * width + 6 * passes))
            Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskCostRejections)
            RETURN FALSE
        ENDIF
        RETURN TRUE

    INTERNAL METHOD Acquire(source AS OBJECT, records AS IList<LONG>, count AS INT, keys AS STRING[], ;
        plans AS IList<SqlExpressionPlan>, position AS Action<INT>, probes AS LONG, descending := NULL AS LOGIC[]) AS SqlTemporaryIndex
        FOREACH VAR existing IN SELF:_indexes
            IF existing:Covers(source, records, keys, count, descending)
                Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryIndexReuses)
                IF existing:Sorted:IsDisk
                    Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskReuses)
                ENDIF
                RETURN existing
            ENDIF
        NEXT
        VAR rowBytes := 12 + 40 * keys:Length
        IF SELF:_storage == NULL .OR. count < 64 .OR. (descending == NULL .AND. ;
           (probes < 16 .OR. (INT64)probes * count < 4096 .OR. probes < Math.Log(count, 2) * keys:Length))
            Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryIndexRejections)
            RETURN NULL
        ENDIF
        VAR memory := SELF:_storage:Memory
        VAR disk := SELF:CanSpill(count, rowBytes, keys:Length, probes, descending != NULL)
        VAR workspace := IIF(disk, Math.Min((INT64)262144, memory / 3), (INT64)0)
        VAR budget := memory - workspace
        VAR capacity := count
        IF (INT64)count * rowBytes > budget
            IF (INT64)count * rowBytes <= memory
                disk := FALSE
                workspace := 0
                budget := memory
            ELSEIF !disk .OR. budget < 2 * rowBytes
                Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryIndexRejections)
                RETURN NULL
            ELSE
                capacity := (INT)(budget / (2 * rowBytes))
            ENDIF
        ENDIF
        VAR owner := SqlTemporaryResource{SELF:_storage}
        LOCAL index := NULL AS SqlTemporaryIndex
        TRY
            VAR fixedBytes := (INT64)capacity * rowBytes
            IF !owner:Reserve(fixedBytes + workspace)
                RETURN NULL
            ENDIF
            VAR rules := SqlSortKeys{keys:Length, descending, { a, b, ordered => CompareValue(a, b, ordered) }}
            USING VAR sorter := IIF(disk, SqlExternalSorter{owner, rules, workspace}, NULL)
            VAR buffer := SqlMemorySortedIndex{rules, capacity}{Bytes := fixedBytes, Resource := owner}
            VAR sorted := buffer:Build(KeyReader(plans, position, descending), count, budget, sorter)
            IF sorted == NULL .OR. !owner:Resize(sorted:Bytes)
                RETURN NULL
            ENDIF
            sorted:Resource := owner
            VAR built := SqlTemporaryIndex{source, records, keys, sorted, descending}
            SELF:_indexes:Add(built)
            index := built
        FINALLY
            IF index == NULL
                owner:Dispose()
                Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryIndexRejections)
            ENDIF
        END TRY
        Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryIndexBuilds)
        RETURN index
END CLASS
END NAMESPACE
