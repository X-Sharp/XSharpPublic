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

    // A sorted slot numbers the input sequence, which may be a filtered list of records.
    INTERNAL METHOD AcquireRecords(rdd AS IRdd, records AS IList<LONG>, keys AS STRING[], ;
        plans AS IList<SqlExpressionPlan>, probes AS LONG, descending := NULL AS LOGIC[]) AS SqlTemporaryIndex
        LOCAL index := NULL AS SqlTemporaryIndex
        SqlWorkarea.RunIndexProbe(rdd, { =>
            VAR count := records?:Count ?? (LONG)rdd:RecCount
            index := SELF:Acquire(rdd, records, count, keys, plans, ;
                { slot => SqlWorkarea.GoToChecked(rdd, (DWORD)IIF(records == NULL, slot, records[slot - 1])) }, probes, descending)
            RETURN index != NULL
        })
        RETURN index

    INTERNAL METHOD AcquireTuples(rows AS SqlTupleRows, keys AS STRING[], plans AS IList<SqlExpressionPlan>, ;
        position AS Action<INT>, probes AS LONG) AS SqlTemporaryIndex
        RETURN SELF:Acquire(rows, NULL, rows:Count, keys, plans, position, probes, NULL)

    PRIVATE METHOD Acquire(source AS OBJECT, records AS IList<LONG>, count AS INT, keys AS STRING[], ;
        plans AS IList<SqlExpressionPlan>, position AS Action<INT>, probes AS LONG, descending AS LOGIC[]) AS SqlTemporaryIndex
        FOREACH VAR existing IN SELF:_indexes
            IF existing:Covers(source, records, keys, count, descending)
                SqlOptimizationDiagnostics.RecordReuse(existing:Sorted:IsDisk)
                RETURN existing
            ENDIF
        NEXT
        IF !SqlTemporaryIndexPlan.TryPlan(SELF:_storage, count, keys:Length, probes, descending != NULL, OUT VAR plan)
            Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryIndexRejections)
            RETURN NULL
        ENDIF
        VAR owner := SqlTemporaryResource{SELF:_storage}
        LOCAL index := NULL AS SqlTemporaryIndex
        TRY
            IF !owner:Reserve(plan:FixedBytes + plan:Workspace)
                RETURN NULL
            ENDIF
            VAR rules := SqlSortKeys{keys:Length, descending, { a, b, ordered => CompareValue(a, b, ordered) }}
            USING VAR sorter := IIF(plan:Disk, SqlExternalSorter{owner, rules, plan:Workspace}, NULL)
            VAR buffer := SqlMemorySortedIndex{rules, plan:Capacity}{Bytes := plan:FixedBytes, Resource := owner}
            VAR sorted := buffer:Build(KeyReader(plans, position, descending), count, plan:Budget, sorter)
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
