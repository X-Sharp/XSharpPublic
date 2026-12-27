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
INTERNAL ABSTRACT CLASS SqlTemporaryIndex
    INTERNAL INITONLY Source AS OBJECT
    INTERNAL INITONLY Records AS IList<LONG>
    INTERNAL INITONLY Keys AS STRING[]
    INTERNAL INITONLY Count AS INT
    PROTECT _descending AS LOGIC[]
    PRIVATE _selected AS LOGIC[]
    INTERNAL Bytes AS INT64

    INTERNAL CONSTRUCTOR(source AS OBJECT, records AS IList<LONG>, keys AS STRING[], count AS INT, descending AS LOGIC[])
        SELF:Source := source
        SELF:Records := records
        SELF:Keys := keys
        SELF:_descending := descending
        SELF:Count := count
        RETURN

    INTERNAL ABSTRACT METHOD SlotAt(ordinal AS INT) AS INT
    INTERNAL ABSTRACT METHOD TopWithTies(limit AS INT) AS INT
    INTERNAL ABSTRACT METHOD Boundary(column AS INT, val AS USUAL, after AS LOGIC, lo AS INT, hi AS INT) AS INT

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

    INTERNAL STATIC METHOD CompareValue(a AS USUAL, b AS USUAL, ordering := FALSE AS LOGIC) AS INT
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

    INTERNAL METHOD Collect(lo AS INT, hi AS INT, rows AS List<LONG>, ordered := FALSE AS LOGIC) AS VOID
        rows:Clear()
        IF !ordered .AND. hi - lo > (SELF:Count >> 3)
            // Preserve input order for broad spans without sorting a large result on every probe.
            SELF:_selected ??= LOGIC[]{SELF:Count}
            FOR VAR i := lo TO hi - 1
                SELF:_selected[SELF:SlotAt(i)] := TRUE
            NEXT
            FOR VAR slot := 1 TO SELF:_selected:Length
                IF SELF:_selected[slot]
                    rows:Add(slot)
                    SELF:_selected[slot] := FALSE
                ENDIF
            NEXT
        ELSE
            FOR VAR i := lo TO hi - 1
                rows:Add(SELF:SlotAt(i))
            NEXT
            IF !ordered
                rows:Sort()
            ENDIF
        ENDIF
        IF SELF:Records != NULL
            FOR VAR i := 0 TO rows:Count - 1
                rows[i] := SELF:Records[rows[i] - 1]
            NEXT
        ENDIF
        RETURN
END CLASS

INTERNAL SEALED CLASS SqlMemoryTemporaryIndex INHERIT SqlTemporaryIndex IMPLEMENTS IComparer<INT>
    PRIVATE Order AS INT[]
    PRIVATE _values AS USUAL[][]

    INTERNAL CONSTRUCTOR(source AS OBJECT, records AS IList<LONG>, keys AS STRING[], count AS INT, descending AS LOGIC[])
        SUPER(source, records, keys, count, descending)
        SELF:Order := INT[]{count}
        SELF:_values := USUAL[][]{keys:Length}
        FOR VAR i := 1 TO keys:Length
            SELF:_values[i] := USUAL[]{count}
        NEXT
        RETURN

    INTERNAL OVERRIDE METHOD SlotAt(ordinal AS INT) AS INT
        RETURN SELF:Order[ordinal]

    INTERNAL METHOD Build(plans AS IList<SqlExpressionPlan>, position AS Action<INT>, budget AS INT64) AS LOGIC
        LOCAL kinds := DWORD[]{plans:Count} AS DWORD[]
        VAR widths := INT[]{plans:Count}
        FOR VAR slot := 1 TO SELF:Count
            position(slot)
            SELF:Order[slot] := slot
            FOR VAR i := 1 TO plans:Count
                VAR val := plans[i - 1]:Value()
                SELF:_values[i][slot] := val
                IF SqlExpressionPlan.IsUnknown(val)
                    LOOP
                ENDIF
                VAR kind := UsualType(val)
                IF kinds[i] != 0 .AND. kinds[i] != kind
                    RETURN FALSE
                ENDIF
                IF val:IsString
                    VAR width := ((STRING)val):Length
                    // ANSI OFF prefix equality is not transitive across different lengths.
                    IF SELF:_descending == NULL .AND. kinds[i] != 0 .AND. widths[i] != width .AND. !RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                        RETURN FALSE
                    ENDIF
                    widths[i] := width
                    SELF:Bytes += 24 + 2 * width
                    IF SELF:Bytes > budget
                        RETURN FALSE
                    ENDIF
                ELSEIF val:IsNumeric
                    IF (kind == __UsualType.Float .AND. RuntimeState.FloatDelta != 0) .OR. ;
                       Double.IsNaN((REAL8)val) .OR. Double.IsInfinity((REAL8)val)
                        RETURN FALSE
                    ENDIF
                ELSEIF kind != __UsualType.Date .AND. kind != __UsualType.DateTime .AND. kind != __UsualType.Logic
                    RETURN FALSE
                ENDIF
                kinds[i] := kind
            NEXT
        NEXT
        System.Array.Sort<INT>(SELF:Order, SELF)
        RETURN TRUE

    PUBLIC METHOD Compare(a AS INT, b AS INT) AS INT
        VAR difference := SELF:CompareKeys(a, b)
        RETURN IIF(difference != 0, difference, a:CompareTo(b))

    PRIVATE METHOD CompareKeys(a AS INT, b AS INT) AS INT
        FOR VAR i := 1 TO SELF:_values:Length
            VAR column := SELF:_values[i]
            VAR cmp := CompareValue(column[a], column[b], SELF:_descending != NULL)
            IF cmp != 0
                RETURN IIF(SELF:_descending != NULL .AND. SELF:_descending[i], -cmp, cmp)
            ENDIF
        NEXT
        RETURN 0

    INTERNAL OVERRIDE METHOD TopWithTies(limit AS INT) AS INT
        DO WHILE limit < SELF:Count .AND. SELF:CompareKeys(SELF:Order[limit], SELF:Order[limit + 1]) == 0
            limit++
        ENDDO
        RETURN limit

    // Half-open interval. Successive columns may narrow a complete equality prefix.
    INTERNAL OVERRIDE METHOD Boundary(column AS INT, val AS USUAL, after AS LOGIC, lo AS INT, hi AS INT) AS INT
        VAR values := SELF:_values[column]
        DO WHILE lo < hi
            VAR mid := lo + ((hi - lo) >> 1)
            VAR cmp := CompareValue(values[SELF:Order[mid]], val)
            IF cmp < 0 .OR. (after .AND. cmp == 0)
                lo := mid + 1
            ELSE
                hi := mid
            ENDIF
        ENDDO
        RETURN lo

END CLASS

// Owned by an execution scope, never by reusable syntax or a work area.
INTERNAL SEALED CLASS SqlTemporaryIndexStore
    PRIVATE _storage := SqlTemporaryStorage.Current AS SqlTemporaryStorage
    PRIVATE _indexes := List<SqlTemporaryIndex>{} AS List<SqlTemporaryIndex>

    INTERNAL STATIC PROPERTY Enabled AS LOGIC GET RuntimeState.SqlOptimizeTemporaryIndexes .AND. ;
        RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()

    INTERNAL METHOD Acquire(source AS OBJECT, records AS IList<LONG>, count AS INT, keys AS STRING[], ;
        plans AS IList<SqlExpressionPlan>, position AS Action<INT>, probes AS LONG, descending := NULL AS LOGIC[]) AS SqlTemporaryIndex
        FOREACH VAR existing IN SELF:_indexes
            IF existing:Covers(source, records, keys, count, descending)
                Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryIndexReuses)
                RETURN existing
            ENDIF
        NEXT
        VAR bytes := (INT64)count * (12 + 40 * keys:Length)
        IF SELF:_storage == NULL .OR. count < 64 .OR. bytes > SELF:_storage:Memory .OR. (descending == NULL .AND. ;
           (probes < 16 .OR. (INT64)probes * count < 4096 .OR. probes < Math.Log(count, 2) * keys:Length))
            Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryIndexRejections)
            RETURN NULL
        ENDIF
        VAR index := SqlMemoryTemporaryIndex{source, records, keys, count, descending}{Bytes := bytes}
        IF !index:Build(plans, position, SELF:_storage:Memory)
            Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryIndexRejections)
            RETURN NULL
        ENDIF
        SELF:_storage:Memory -= index:Bytes
        SELF:_indexes:Add(index)
        Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryIndexBuilds)
        RETURN index
END CLASS
END NAMESPACE
