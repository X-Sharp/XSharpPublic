//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

// Buckets preserve incoming order. Flat joins store physical record numbers
// and grouped joins store zero-based positions in the right subtree.
INTERNAL CLASS SqlHashLookup IMPLEMENTS ISqlCandidateLookup, ISqlCountLookup, ISqlKeySource, IDisposable
    PRIVATE INITONLY _outerKeyPlans AS List<SqlExpressionPlan>
    PRIVATE INITONLY _index AS SqlHashIndex
    PRIVATE INITONLY _countOnly AS LOGIC
    INTERNAL FirstOnly AS LOGIC
    INTERNAL TargetRecord AS Func<LONG>
    PRIVATE _key AS USUAL[]
    PUBLIC PROPERTY SingleKey AS SqlEqualityKeyFieldPair AUTO
    PUBLIC PROPERTY CanIntersect AS LOGIC GET SELF:_index:CanIntersect
    PUBLIC PROPERTY CanEnumerate AS LOGIC GET SELF:_index:CanEnumerate
    PUBLIC PROPERTY KeyCount AS INT GET SELF:_index:Count

    PUBLIC METHOD TryGetKeys(keys OUT IEnumerable<USUAL[]>) AS LOGIC
        RETURN SELF:_index:TryGetKeys(OUT keys)

    INTERNAL CONSTRUCTOR(outerKeyPlans AS List<SqlExpressionPlan>, countOnly := FALSE AS LOGIC)
        SELF:_index := SqlHashIndex{NULL, TRUE}
        SELF:_outerKeyPlans := outerKeyPlans
        SELF:_countOnly := countOnly
        SELF:_key := USUAL[]{outerKeyPlans?:Count ?? 1}
        RETURN

    PRIVATE METHOD ReadKey(plans AS List<SqlExpressionPlan>) AS LOGIC
        FOR LOCAL i := 1 AS INT TO plans:Count
            VAR value := plans[i - 1]:Value()
            IF value:IsNull
                RETURN FALSE
            ENDIF
            SELF:_key[i] := value
        NEXT
        RETURN TRUE

    PRIVATE METHOD GetBucket(append := TRUE AS LOGIC) AS SqlHashEntry
        VAR bucket := SELF:_index:GetOrAdd(SELF:_key, OUT VAR added, append .AND. !SELF:_countOnly .AND. !SELF:FirstOnly)
        IF added
            SELF:_key := USUAL[]{SELF:_key:Length}
        ENDIF
        RETURN bucket

    PUBLIC METHOD Dispose() AS VOID
        SELF:_index:Discard()
        RETURN

    INTERNAL METHOD Discard() AS VOID
        SELF:Dispose()
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashFallbacks)
        RETURN

    PRIVATE METHOD ReadProbeKey() AS LOGIC
        IF SELF:_outerKeyPlans != NULL
            RETURN SELF:ReadKey(SELF:_outerKeyPlans)
        ENDIF
        SELF:_key[1] := SELF:TargetRecord()
        RETURN TRUE

    PUBLIC METHOD FindCount() AS SqlMatchCount
        RETURN IIF(SELF:ReadProbeKey(), SELF:_index:Find(SELF:_key), NULL)

    INTERNAL METHOD CollectLeftKeys(rdd AS IRdd, getRecords AS Func<IList<LONG>>) AS LOGIC
        TRY
            VAR records := getRecords?:Invoke()
            IF records != NULL
                FOREACH VAR rec IN records
                    SqlWorkarea.GoToChecked(rdd, (DWORD)rec)
                    SELF:AddLeftKey()
                NEXT
            ELSE
                SqlWorkarea.GoTopChecked(rdd)
                DO WHILE !rdd:EoF
                    SELF:AddLeftKey()
                    SqlWorkarea.SkipChecked(rdd, 1)
                ENDDO
            ENDIF
        CATCH AS SqlSpillException
            SELF:Discard()
            RETURN FALSE
        CATCH failure AS Exception WHEN !SqlErrors.IsFatalOrStorageException(failure)
            RETURN FALSE
        END TRY
        RETURN TRUE

    PRIVATE METHOD AddLeftKey() AS VOID
        IF SELF:ReadKey(SELF:_outerKeyPlans)
            SELF:GetBucket()
        ENDIF
        RETURN

    INTERNAL METHOD AddRecord(rdd AS IRdd, recordNumber AS LONG, positions AS INT[], leftBuilt AS LOGIC) AS VOID
        FOR LOCAL i := 1 AS INT TO positions:Length
            SELF:_key[i] := SqlValue.FromField(rdd:GetValue(positions[i]))
            IF SELF:_key[i]:IsNull
                RETURN
            ENDIF
        NEXT
        VAR bucket := IIF(leftBuilt, SELF:_index:Find(SELF:_key, !SELF:_countOnly .AND. !SELF:FirstOnly), SELF:GetBucket())
        IF bucket != NULL .AND. (!SELF:FirstOnly .OR. bucket:Matches == 0)
            bucket:Append(recordNumber, SELF:_countOnly)
        ENDIF
        RETURN

    // A skipped key or duplicate is a successful insertion decision. A spill
    // failure invalidates the lookup and the caller must retain the current row.
    INTERNAL METHOD TryAddTuple(rowIndex AS INT, plans AS List<SqlExpressionPlan>, firstOnly AS LOGIC, ;
        keep OUT LOGIC, targetRecord := 0 AS LONG) AS LOGIC
        TRY
            keep := FALSE
            IF plans == NULL
                SELF:_key[1] := targetRecord
            ELSEIF !SELF:ReadKey(plans)
                RETURN TRUE
            ENDIF
            VAR bucket := SELF:GetBucket(!firstOnly)
            IF !firstOnly .OR. bucket:Matches == 0
                bucket:Append(rowIndex, FALSE)
                keep := TRUE
            ENDIF
            RETURN TRUE
        CATCH AS SqlSpillException
            SELF:Discard()
            keep := TRUE
            RETURN FALSE
        END TRY

    PUBLIC METHOD TryFindMatches(matches OUT IReadOnlyList<LONG>) AS LOGIC
        matches := SELF:_index:FindMatches(IIF(SELF:ReadProbeKey(), SELF:_key, NULL))
        RETURN TRUE

    PUBLIC METHOD TryIntersectKeys(later AS ISqlKeySource) AS LOGIC
        IF !(later IS SqlHashLookup VAR hash) .OR. !SELF:_index:TryIntersectKeys(hash:_index)
            RETURN FALSE
        ENDIF
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinHashIntersections)
        RETURN TRUE
END CLASS

END NAMESPACE
