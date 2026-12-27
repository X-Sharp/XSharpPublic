//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Threading
USING XSharp.Internal

BEGIN NAMESPACE XSharp.Data.Sql

// Bounds belong to the consumer. Different probes can share the immutable index.
INTERNAL SEALED CLASS SqlTemporaryLookup IMPLEMENTS ISqlCandidateLookup, ISqlCandidateSource
    PRIVATE INITONLY _materialized AS LOGIC
    PRIVATE INITONLY _index AS SqlTemporaryIndex
    PRIVATE INITONLY _bounds AS List<SqlTemporaryBound>
    PRIVATE INITONLY _matches := List<LONG>{} AS List<LONG>

    INTERNAL CONSTRUCTOR(index AS SqlTemporaryIndex, bounds AS List<SqlTemporaryBound>)
        SELF:_index := index
        SELF:_materialized := index:Source IS SqlTupleRows
        SELF:_bounds := bounds
        RETURN

    PUBLIC METHOD ScanCount() AS INT
        RETURN SELF:_index:Count

    PUBLIC METHOD ScanAt(position AS INT) AS LONG
        IF SELF:_materialized
            RETURN position
        ENDIF
        VAR records := SELF:_index:Records
        RETURN IIF(records == NULL, position + 1, records[position])

    PUBLIC METHOD TryFindMatches(matches OUT IReadOnlyList<LONG>) AS LOGIC
        SqlOptimizationDiagnostics.RecordProbe()
        VAR lo := 1
        VAR hi := SELF:_index:Count + 1
        FOREACH VAR bound IN SELF:_bounds
            VAR val := bound:Outer:Value()
            IF SqlExpressionPlan.IsUnknown(val)
                hi := lo
                EXIT
            ENDIF
            SELF:_index:Narrow(bound:Column, bound:Op, val, val, REF lo, REF hi)
            IF hi == lo .OR. (bound:Equal .AND. val:IsString .AND. !RuntimeState.GetValue<LOGIC>(Set.SqlAnsi))
                // A shorter text probe can cover several distinct prefixes. A subsequent
                // key component is sorted only within each individual prefix.
                EXIT
            ENDIF
        NEXT
        IF hi - lo > SELF:_index:MatchLimit
            // The caller can scan the original input and recheck the full predicate.
            Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryBroadProbes)
            matches := NULL
            RETURN FALSE
        ENDIF
        SELF:_index:Collect(lo, hi, SELF:_matches)
        IF SELF:_materialized
            FOR VAR i := 0 TO SELF:_matches:Count - 1
                SELF:_matches[i] -= 1
            NEXT
        ENDIF
        matches := SELF:_matches
        RETURN TRUE
END CLASS

END NAMESPACE
