//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

// A zero count is an empty range. A negative count requires a scan.
INTERNAL STRUCTURE SqlCdxSpan
    INTERNAL First AS LONG
    INTERNAL Last AS LONG
    INTERNAL PROPERTY Count AS LONG GET IIF(SELF:Last == 0, 0, ;
        IIF(SELF:First > 0 .AND. SELF:Last >= SELF:First, SELF:Last - SELF:First + 1, -1))
END STRUCTURE

INTERNAL STRUCTURE SqlPointRuns
    INTERNAL Previous AS LONG
    INTERNAL Descending AS LOGIC
    INTERNAL Deferred AS LOGIC
    INTERNAL SpanCount AS INT
END STRUCTURE

// The caller owns the workarea and activates the covered order for the whole probe.
INTERNAL STATIC CLASS SqlCdxProbe
    INTERNAL CONST SmallCandidateLimit := 64 AS INT

    // CDX positions are one-based in physical key order, even for descending tags.
    // Zero denotes an empty range. A missing or inconsistent position requires a scan.
    PRIVATE STATIC METHOD RangePosition(rdd AS IRdd, bounds AS SqlRangeBounds, records AS LONG, ;
        descending AS LOGIC, lower AS LOGIC) AS LONG
        VAR endPosition := IIF(lower, 1, records)
        IF !IIF(lower, bounds:HasLower, bounds:HasUpper)
            RETURN endPosition
        ENDIF
        VAR fromTop := lower != descending
        VAR ordinal := bounds:RangeField:Ordinal
        SqlIndexHelper.PositionIndex(rdd, fromTop, descending, NULL)
        IF !rdd:BoF .AND. !rdd:EoF .AND. bounds:ContainsKey(USUAL{rdd:GetValue(ordinal)})
            RETURN endPosition
        ENDIF
        SqlIndexHelper.PositionIndex(rdd, fromTop, descending, bounds)
        IF rdd:BoF .OR. rdd:EoF .OR. !bounds:ContainsKey(USUAL{rdd:GetValue(ordinal)})
            RETURN 0
        ENDIF
        // Position walks preceding CDX leaves. Near the end, a very short range
        // is cheaper to collect directly. Otherwise use the position after the skip.
        VAR ahead := IIF(lower, Math.Min(64, records >> 10), 0)
        IF ahead > 0
            VAR start := rdd:RecNo
            SqlWorkarea.SkipChecked(rdd, IIF(descending, -ahead, ahead))
            IF rdd:BoF .OR. rdd:EoF .OR. (bounds:HasUpper .AND. !bounds:ContainsKey(USUAL{rdd:GetValue(ordinal)}))
                // CDX treats simultaneous BOF and EOF as an empty tag until repositioned by record number.
                IF rdd:BoF .AND. rdd:EoF
                    SqlWorkarea.GoToChecked(rdd, start)
                ENDIF
                RETURN -1
            ENDIF
        ENDIF
        RuntimeState.LastRddError := NULL
        VAR raw := rdd:OrderInfo(DBOI_POSITION, DbOrderInfo{})
        IF RuntimeState.LastRddError IS Exception VAR failure
            THROW failure
        ENDIF
        IF raw IS DWORD VAR position .AND. position > ahead .AND. position <= records .AND. ;
           (LONG)position - ahead != endPosition
            RETURN (LONG)position - ahead
        ENDIF
        RETURN -1

    INTERNAL STATIC METHOD IsDescendingOrder(rdd AS IRdd, order AS LONG) AS LOGIC
        RETURN (LOGIC)rdd:OrderInfo(DBOI_ISDESC, DbOrderInfo{}{Order := order})

    INTERNAL STATIC METHOD RangeSpan(rdd AS IRdd, bounds AS SqlRangeBounds, records AS LONG, descending AS LOGIC) AS SqlCdxSpan
        VAR first := RangePosition(rdd, bounds, records, descending, TRUE)
        VAR last := IIF(first > 0, RangePosition(rdd, bounds, records, descending, FALSE), first)
        RETURN SqlCdxSpan{}{First := first, Last := last}

    // Count sorted, disjoint intervals under one order. Never publish a partial count.
    INTERNAL STATIC METHOD RangeCount(rdd AS IRdd, intervals AS List<SqlRangeBounds>, records AS LONG) AS LONG
        VAR bounds := intervals[0]
        VAR total := 0
        VAR descending := IsDescendingOrder(rdd, bounds:OrderNumber)
        VAR previous := 0
        FOREACH VAR range IN intervals
            range:Compare := bounds:Compare
            VAR span := RangeSpan(rdd, range, records, descending)
            VAR matches := span:Count
            IF matches < 0 .OR. (matches > 0 .AND. span:First <= previous)
                RETURN -1
            ENDIF
            IF matches > 0
                total += matches
                previous := span:Last
            ENDIF
        NEXT
        RETURN total

    INTERNAL STATIC METHOD RangeBitmap(bounds AS SqlRangeBounds, records AS LONG, descending AS LOGIC, ;
        span AS SqlCdxSpan, resume AS LOGIC) AS RecordBitmap
        VAR matches := span:Count
        VAR bitmap := RecordBitmap{}{Length := records}
        IF matches == 0
            RETURN bitmap
        ENDIF
        VAR field := bounds:RangeField
        IF matches <= (records >> 1)
            // Only a validated upper-only range is still at its first key. Lower probes can look ahead.
            VAR upperPosition := IIF(!resume .AND. !bounds:HasLower .AND. matches > 0, span:Last, 0)
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            RETURN QueryOptimizer.CollectRangeBitmap(bitmap, descending, bounds:LowerValue, bounds:LowerInclusive, ;
                bounds:UpperValue, bounds:UpperInclusive, field:FieldTypeStr, field:Ordinal, TRUE, NULL, upperPosition)
        ENDIF
        // The two excluded tails are disjoint. Invert only after both scans succeed.
        IF (span:First > 1 .AND. QueryOptimizer.CollectRangeBitmap(bitmap, descending, NULL, FALSE, ;
                bounds:LowerValue, !bounds:LowerInclusive, field:FieldTypeStr, field:Ordinal, TRUE) == NULL) .OR. ;
           (span:Last < records .AND. QueryOptimizer.CollectRangeBitmap(bitmap, descending, ;
                bounds:UpperValue, !bounds:UpperInclusive, NULL, FALSE, field:FieldTypeStr, field:Ordinal, TRUE) == NULL)
            RETURN NULL
        ENDIF
        bitmap:Not()
        RETURN bitmap

    // Short runs are already in the bitmap. Collect only the remaining long runs,
    // or replace the bitmap with the complement of the gaps between sorted keys.
    INTERNAL STATIC METHOD FinishPointSet(bitmap AS RecordBitmap, keys AS List<OBJECT>, runs AS List<OBJECT>, ;
        field AS RddFieldInfo, descending AS LOGIC, matches AS LONG) AS LOGIC
        IF matches > (bitmap:Length >> 1)
            bitmap:Clear()
            IF matches < bitmap:Length
                LOCAL lower := NULL AS OBJECT
                FOR VAR i := 0 TO keys:Count
                    VAR upper := IIF(i < keys:Count, keys[i], NULL)
                    IF QueryOptimizer.CollectRangeBitmap(bitmap, descending, lower, FALSE, upper, FALSE, ;
                        field:FieldTypeStr, field:Ordinal, TRUE) == NULL
                        RETURN FALSE
                    ENDIF
                    lower := upper
                NEXT
            ENDIF
            bitmap:Not()
        ELSE
            FOREACH VAR key IN runs
                IF QueryOptimizer.CollectRangeBitmap(bitmap, descending, key, TRUE, key, TRUE, ;
                    field:FieldTypeStr, field:Ordinal, TRUE) == NULL
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        RETURN bitmap:CountMatches() == matches

    // Keys arrive in ascending SQL order. A long run needs verified, disjoint CDX positions.
    INTERNAL STATIC METHOD MeasurePointRun(rdd AS IRdd, bounds AS SqlRangeBounds, key AS OBJECT, records AS LONG, ;
        hits AS LONG, complete AS LOGIC, runs REF SqlPointRuns, stopOnRun := FALSE AS LOGIC) AS LONG
        IF !complete
            IF hits <= SmallCandidateLimit
                RETURN -1
            ENDIF
            bounds:HasLower := TRUE
            bounds:HasUpper := TRUE
            bounds:LowerInclusive := TRUE
            bounds:UpperInclusive := TRUE
            bounds:LowerValue := key
            bounds:UpperValue := key
            // The inclusive probe can stop just beyond a complete 65-entry run.
            IF bounds:ContainsKey(USUAL{rdd:GetValue(bounds:RangeField:Ordinal)})
                IF stopOnRun
                    runs:Deferred := TRUE
                    RETURN -1
                ENDIF
                IF runs:SpanCount == 0
                    runs:Descending := IsDescendingOrder(rdd, bounds:OrderNumber)
                ENDIF
                // CDX walks every duplicate to seek the last key. For integers, seek the
                // exclusive upper bound instead. At Int32.MaxValue the tag ends here.
                IF key IS INT VAR n .AND. bounds:RangeField:FieldType == DbFieldType.Integer .AND. n < Int32.MaxValue
                    bounds:UpperInclusive := FALSE
                    bounds:UpperValue := n + 1
                ENDIF
                VAR span := RangeSpan(rdd, bounds, records, runs:Descending)
                IF span:Count <= hits .OR. span:First <= runs:Previous
                    RETURN -1
                ENDIF
                runs:Previous := span:Last
                runs:SpanCount++
                RETURN span:Count
            ENDIF
        ENDIF
        IF hits > records - runs:Previous
            RETURN -1
        ENDIF
        runs:Previous += hits
        RETURN hits

    INTERNAL STATIC METHOD SeekPoint(bounds AS SqlRangeBounds, key AS OBJECT, collect AS Action<LONG>, ;
        used := 0 AS LONG) AS LOGIC
        System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
        RETURN SqlIndexHelper.TryCollectEqualitySeekRecNos(key, SmallCandidateLimit - used, collect, ;
            bounds:FieldName, bounds:RangeField:Ordinal)

    // All keys share one budget plus a lookahead entry.
    INTERNAL STATIC METHOD CollectPointRecords(rdd AS IRdd, term AS SqlSelectIndexTerm, rows AS List<LONG>) AS LOGIC
        VAR bounds := term:Bounds
        LOCAL collect := { rec => rows:Add(rec) } AS Action<LONG>
        TRY
            IF term:Keys == NULL
                VAR complete := SeekPoint(bounds, bounds:LowerValue, collect, rows:Count)
                // The inclusive walk advances past the extra match. A new key also ends the run.
                RETURN complete .OR. (rows:Count > SmallCandidateLimit .AND. ;
                    !bounds:ContainsKey(USUAL{rdd:GetValue(bounds:RangeField:Ordinal)}))
            ENDIF
            FOREACH VAR key IN term:Keys
                IF !SeekPoint(bounds, key, collect, rows:Count) .OR. rows:Count > SmallCandidateLimit
                    RETURN FALSE
                ENDIF
            NEXT
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.InListSeeks)
            RETURN TRUE
        CATCH failure AS Exception WHEN !SqlIndexHelper.IsFatalOrStorageException(failure)
            rows:Clear()
            RETURN FALSE
        END TRY
END CLASS

END NAMESPACE
