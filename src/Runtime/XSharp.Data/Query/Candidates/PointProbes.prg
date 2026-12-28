//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Sql
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL PARTIAL STATIC CLASS SqlBitmapAccess
    // A long literal list can cost more to seek than to test once per remaining record.
    PRIVATE STATIC METHOD ScanPointSet(rdd AS IRdd, term AS SqlSelectIndexTerm, records AS LONG, ;
        candidates AS RecordBitmap) AS RecordBitmap
        VAR bitmap := candidates?:Clone() ?? RecordBitmap{}{Length := records}
        IF !SqlWorkarea.RunIndexProbe(rdd, { =>
            IF candidates != NULL
                FilterCandidates(rdd, term, bitmap)
                RETURN TRUE
            ENDIF
            VAR ordinal := term:Bounds:RangeField:Ordinal
            SqlWorkarea.GoTopChecked(rdd)
            FOR VAR rec := 1 TO records
                IF rdd:EoF
                    RETURN FALSE
                ENDIF
                IF term:Matches(rdd:GetValue(ordinal))
                    bitmap:SetMatchState(rec, RecordBitmap.RecordMatchState.Match)
                ENDIF
                SqlWorkarea.SkipChecked(rdd, 1)
            NEXT
            RETURN TRUE
        }) .OR. rdd:RecCount != records
            RETURN NULL
        ENDIF
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.PointScanPlans)
        RETURN bitmap

    // Count-only probes need at most the first few record numbers for a sparse bitmap.
    PRIVATE STATIC METHOD PointResult(records AS LONG, rows AS List<LONG>, matches AS LONG, ;
        allowCount AS LOGIC, directCount OUT LONG) AS RecordBitmap
        directCount := -1
        IF allowCount .AND. matches > SmallCandidateLimit
            directCount := matches
            RETURN NULL
        ENDIF
        VAR bitmap := RecordBitmap{}{Length := records}
        FOREACH VAR rec IN rows
            bitmap:SetMatchState(rec, RecordBitmap.RecordMatchState.Match)
        NEXT
        RETURN bitmap

    INTERNAL STATIC METHOD PointSetBitmap(rdd AS IRdd, term AS SqlSelectIndexTerm, records AS LONG, ;
        allowCount AS LOGIC, directCount OUT LONG, candidates AS RecordBitmap, capped OUT LOGIC, ;
        stopOnRun := FALSE AS LOGIC) AS RecordBitmap
        directCount := -1
        capped := FALSE
        VAR remaining := candidates?:CountMatches() ?? records
        VAR scan := FALSE
        IF (INT64)term:Keys:Count * 4 >= remaining
            RETURN ScanPointSet(rdd, term, records, candidates)
        ENDIF
        VAR bounds := term:Bounds
        VAR keys := List<OBJECT>{term:Keys}
        keys:Sort()
        VAR rows := IIF(allowCount, List<LONG>{}, NULL)
        VAR bitmap := IIF(!allowCount, RecordBitmap{}{Length := records}, NULL)
        VAR hits := 0
        LOCAL collect := { rec =>
            hits++
            IF bitmap != NULL
                bitmap:SetMatchState(rec, RecordBitmap.RecordMatchState.Match)
            ELSEIF rows:Count < SmallCandidateLimit
                rows:Add(rec)
            ENDIF
        } AS Action<LONG>
        VAR runs := SqlPointRuns{}
        VAR matches := 0
        VAR success := SqlWorkarea.RunIndexProbe(rdd, { =>
            TRY
                LOCAL longKeys := NULL AS List<OBJECT>
                FOREACH VAR key IN keys
                    hits := 0
                    VAR complete := SqlCdxProbe.SeekPoint(bounds, key, collect)
                    VAR count := SqlCdxProbe.MeasurePointRun(rdd, bounds, key, records, hits, complete, REF runs, stopOnRun)
                    IF count < 0
                        RETURN FALSE
                    ENDIF
                    IF bitmap != NULL .AND. count > hits
                        longKeys ??= List<OBJECT>{}
                        longKeys:Add(key)
                    ENDIF
                    matches += count
                NEXT
                IF longKeys == NULL
                    RETURN TRUE
                ENDIF
                IF candidates != NULL .AND. Math.Min(matches, records - matches) >= remaining
                    scan := TRUE
                    RETURN TRUE
                ENDIF
                RETURN SqlCdxProbe.FinishPointSet(bitmap, keys, longKeys, bounds:RangeField, runs:Descending, matches)
            CATCH failure AS Exception WHEN !SqlErrors.IsFatalOrStorageException(failure)
                RETURN FALSE
            END TRY
        }, bounds:OrderNumber)
        capped := runs:Deferred .AND. rdd:RecCount == records
        IF !success .OR. rdd:RecCount != records
            RETURN NULL
        ENDIF
        IF scan
            RETURN ScanPointSet(rdd, term, records, candidates)
        ENDIF
        System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.InListSeeks)
        IF allowCount
            RETURN PointResult(records, rows, matches, allowCount, OUT directCount)
        ENDIF
        IF runs:SpanCount > 0 .AND. matches > (records >> 1)
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.BroadRangePlans)
        ENDIF
        RETURN bitmap

    // Keep an incomplete duplicate run out of the candidate bitmap. All speculative IN keys share one budget.
    INTERNAL STATIC METHOD PointBitmap(rdd AS IRdd, term AS SqlSelectIndexTerm, records AS LONG, ;
        bounded AS LOGIC, capped OUT LOGIC, allowCount AS LOGIC, directCount OUT LONG, ;
        adaptive := FALSE AS LOGIC, candidates := NULL AS RecordBitmap) AS RecordBitmap
        directCount := -1
        VAR bounds := term:Bounds
        capped := FALSE
        IF bounds:OrderNumber == 0 .AND. !SqlSelectIndexTerms.BindSelectRange(bounds)
            RETURN NULL
        ENDIF
        IF adaptive .AND. term:Keys != NULL
            RETURN PointSetBitmap(rdd, term, records, allowCount, OUT directCount, candidates, OUT capped)
        ENDIF
        IF !bounded .AND. term:Keys == NULL
            RETURN RangeBitmap(rdd, bounds, records, FALSE, OUT directCount, term)
        ENDIF
        IF bounded .AND. term:Keys != NULL .AND. term:Keys:Count > SmallCandidateLimit
            capped := TRUE
            RETURN NULL
        ENDIF
        VAR rows := List<LONG>{}
        VAR success := CollectPointRecords(rdd, term, rows)
        IF rdd:RecCount != records
            RETURN NULL
        ENDIF
        IF !success
            capped := rows:Count > SmallCandidateLimit
            IF capped .AND. adaptive
                RETURN RangeBitmap(rdd, bounds, records, allowCount, OUT directCount, term)
            ENDIF
            RETURN NULL
        ENDIF
        RETURN PointResult(records, rows, rows:Count, allowCount, OUT directCount)

    INTERNAL STATIC METHOD CollectPointRecords(rdd AS IRdd, term AS SqlSelectIndexTerm, rows AS List<LONG>) AS LOGIC
        RETURN SqlWorkarea.RunIndexProbe(rdd, { => SqlCdxProbe.CollectPointRecords(rdd, term, rows) }, term:Bounds:OrderNumber)
END CLASS

END NAMESPACE
