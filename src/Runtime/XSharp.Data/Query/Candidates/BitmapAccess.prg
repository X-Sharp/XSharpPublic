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

INTERNAL STATIC CLASS SqlBitmapAccess
    INTERNAL STATIC METHOD SingleTableCandidates(candidate AS SqlExpressionContext, predicate AS SqlExpressionPlan, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, records AS LONG, table := NULL AS STRING) AS RecordBitmap
        IF candidate == NULL
            RETURN NULL
        ENDIF
        RETURN IIF(predicate != NULL, AdaptiveCandidates(candidate, predicate, aliases, rdd, records), NULL) ?? ;
            QueryOptimizer.OptimizeQuery(candidate, records, aliases, TRUE, table)

    INTERNAL STATIC METHOD AdaptiveCandidates(query AS SqlExpressionContext, predicate AS SqlExpressionPlan, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, records AS LONG, ;
        sourceTerms := NULL AS IList<SqlExpressionContext>) AS RecordBitmap
        IF rdd == NULL .OR. !SupportsCdxProbes(rdd, records) .OR. SetDeleted() .OR. !SqlSourceStability.IsStableFieldSource(rdd) .OR. ;
           SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_NUMBER) != 0
            RETURN NULL
        ENDIF
        VAR terms := QueryOptimizer.SelectTerms(query, predicate, aliases, rdd, OUT VAR rangeCount, sourceTerms)
        IF !BindCandidateTerms(terms)
            RETURN NULL
        ENDIF
        IF terms:Count == 1
            VAR term := terms[0]:Probe
            IF term:IsPoint
                RETURN PointBitmap(rdd, term, records, TRUE, OUT VAR _, FALSE, OUT VAR _, TRUE)
            ENDIF
            RETURN RangeBitmap(rdd, term:Bounds, records, FALSE, OUT VAR _)
        ENDIF
        RETURN CompoundBitmap(rdd, records, terms, rangeCount, OUT VAR _, OUT VAR _, TRUE)

    // Consumers that need the full candidate set must be able to finish every term.
    INTERNAL STATIC METHOD BindCandidateTerms(terms AS List<SqlSelectIndexSlot>) AS LOGIC
        IF terms == NULL .OR. terms:Count == 0
            RETURN FALSE
        ENDIF
        FOREACH VAR slot IN terms
            VAR term := slot:Probe
            IF term:Intervals != NULL .OR. (term:Bounds:OrderNumber == 0 .AND. !QueryOptimizer.BindSelectRange(term:Bounds))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    INTERNAL STATIC METHOD IndexedRangeCount(rdd AS IRdd, intervals AS List<SqlRangeBounds>, records AS LONG) AS LONG
        VAR total := -1
        IF !SqlWorkarea.RunIndexProbe(rdd, { =>
            total := SqlCdxProbe.RangeCount(rdd, intervals, records)
            RETURN total >= 0
        }, intervals[0]:OrderNumber) .OR. rdd:RecCount != records
            RETURN -1
        ENDIF
        RETURN total

    PRIVATE CONST SmallCandidateLimit := SqlCdxProbe.SmallCandidateLimit AS INT

    // A nonnegative directCount is a completed count, including zero.
    // A deferred range only records its span for the next candidate pass.
    INTERNAL STATIC METHOD RangeBitmap(rdd AS IRdd, bounds AS SqlRangeBounds, records AS LONG, ;
        allowCount AS LOGIC, directCount OUT LONG, pending := NULL AS SqlSelectIndexTerm) AS RecordBitmap
        directCount := -1
        LOCAL bitmap := NULL AS RecordBitmap
        VAR matches := -1
        IF !SqlWorkarea.RunIndexProbe(rdd, { =>
            VAR descending := SqlCdxProbe.IsDescendingOrder(rdd, bounds:OrderNumber)
            VAR resume := pending != NULL .AND. pending:Span:First > 0
            VAR span := IIF(resume, pending:Span, SqlCdxProbe.RangeSpan(rdd, bounds, records, descending))
            matches := span:Count
            // A deferred equality has already seen another match beyond the probe limit and its extra entry.
            IF pending != NULL .AND. pending:IsPoint
                IF matches <= SmallCandidateLimit + 1
                    RETURN FALSE
                ENDIF
            ELSEIF pending != NULL .AND. !resume .AND. matches > SmallCandidateLimit .AND. records - matches > SmallCandidateLimit
                // Try another range first only if both the matches and their complement are costly.
                pending:Span := span
                matches := -1
                RETURN TRUE
            ENDIF
            IF matches >= 0 .AND. allowCount
                RETURN TRUE
            ENDIF
            bitmap := SqlCdxProbe.RangeBitmap(bounds, records, descending, span, resume)
            RETURN bitmap != NULL
        }, bounds:OrderNumber) .OR. rdd:RecCount != records
            RETURN NULL
        ENDIF
        IF bitmap == NULL .AND. allowCount
            directCount := matches
        ELSEIF bitmap != NULL .AND. matches > (records >> 1)
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.BroadRangePlans)
        ENDIF
        RETURN bitmap

    PRIVATE STATIC METHOD SmallCandidateSet(bitmap AS RecordBitmap) AS LOGIC
        VAR rec := bitmap:NextMatch(1)
        FOR VAR i := 1 TO SmallCandidateLimit
            IF rec == 0 .OR. rec == bitmap:Length
                RETURN TRUE
            ENDIF
            rec := bitmap:NextMatch(rec + 1)
        NEXT
        RETURN rec == 0

    PRIVATE STATIC METHOD TermRangeBitmap(rdd AS IRdd, term AS SqlSelectIndexTerm, records AS LONG, ;
        usePositions AS LOGIC) AS RecordBitmap
        VAR bitmap := RangeBitmap(rdd, term:Bounds, records, FALSE, OUT VAR _, IIF(usePositions, term, NULL))
        VAR ranges := term:Intervals
        IF ranges == NULL .OR. bitmap == NULL
            RETURN bitmap
        ENDIF
        FOR VAR i := 1 TO ranges:Count - 1
            VAR bounds := ranges[i]
            bounds:OrderNumber := term:Bounds:OrderNumber
            bounds:Compare := term:Bounds:Compare
            VAR part := RangeBitmap(rdd, bounds, records, FALSE, OUT VAR _)
            IF part == NULL
                RETURN NULL
            ENDIF
            bitmap:Or(part)
        NEXT
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.MergedRangePlans)
        RETURN bitmap

    PRIVATE STATIC METHOD SortDeferredRanges(ranges AS List<SqlSelectIndexTerm>, records AS LONG) AS VOID
        // A broad range scans its excluded tails. For equal work prefer the smaller result.
        ranges:Sort({ left, right =>
            VAR a := left:Span:Count
            VAR b := right:Span:Count
            VAR cost := Math.Min(a, records - a):CompareTo(Math.Min(b, records - b))
            IF cost != 0
                RETURN cost
            ENDIF
            RETURN IIF(a != b, a:CompareTo(b), left:Bounds:RangeField:Ordinal:CompareTo(right:Bounds:RangeField:Ordinal))
        })
        RETURN

    PRIVATE STATIC METHOD FilterCandidates(rdd AS IRdd, term AS SqlSelectIndexTerm, bitmap AS RecordBitmap) AS VOID
        VAR field := term:Bounds:RangeField:Ordinal
        VAR rec := bitmap:NextMatch(1)
        DO WHILE rec > 0
            SqlWorkarea.GoToChecked(rdd, (DWORD)rec)
            IF !QueryOptimizer.MatchesSelectTerm(term, rdd:GetValue(field))
                bitmap:SetMatchState(rec, RecordBitmap.RecordMatchState.NoMatch)
            ENDIF
            rec := bitmap:NextMatch(rec + 1)
        ENDDO
        RETURN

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
                IF QueryOptimizer.MatchesSelectTerm(term, rdd:GetValue(ordinal))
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
            CATCH failure AS Exception WHEN !SqlIndexHelper.IsFatalOrStorageException(failure)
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
        IF bounds:OrderNumber == 0 .AND. !QueryOptimizer.BindSelectRange(bounds)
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

    INTERNAL STATIC METHOD CompoundBitmap(rdd AS IRdd, records AS LONG, ;
        terms AS List<SqlSelectIndexSlot>, rangeCount AS INT, complete OUT LOGIC, coverage OUT SqlPredicateCoverage, ;
        requireComplete := FALSE AS LOGIC, pointsCapped := FALSE AS LOGIC) AS RecordBitmap
        complete := TRUE
        coverage := SqlPredicateCoverage{}
        LOCAL result := NULL AS RecordBitmap
        LOCAL pending := NULL AS SqlSelectIndexTerm
        LOCAL deferred := NULL AS List<SqlSelectIndexTerm>
        LOCAL points := NULL AS List<SqlSelectIndexSlot>
        VAR nextDeferred := 0
        VAR checkSize := FALSE
        // Try short point lookups, bounded and open-ended ranges, then any deferred points.
        FOR VAR priority := 0 TO 3
            VAR pass := IIF(priority == 3, points, terms)
            IF pass == NULL
                EXIT
            ENDIF
            VAR i := 0
            DO WHILE i < pass:Count .OR. (pending != NULL .AND. priority == 2)
                // Resume a single range after the next intersection. A batch waits for all probes.
                VAR term := pending
                VAR resume := pending != NULL .AND. (i == pass:Count .OR. (checkSize .AND. deferred == NULL))
                IF !resume
                    term := pass[i]:Probe
                    i++
                    IF priority != 3 .AND. (term:Probed .OR. term:Priority != priority)
                        LOOP
                    ENDIF
                    term:Probed := TRUE
                ENDIF
                IF checkSize .AND. SmallCandidateSet(result)
                    IF requireComplete
                        RETURN FilterRemainingTerms(rdd, terms, result)
                    ENDIF
                    complete := FALSE
                    EXIT
                ENDIF
                checkSize := FALSE
                LOCAL bitmap AS RecordBitmap
                IF term:IsPoint
                    VAR capped := pointsCapped .AND. priority == 0
                    bitmap := IIF(capped, NULL, PointBitmap(rdd, term, records, priority == 0, OUT capped, ;
                        FALSE, OUT VAR _, priority == 3, result))
                    IF bitmap == NULL
                        IF capped
                            points ??= List<SqlSelectIndexSlot>{}
                            points:Add(pass[i - 1])
                        ELSEIF requireComplete
                            RETURN NULL
                        ENDIF
                        LOOP
                    ENDIF
                ELSE
                    IF resume
                        IF deferred != NULL
                            IF nextDeferred == 0
                                SortDeferredRanges(deferred, records)
                            ENDIF
                            term := deferred[nextDeferred]
                            nextDeferred++
                        ENDIF
                        IF deferred == NULL .OR. nextDeferred == deferred:Count
                            pending := NULL
                        ENDIF
                    ELSE
                        IF term:Intervals == NULL
                            rangeCount--
                        ENDIF
                        IF term:Bounds:OrderNumber == 0 .AND. !QueryOptimizer.BindSelectRange(term:Bounds)
                            LOOP
                        ENDIF
                    ENDIF
                    VAR defer := term:Intervals == NULL .AND. (rangeCount > 0 .OR. deferred != NULL)
                    bitmap := TermRangeBitmap(rdd, term, records, defer .OR. resume)
                    IF bitmap == NULL
                        IF !resume .AND. term:Span:First > 0 .AND. rdd:RecCount == records
                            IF pending == NULL
                                pending := term
                            ELSE
                                deferred ??= List<SqlSelectIndexTerm>{} { pending }
                                deferred:Add(term)
                            ENDIF
                            LOOP
                        ENDIF
                        RETURN NULL
                    ENDIF
                ENDIF
                term:Covered := TRUE
                IF result == NULL
                    result := bitmap
                ELSE
                    result:And(bitmap)
                ENDIF
                IF result:NextMatch(1) == 0
                    RETURN IIF(rdd:RecCount == records, result, NULL)
                ENDIF
                checkSize := TRUE
            ENDDO
            IF !complete
                EXIT
            ENDIF
        NEXT
        IF result == NULL .OR. rdd:RecCount != records
            RETURN NULL
        ENDIF
        IF requireComplete
            RETURN result
        ENDIF
        // Deferred probes can run in any order. Keep the original slots for the residual.
        coverage:IndexTerms := terms
        FOREACH VAR slot IN terms
            IF !slot:Probe:Covered
                complete := FALSE
                EXIT
            ENDIF
        NEXT
        RETURN result

    INTERNAL CONST MinCdxProbeRows := 1024 AS INT

    INTERNAL STATIC METHOD SupportsCdxProbes(rdd AS IRdd, records AS LONG) AS LOGIC
        RETURN records >= MinCdxProbeRows .AND. (rdd:Driver == "DBFCDX" .OR. rdd:Driver == "DBFVFP")

    INTERNAL STATIC METHOD FilterRemainingTerms(rdd AS IRdd, terms AS List<SqlSelectIndexSlot>, bitmap AS RecordBitmap) AS RecordBitmap
        IF !SqlWorkarea.RunIndexProbe(rdd, { =>
            FOREACH VAR slot IN terms
                VAR term := slot:Probe
                IF term:Covered
                    LOOP
                ENDIF
                FilterCandidates(rdd, term, bitmap)
                term:Covered := TRUE
            NEXT
            RETURN TRUE
        }) .OR. rdd:RecCount != bitmap:Length
            RETURN NULL
        ENDIF
        RETURN bitmap
END CLASS

END NAMESPACE
