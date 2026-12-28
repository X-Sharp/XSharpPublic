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

// Slots remain in predicate order even when a shared probe is deferred.
INTERNAL STRUCTURE SqlBitmapSchedule
    INTERNAL Pending AS SqlSelectIndexTerm
    INTERNAL Points AS List<SqlSelectIndexSlot>
    INTERNAL CheckSize AS LOGIC
    PRIVATE _deferred AS List<SqlSelectIndexTerm>
    PRIVATE _next AS INT

    INTERNAL METHOD CanDefer(rangeCount AS INT) AS LOGIC
        RETURN rangeCount > 0 .OR. SELF:_deferred != NULL

    INTERNAL METHOD ShouldResume(atEnd AS LOGIC) AS LOGIC
        RETURN SELF:Pending != NULL .AND. (atEnd .OR. (SELF:CheckSize .AND. SELF:_deferred == NULL))

    INTERNAL METHOD Defer(term AS SqlSelectIndexTerm) AS VOID
        IF SELF:Pending == NULL
            SELF:Pending := term
        ELSE
            SELF:_deferred ??= List<SqlSelectIndexTerm>{} { SELF:Pending }
            SELF:_deferred:Add(term)
        ENDIF
        RETURN

    INTERNAL METHOD ResumeRange(records AS LONG) AS SqlSelectIndexTerm
        VAR term := SELF:Pending
        IF SELF:_deferred != NULL
            IF SELF:_next == 0
                SortDeferredRanges(SELF:_deferred, records)
            ENDIF
            term := SELF:_deferred[SELF:_next]
            SELF:_next++
        ENDIF
        IF SELF:_deferred == NULL .OR. SELF:_next == SELF:_deferred:Count
            SELF:Pending := NULL
        ENDIF
        RETURN term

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
END STRUCTURE

INTERNAL PARTIAL STATIC CLASS SqlBitmapAccess
    PRIVATE STATIC METHOD SmallCandidateSet(bitmap AS RecordBitmap) AS LOGIC
        VAR rec := bitmap:NextMatch(1)
        FOR VAR i := 1 TO SmallCandidateLimit
            IF rec == 0 .OR. rec == bitmap:Length
                RETURN TRUE
            ENDIF
            rec := bitmap:NextMatch(rec + 1)
        NEXT
        RETURN rec == 0

    INTERNAL STATIC METHOD CompoundBitmap(rdd AS IRdd, records AS LONG, ;
        terms AS List<SqlSelectIndexSlot>, rangeCount AS INT, complete OUT LOGIC, coverage OUT SqlPredicateCoverage, ;
        requireComplete := FALSE AS LOGIC, pointsCapped := FALSE AS LOGIC) AS RecordBitmap
        complete := TRUE
        coverage := SqlPredicateCoverage{}
        LOCAL result := NULL AS RecordBitmap
        VAR schedule := SqlBitmapSchedule{}
        // Try short point lookups, bounded and open-ended ranges, then any deferred points.
        FOR VAR priority := 0 TO 3
            VAR pass := IIF(priority == 3, schedule:Points, terms)
            IF pass == NULL
                EXIT
            ENDIF
            VAR i := 0
            DO WHILE i < pass:Count .OR. (schedule:Pending != NULL .AND. priority == 2)
                // Resume a single range after the next intersection. A batch waits for all probes.
                VAR term := schedule:Pending
                VAR resume := schedule:ShouldResume(i == pass:Count)
                IF !resume
                    term := pass[i]:Probe
                    i++
                    IF priority != 3 .AND. (term:Probed .OR. term:Priority != priority)
                        LOOP
                    ENDIF
                    term:Probed := TRUE
                ENDIF
                IF schedule:CheckSize .AND. SmallCandidateSet(result)
                    IF requireComplete
                        RETURN FilterRemainingTerms(rdd, terms, result)
                    ENDIF
                    complete := FALSE
                    EXIT
                ENDIF
                schedule:CheckSize := FALSE
                LOCAL bitmap AS RecordBitmap
                IF term:IsPoint
                    VAR capped := pointsCapped .AND. priority == 0
                    bitmap := IIF(capped, NULL, PointBitmap(rdd, term, records, priority == 0, OUT capped, ;
                        FALSE, OUT VAR _, priority == 3, result))
                    IF bitmap == NULL
                        IF capped
                            schedule:Points ??= List<SqlSelectIndexSlot>{}
                            schedule:Points:Add(pass[i - 1])
                        ELSEIF requireComplete
                            RETURN NULL
                        ENDIF
                        LOOP
                    ENDIF
                ELSE
                    IF resume
                        term := schedule:ResumeRange(records)
                    ELSE
                        IF term:Intervals == NULL
                            rangeCount--
                        ENDIF
                        IF term:Bounds:OrderNumber == 0 .AND. !SqlSelectIndexTerms.BindSelectRange(term:Bounds)
                            LOOP
                        ENDIF
                    ENDIF
                    VAR defer := term:Intervals == NULL .AND. schedule:CanDefer(rangeCount)
                    bitmap := TermRangeBitmap(rdd, term, records, defer .OR. resume)
                    IF bitmap == NULL
                        IF !resume .AND. term:Span:First > 0 .AND. rdd:RecCount == records
                            schedule:Defer(term)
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
                schedule:CheckSize := TRUE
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
END CLASS

END NAMESPACE
