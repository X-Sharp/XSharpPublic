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
    INTERNAL STATIC METHOD IndexedRangeCount(rdd AS IRdd, intervals AS List<SqlRangeBounds>, records AS LONG) AS LONG
        VAR total := -1
        IF !SqlWorkarea.RunIndexProbe(rdd, { =>
            total := SqlCdxProbe.RangeCount(rdd, intervals, records)
            RETURN total >= 0
        }, intervals[0]:OrderNumber) .OR. rdd:RecCount != records
            RETURN -1
        ENDIF
        RETURN total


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
END CLASS

END NAMESPACE
