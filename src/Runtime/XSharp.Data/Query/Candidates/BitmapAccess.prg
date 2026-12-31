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
    INTERNAL STATIC METHOD SingleTableCandidates(candidate AS SqlExpressionContext, predicate AS SqlIndexBinding, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, records AS LONG, table := NULL AS STRING) AS RecordBitmap
        IF candidate == NULL
            RETURN NULL
        ENDIF
        RETURN IIF(predicate:IsBound, AdaptiveCandidates(candidate, predicate, aliases, rdd, records), NULL) ?? ;
            QueryOptimizer.OptimizeQuery(candidate, records, aliases, TRUE, table)

    INTERNAL STATIC METHOD AdaptiveCandidates(query AS SqlExpressionContext, predicate AS SqlIndexBinding, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, records AS LONG, ;
        sourceTerms := NULL AS IList<SqlExpressionContext>) AS RecordBitmap
        IF !CanProbe(rdd, records)
            RETURN NULL
        ENDIF
        VAR terms := SqlSelectIndexTerms.SelectTerms(query, predicate, aliases, rdd, OUT VAR rangeCount, sourceTerms)
        RETURN ProbeCandidates(rdd, records, terms, rangeCount)

    INTERNAL STATIC METHOD CanProbe(rdd AS IRdd, records AS LONG) AS LOGIC
        RETURN rdd != NULL .AND. SupportsCdxProbes(rdd, records) .AND. !SetDeleted() .AND. ;
            SqlSourceStability.IsStableFieldSource(rdd) .AND. SqlWorkarea.GetOrderIntDirect(rdd, DBOI_NUMBER) == 0

    // Both SQL and xBase supply validated terms for one open work area.
    // NULL declines the probe. An empty bitmap is a successful lookup.
    INTERNAL STATIC METHOD ProbeCandidates(rdd AS IRdd, records AS LONG, terms AS List<SqlSelectIndexSlot>, ;
        rangeCount AS INT) AS RecordBitmap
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
            IF term:Intervals != NULL .OR. (term:Bounds:OrderNumber == 0 .AND. !SqlSelectIndexTerms.BindSelectRange(term:Bounds))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE CONST SmallCandidateLimit := SqlCdxProbe.SmallCandidateLimit AS INT

    PRIVATE STATIC METHOD FilterCandidates(rdd AS IRdd, term AS SqlSelectIndexTerm, bitmap AS RecordBitmap) AS VOID
        VAR field := term:Bounds:RangeField:Ordinal
        VAR rec := bitmap:NextMatch(1)
        DO WHILE rec > 0
            SqlWorkarea.GoToChecked(rdd, (DWORD)rec)
            IF !term:Matches(rdd:GetValue(field))
                bitmap:SetMatchState(rec, RecordBitmap.RecordMatchState.NoMatch)
            ENDIF
            rec := bitmap:NextMatch(rec + 1)
        ENDDO
        RETURN

    INTERNAL CONST MinCdxProbeRows := 1024 AS INT

    INTERNAL STATIC METHOD SupportsCdxProbes(rdd AS IRdd, records AS LONG) AS LOGIC
        RETURN records >= MinCdxProbeRows .AND. SqlIndexHelper.SupportsBinaryKeyOptimization(rdd)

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
