//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlSelectBitmap
    INTERNAL STATIC METHOD MaterializeCandidateRecordList(candidateTable AS STRING, ;
        candidateBitmap AS RecordBitmap, excludedRecNo := 0 AS LONG, ;
        physicalRecordOrder := FALSE AS LOGIC) AS List<LONG>
        VAR candidateRecNos := List<LONG>{}
        VAR candidateRdd := SqlWorkarea.GetRddRequired(candidateTable, "candidate bitmap materialization")
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        IF physicalRecordOrder .OR. SqlWorkarea.IsWorkareaUnfilteredUnordered(candidateRdd)
            LOCAL nextRec := candidateBitmap:NextMatch(1) AS LONG
            DO WHILE nextRec > 0
                IF nextRec != excludedRecNo
                    IF SqlWorkarea.PositionVisibleRecord(candidateRdd, nextRec, respectDeleted)
                        candidateRecNos:Add(nextRec)
                    ENDIF
                ENDIF
                nextRec := candidateBitmap:NextMatch(nextRec + 1)
            ENDDO
        ELSE
            SqlWorkarea.GoTopChecked(candidateRdd)
            DO WHILE !candidateRdd:EoF
                VAR candidateRecNo := (LONG)candidateRdd:RecNo
                IF candidateRecNo != excludedRecNo .AND. ;
                   candidateBitmap:GetMatchState(candidateRecNo) == RecordBitmap.RecordMatchState.Match
                    candidateRecNos:Add(candidateRecNo)
                ENDIF
                SqlWorkarea.SkipChecked(candidateRdd, 1)
            ENDDO
        ENDIF
        RETURN candidateRecNos

    INTERNAL STATIC METHOD CanUseExactBitmap(query AS FoxSelectContext, aliases AS IDictionary<STRING,STRING>, ;
        rdd AS IRdd, plan := NULL AS SqlSelectWherePlan) AS LOGIC
        RETURN RuntimeState.Optimize .AND. ;
            aliases IS SqlAliasScope VAR scope .AND. scope:Parent == NULL .AND. SqlSourceStability.IsStableFieldSource(rdd) .AND. ;
            SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_NUMBER) == 0 .AND. !SqlQueryFacts.HasVolatileOutput(query, plan) .AND. ;
            !SqlQueryFacts.HasVolatileTop(query, plan)

    INTERNAL STATIC METHOD Prepare(query AS FoxSelectContext, candidate AS SqlExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>, tableName AS STRING, rdd AS IRdd, predicate AS SqlExpressionPlan, ;
        direct AS SqlDirectAggregatePlan, probe := NULL AS SqlOrderedProbe, ;
        points := NULL AS SqlSelectIndexTerm, plan := NULL AS SqlSelectWherePlan) AS SqlSelectBitmapResult
        IF candidate == NULL .OR. !RuntimeState.Optimize .OR. SqlSourceStability.IsMemoryVariableAlias(rdd)
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.None, predicate}
        ENDIF
        VAR fullPredicate := candidate == query:WhereClause
        VAR records := (LONG)rdd:RecCount
        VAR canUseExact := points != NULL .OR. CanUseExactBitmap(query, aliases, rdd, plan)
        VAR bitmap := probe?:Candidates
        IF bitmap != NULL
            RETURN SqlSelectBitmapResult.Resolve(bitmap, predicate, canUseExact, SqlPredicateCoverage{}, query:WhereClause)
        ENDIF
        IF fullPredicate .AND. canUseExact .AND. predicate != NULL .AND. !SetDeleted() .AND. SqlBitmapAccess.SupportsCdxProbes(rdd, records)
            VAR result := SelectIndexBitmap(query:WhereClause, aliases, rdd, records, predicate, direct, probe, points)
            IF result:Kind != SqlSelectBitmapKind.None
                RETURN result
            ENDIF
        ENDIF

        bitmap := QueryOptimizer.TryEvaluateExpression(candidate, (LONG)rdd:RecCount, ;
            aliases, TRUE, tableName, OUT VAR complete, OUT VAR coverage)
        IF complete .AND. !fullPredicate
            // A single covered leaf has no conjunction coverage array.
            coverage:Terms ??= <SqlTermCoverage>{SqlTermCoverage.Exact}
            complete := FALSE
        ENDIF
        // Only bound index terms already prove the stability of prepared subqueries.
        IF !canUseExact .OR. (!complete .AND. coverage:Terms != NULL .AND. ;
           (plan?:Facts ?? SqlExpressionAnalysis.Analyze(query:WhereClause)):ContainsPotentiallyVolatileOperation)
            coverage := SqlPredicateCoverage{}
        ENDIF
        RETURN SqlSelectBitmapResult.Resolve(bitmap, predicate, canUseExact .AND. complete, coverage, ;
            query:WhereClause, IIF(fullPredicate, NULL, candidate))

    PRIVATE STATIC METHOD SelectIndexBitmap(whereClause AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        rdd AS IRdd, records AS LONG, predicate AS SqlExpressionPlan, direct AS SqlDirectAggregatePlan, ;
        probe AS SqlOrderedProbe, points AS SqlSelectIndexTerm) AS SqlSelectBitmapResult
        LOCAL bitmap := NULL AS RecordBitmap
        VAR coverage := SqlPredicateCoverage{}
        VAR complete := TRUE
        VAR aggregateAccess := SqlAggregateAccess{}{RangeCount := -1}
        // Scalar subqueries enter here without the outer SELECT's OR seed check.
        IF predicate:Kind == SqlExpressionPlanKind.OrOp .AND. direct:CountOnly
            points ??= SqlSelectIndexTerms.SelectPoints(whereClause, predicate, aliases, rdd)
        ENDIF
        VAR bounds := IIF(probe != NULL, probe:Range, ;
            SqlSelectIndexTerms.SelectRange(whereClause, predicate, aliases, rdd, NULL, FALSE, OUT VAR _))
        IF probe?:Terms != NULL
            // Every point lookup already exceeded its limit before the ordered trial.
            IF probe:Terms:Count == 1
                bitmap := SqlBitmapAccess.PointBitmap(rdd, probe:Terms[0]:Probe, records, FALSE, OUT VAR _, FALSE, OUT VAR _, TRUE)
            ELSE
                bitmap := SqlBitmapAccess.CompoundBitmap(rdd, records, probe:Terms, probe:RangeCount, OUT complete, OUT coverage, FALSE, TRUE)
            ENDIF
        ELSEIF bounds != NULL .AND. !bounds:RangeField:Flags:HasFlag(DBFFieldFlags.Nullable)
            VAR allowCount := direct:HasCount .AND. ;
                (direct:CountOnly .OR. direct:MinMaxField?:Ordinal == bounds:RangeField:Ordinal)
            bitmap := SqlBitmapAccess.RangeBitmap(rdd, bounds, records, allowCount, OUT VAR matches)
            IF matches >= 0
                aggregateAccess:RangeCount := matches
                aggregateAccess:RangeRecords := records
                IF !direct:CountOnly
                    aggregateAccess:IndexRange := bounds
                ENDIF
            ENDIF
        ELSEIF points != NULL .OR. (predicate:Kind == SqlExpressionPlanKind.InOp .AND. ;
               SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_ORDERCOUNT) > 0) .OR. ;
               (predicate:Kind == SqlExpressionPlanKind.Compare .AND. (predicate:Op == XTokenType.EQ .OR. predicate:Op == XTokenType.EEQ))
            VAR negated := predicate:Kind == SqlExpressionPlanKind.InOp .AND. predicate:Negated
            points ??= SqlSelectIndexTerms.SelectPoints(whereClause, predicate, aliases, rdd, negated)
            IF points != NULL
                bitmap := SqlBitmapAccess.PointBitmap(rdd, points, records, TRUE, OUT VAR _, ;
                    direct:CountOnly, OUT VAR pointCount, TRUE)
                IF pointCount >= 0
                    aggregateAccess:RangeCount := pointCount
                    aggregateAccess:RangeRecords := records
                ENDIF
                // Only a standalone, NULL-free NOT IN can invert the full set of matches.
                IF negated
                    IF bitmap != NULL
                        bitmap:Not()
                    ELSEIF aggregateAccess:RangeCount >= 0
                        aggregateAccess:RangeCount := records - aggregateAccess:RangeCount
                    ENDIF
                ENDIF
            ENDIF
        ELSEIF predicate:Kind == SqlExpressionPlanKind.OrOp .AND. direct:CountOnly
            VAR intervals := SqlSelectIndexTerms.SelectIntervals(whereClause, predicate, aliases, rdd, OUT VAR merged)
            IF intervals != NULL .AND. SqlSelectIndexTerms.BindSelectRange(intervals[0])
                VAR count := SqlBitmapAccess.IndexedRangeCount(rdd, intervals, records)
                IF count >= 0
                    aggregateAccess:RangeCount := count
                    aggregateAccess:RangeRecords := records
                    IF merged
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.MergedRangePlans)
                    ENDIF
                ENDIF
            ENDIF
        ELSEIF (predicate:Kind == SqlExpressionPlanKind.AndOp .OR. predicate:Kind == SqlExpressionPlanKind.OrOp) .AND. ;
               SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_ORDERCOUNT) > 0
            VAR probes := SqlSelectIndexTerms.SelectTerms(whereClause, predicate, aliases, rdd, OUT VAR rangeCount, NULL, TRUE)
            IF probes != NULL
                bitmap := SqlBitmapAccess.CompoundBitmap(rdd, records, probes, rangeCount, OUT complete, OUT coverage)
            ENDIF
        ENDIF
        IF aggregateAccess:RangeCount >= 0
            // The aggregate owns the count and range. A rejected count still needs the original filter.
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.DirectCount, predicate}{Aggregate := aggregateAccess}
        ENDIF
        RETURN SqlSelectBitmapResult.Resolve(bitmap, predicate, complete, coverage, whereClause)
END CLASS

END NAMESPACE
