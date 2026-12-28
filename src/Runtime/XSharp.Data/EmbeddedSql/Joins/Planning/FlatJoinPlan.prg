//
// Copyright (c) XSharp B.V.  All Rights Reserved.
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

INTERNAL SEALED CLASS SqlFlatJoinPlan
    INTERNAL Query AS FoxSelectContext
    INTERNAL Names AS STRING[]
    INTERNAL Rdds AS IRdd[]
    INTERNAL Predicates AS SqlJoinPredicateBundle
    INTERNAL State AS SqlOuterJoinRuntimeState
    INTERNAL WhereKeys AS SqlExpressionContext
    INTERNAL Bitmaps AS Dictionary<STRING, RecordBitmap>
    INTERNAL Records AS List<LONG>[]
    INTERNAL PROPERTY FirstRecords AS List<LONG> GET SELF:Records[1]
    INTERNAL FirstStream AS INT
    INTERNAL Indexed AS LOGIC[]
    INTERNAL HasOuter AS LOGIC
    INTERNAL Filtered AS LOGIC
    INTERNAL RecordedPrefilter AS LOGIC
    INTERNAL Order AS SqlJoinOrder
    INTERNAL Adaptive AS LOGIC

    INTERNAL STATIC METHOD Prepare(selectCtx AS FoxSelectContext, runtimeState AS SqlOuterJoinRuntimeState, ;
        childScope AS SqlCorrelationScope, allowStreaming AS LOGIC, allowReorder AS LOGIC, ;
        physicalRecordOrder AS LOGIC, dmlCandidates AS LOGIC) AS SqlFlatJoinPlan
        LOCAL tableCount := selectCtx:TableList:Count AS INT
        LOCAL tableNames := STRING[]{tableCount} AS STRING[]
        LOCAL tableRdds := IRdd[]{tableCount} AS IRdd[]
        FOR LOCAL i := 0 AS INT TO tableCount - 1
            VAR tableName := (STRING)selectCtx:TableList[i]
            tableNames[i + 1] := tableName
            tableRdds[i + 1] := SqlWorkarea.GetRddRequired(tableName, "JOIN source")
        NEXT
        LOCAL hasOuter := SqlQueryFacts.HasOuterJoin(selectCtx) AS LOGIC
        VAR joinBundle := SqlJoinPredicateBundle.Bind(selectCtx, runtimeState, childScope, !physicalRecordOrder)
        VAR canStream := allowStreaming .AND. SqlJoinEligibility.CanStreamJoin(selectCtx, tableRdds, joinBundle:ChildScope)
        VAR adaptive := !physicalRecordOrder .AND. childScope:Parent == NULL .AND. !hasOuter .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. ;
            !childScope:HasVolatileExpressions .AND. SqlJoinCandidates.CanFilterStableJoinSources(selectCtx) .AND. ;
            (canStream .OR. (SqlQueryFacts.HasStableJoinExpressions(selectCtx) .AND. ;
                SqlJoinEligibility.HasSafeJoinPredicates(selectCtx, joinBundle:ChildScope:AliasScope, TRUE)))
        VAR whereBitmaps := SqlJoinCandidates.CollectJoinWhereBitmaps(selectCtx, physicalRecordOrder, joinBundle:ChildScope, ;
            OUT VAR whereKeys, adaptive .OR. dmlCandidates)
        LOCAL indexed := NULL AS LOGIC[]
        VAR firstStream := tableCount
        LOCAL scope := NULL AS SqlAliasScope
        IF canStream
            scope := runtimeState:DirectFieldScope
            IF !adaptive .OR. scope == NULL .OR. !SqlExpressionSafety.IsSafeEarlyExitPredicate(selectCtx:WhereClause, scope)
                scope := NULL
            ENDIF
            firstStream := SqlJoinEligibility.FirstStreamingStep(selectCtx, whereKeys, scope, OUT indexed)
        ENDIF
        VAR written := selectCtx
        LOCAL order := NULL AS SqlJoinOrder
        IF allowReorder .AND. firstStream == 0 .AND. scope != NULL .AND. !selectCtx:IsForce
            order := SqlJoinPlanner.ChooseJoinOrder(selectCtx, tableRdds, whereBitmaps, scope)
            IF order != NULL
                selectCtx := SqlJoinPlanner.ApplyJoinOrder(written, order, joinBundle)
                // A reversed edge can expose an index that requires a materialized prefix.
                IF SqlJoinEligibility.FirstStreamingStep(selectCtx, whereKeys, scope, OUT indexed) != 0
                    RETURN NULL
                ENDIF
                tableNames := selectCtx:TableList:ToArray()
                tableRdds := SqlWorkarea.ResolveRdds(selectCtx:TableList)
            ENDIF
        ENDIF
        LOCAL sourceRecords := List<LONG>[]{tableCount} AS List<LONG>[]
        VAR firstBitmap := SqlCandidateBitmaps.ForTable(whereBitmaps, tableNames[1])
        IF dmlCandidates
            SqlJoinCandidates.ProbePhysicalJoinSources(selectCtx, tableRdds, joinBundle:ChildScope:AliasScope, whereBitmaps, sourceRecords)
        ENDIF
        sourceRecords[1] ??= SqlCandidateRecords.Collect(tableNames[1], firstBitmap, physicalRecordOrder)

        RETURN SqlFlatJoinPlan{}{Query := selectCtx, Names := tableNames, Rdds := tableRdds, ;
            Predicates := joinBundle, State := runtimeState, WhereKeys := whereKeys, Bitmaps := whereBitmaps, ;
            Records := sourceRecords, Adaptive := adaptive, FirstStream := firstStream, ;
            Indexed := indexed, HasOuter := hasOuter, Filtered := firstBitmap != NULL, Order := order}
END CLASS

END NAMESPACE
