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

BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlDeletePlan
    INTERNAL WherePlan AS SqlExpressionPlan
    INTERNAL WhereHasSubquery AS LOGIC
    INTERNAL WhereNeedsSubqueryRefresh AS LOGIC
    INTERNAL HasCorrelatedSubquery AS LOGIC
    INTERNAL CanUseBitmap AS LOGIC
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL OuterScope AS SqlCorrelationScope

    INTERNAL CONSTRUCTOR(subqueryResults AS SqlSubqueryResultStore, outerScope AS SqlCorrelationScope)
        SELF:SubqueryResults := subqueryResults
        SELF:OuterScope := outerScope
        RETURN
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    INTERNAL STATIC METHOD ExecuteDelete(deleteContext AS FoxDeleteContext) AS LOGIC
        VAR areaScope := SqlWorkAreaScope.Capture()
        VAR filterScope := SqlFilterSuspensionScope.Capture()
        LOCAL sourceContext := deleteContext:FromContext AS FoxSelectContext
        LOCAL derivedScope := SqlDerivedTableScope{sourceContext} AS SqlDerivedTableScope
        LOCAL sourceWorkAreaScope := SqlSourceWorkAreaScope{sourceContext} AS SqlSourceWorkAreaScope

        TRY
            IF deleteContext:JoinList:Count != 0
                THROW Error{"DELETE requires comma-separated sources"}
            ENDIF

            VAR targetInfo := ResolveDmlTarget(deleteContext:TableName, sourceContext, "DELETE", FALSE)
            PrepareDmlSources(sourceContext, targetInfo, "DELETE", "DEL", deleteContext:WhereClause, ;
                derivedScope, sourceWorkAreaScope, ;
                OUT VAR executionContext, OUT VAR _, OUT VAR aliases, OUT VAR sourceRows)

            VAR deletePlan := PrepareDeletePlan(deleteContext:WhereClause, aliases)
            LOCAL deletedCount AS LONG
            IF executionContext == NULL
                deletedCount := ApplySingleTableDelete(deleteContext:WhereClause, targetInfo:TargetArea, aliases, deletePlan)
            ELSE
                deletedCount := ApplyMultiSourceDelete(deleteContext:WhereClause, targetInfo, sourceRows, ;
                    executionContext, aliases, deletePlan)
            ENDIF

            SetSqlTally(deletedCount)
            RETURN TRUE
        FINALLY
            sourceWorkAreaScope:Dispose()
            derivedScope:Dispose()
            filterScope:Restore()
            areaScope:Restore()
        END TRY

    PRIVATE STATIC METHOD PrepareDeletePlan(whereClause AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>) AS SqlDeletePlan
        VAR subqueryResults := SqlSubqueryResultStore{}
        VAR outerScope := SqlCorrelationScope.Create(aliases)
        VAR plan := SqlDeletePlan{subqueryResults, outerScope}
        plan:CanUseBitmap := TRUE

        IF whereClause != NULL
            VAR analysis := SqlExpressionAnalysis.Analyze(whereClause)
            plan:WhereHasSubquery := analysis:ContainsSubquery
            IF plan:WhereHasSubquery
                ValidateNestedSubqueries(whereClause, outerScope)
                plan:HasCorrelatedSubquery := HasCorrelatedInSubquery(whereClause, outerScope)
                VAR preparationMode := IIF(plan:HasCorrelatedSubquery, SqlSubqueryPreparationMode.DeferCorrelated, ;
                    SqlSubqueryPreparationMode.ExecuteImmediately)
                plan:WhereNeedsSubqueryRefresh := PrepareSubqueryExpression(whereClause, outerScope, ;
                    preparationMode, subqueryResults)
            ENDIF
            plan:CanUseBitmap := !plan:WhereNeedsSubqueryRefresh .AND. ;
                IsSafeForOuterBitmapPruning(whereClause, outerScope, subqueryResults)
            plan:WherePlan := SqlExpressionExecutor.CompilePredicate(whereClause, ;
                SqlExpressionEvaluationContext{outerScope:AliasScope, NULL, subqueryResults})
        ENDIF
        RETURN plan

    PRIVATE STATIC METHOD ApplySingleTableDelete(whereClause AS SqlExpressionContext, targetArea AS STRING, ;
        aliases AS Dictionary<STRING,STRING>, plan AS SqlDeletePlan) AS LONG
        VAR targetRdd := SqlWorkarea.GetRddRequired(targetArea, "DELETE target")
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        LOCAL finalRecord := (LONG)targetRdd:RecNo AS LONG
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        LOCAL recordCount := (LONG)targetRdd:RecCount AS LONG
        IF recordCount <= 0
            RETURN 0
        ENDIF

        LOCAL candidates := NULL AS RecordBitmap
        IF whereClause != NULL .AND. plan:CanUseBitmap .AND. RuntimeState.Optimize .AND. SqlOptimizationsEnabled()
            VAR bitmap := QueryOptimizer.OptimizeQuery(whereClause, recordCount, aliases, TRUE)
            IF !bitmap:IsAllMatch()
                candidates := bitmap
            ENDIF
        ENDIF

        LOCAL matchingRecords := IIF(plan:HasCorrelatedSubquery, List<LONG>{}, NULL) AS List<LONG>
        LOCAL deletedCount := 0 AS LONG
        LOCAL recordNumber := 1 AS LONG
        DO WHILE recordNumber <= recordCount
            IF candidates != NULL
                recordNumber := candidates:NextMatch(recordNumber)
                IF recordNumber <= 0
                    EXIT
                ENDIF
            ENDIF
            IF PositionVisibleSqlRecord(targetRdd, recordNumber, respectDeleted)
                IF EvaluateDeleteWhere(targetRdd, recordNumber, whereClause, aliases, plan)
                    IF matchingRecords != NULL
                        matchingRecords:Add(recordNumber)
                    ELSEIF DeleteSqlRecord(targetRdd, recordNumber)
                        deletedCount++
                        finalRecord := recordNumber
                    ENDIF
                ENDIF
            ENDIF
            recordNumber++
        ENDDO

        IF matchingRecords != NULL
            deletedCount += ApplyDeferredDeletions(targetRdd, matchingRecords, REF finalRecord)
        ENDIF
        IF (LONG)targetRdd:RecNo != finalRecord
            targetRdd:GoTo((DWORD)finalRecord)
        ENDIF
        RETURN deletedCount

    PRIVATE STATIC METHOD ApplyMultiSourceDelete(whereClause AS SqlExpressionContext, ;
        targetInfo AS SqlDmlTargetInfo, sourceRows AS List<LONG[]>, ;
        executionContext AS FoxSelectContext, aliases AS Dictionary<STRING,STRING>, ;
        plan AS SqlDeletePlan) AS LONG
        VAR targetRdd := SqlWorkarea.GetRddRequired(targetInfo:TargetArea, "DELETE target")
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        LOCAL finalRecord := (LONG)targetRdd:RecNo AS LONG
        LOCAL targetRowCount := (LONG)targetRdd:RecCount AS LONG
        IF targetRowCount <= 0 .OR. sourceRows:Count == 0
            RETURN 0
        ENDIF

        LOCAL sourceRowsByTarget := NULL AS Dictionary<LONG, List<LONG[]>>
        IF targetInfo:TargetSourceIndex >= 0
            sourceRowsByTarget := BuildSourceRowsByTargetRecord(sourceRows, targetInfo:TargetSourceIndex)
        ENDIF

        VAR sourceRdds := SqlWorkarea.ResolveRdds(executionContext:TableList)
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        VAR hashLookup := TryCreateDmlSourceLookup(whereClause, targetInfo, ;
            executionContext, sourceRows, aliases, plan:CanUseBitmap)

        LOCAL targetCandidates := NULL AS RecordBitmap
        IF targetInfo:TargetSourceIndex < 0 .AND. whereClause != NULL .AND. ;
           plan:CanUseBitmap .AND. RuntimeState.Optimize .AND. SqlOptimizationsEnabled()
            VAR targetCounts := Dictionary<STRING, LONG>{StringComparer.OrdinalIgnoreCase}
            targetCounts[targetInfo:TargetArea] := targetRowCount
            VAR optPlan := QueryOptimizer.OptimizeMultiTableQuery(whereClause, aliases, targetCounts, TRUE)
            IF optPlan != NULL .AND. ;
               optPlan:CandidateBitmaps:TryGetValue(targetInfo:TargetArea, OUT VAR candidateBitmap) .AND. ;
               !candidateBitmap:IsAllMatch()
                targetCandidates := candidateBitmap
            ENDIF
        ENDIF

        // Defer deletions until matching completes so self-joins and correlated subqueries
        // observe a consistent pre-delete snapshot under SET DELETED ON.
        VAR matchedTargets := List<LONG>{}
        LOCAL targetRecord := 1 AS LONG
        DO WHILE targetRecord <= targetRowCount
            IF targetCandidates != NULL
                targetRecord := targetCandidates:NextMatch(targetRecord)
                IF targetRecord <= 0
                    EXIT
                ENDIF
            ENDIF
            IF PositionVisibleSqlRecord(targetRdd, targetRecord, respectDeleted)
                IF hashLookup != NULL
                    VAR firstSourceRdd := sourceRdds[1]
                    FOREACH VAR sourceRecord IN hashLookup:FindMatches()
                        firstSourceRdd:GoTo((DWORD)sourceRecord)
                        IF EvaluateDeleteWhere(targetRdd, targetRecord, whereClause, aliases, plan)
                            matchedTargets:Add(targetRecord)
                            EXIT
                        ENDIF
                    NEXT
                ELSE
                    LOCAL candidateRows := IIF(sourceRowsByTarget != NULL, ;
                        IIF(sourceRowsByTarget:TryGetValue(targetRecord, OUT VAR targetRows), targetRows, NULL), ;
                        sourceRows) AS List<LONG[]>
                    IF candidateRows != NULL .AND. candidateRows:Count > 0
                        IF whereClause == NULL
                            matchedTargets:Add(targetRecord)
                        ELSE
                            FOR LOCAL sourceRowIndex := 0 AS INT TO candidateRows:Count - 1
                                PositionJoinSources(executionContext:TableList, sourceRdds, candidateRows[sourceRowIndex], NULL)
                                IF EvaluateDeleteWhere(targetRdd, targetRecord, whereClause, aliases, plan)
                                    matchedTargets:Add(targetRecord)
                                    EXIT
                                ENDIF
                            NEXT
                        ENDIF
                    ENDIF
                ENDIF
            ENDIF
            targetRecord++
        ENDDO

        LOCAL deletedCount := ApplyDeferredDeletions(targetRdd, matchedTargets, REF finalRecord) AS LONG
        IF (LONG)targetRdd:RecNo != finalRecord
            targetRdd:GoTo((DWORD)finalRecord)
        ENDIF
        RETURN deletedCount

    PRIVATE STATIC METHOD EvaluateDeleteWhere(targetRdd AS IRdd, targetRecord AS LONG, ;
        whereClause AS SqlExpressionContext, aliases AS Dictionary<STRING,STRING>, ;
        plan AS SqlDeletePlan) AS LOGIC
        IF whereClause == NULL
            RETURN TRUE
        ENDIF
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        IF (LONG)targetRdd:RecNo != targetRecord
            targetRdd:GoTo((DWORD)targetRecord)
        ENDIF
        IF plan:WhereNeedsSubqueryRefresh
            PrepareSubqueryExpression(whereClause, plan:OuterScope, SqlSubqueryPreparationMode.RefreshCorrelated, ;
                plan:SubqueryResults)
        ENDIF
        RETURN plan:WherePlan:Evaluate() == SqlTriState.True

    PRIVATE STATIC METHOD ApplyDeferredDeletions(targetRdd AS IRdd, matchedRecords AS IList<LONG>, ;
        finalRecord REF LONG) AS LONG
        LOCAL deletedCount := 0 AS LONG
        FOREACH VAR matchedRecord IN matchedRecords
            IF DeleteSqlRecord(targetRdd, matchedRecord)
                deletedCount++
                finalRecord := matchedRecord
            ENDIF
        NEXT
        RETURN deletedCount

    PRIVATE STATIC METHOD DeleteSqlRecord(targetRdd AS IRdd, recordNumber AS LONG) AS LOGIC
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        IF (LONG)targetRdd:RecNo != recordNumber
            targetRdd:GoTo((DWORD)recordNumber)
        ENDIF
        RETURN __DbDelete()

END CLASS

END NAMESPACE
