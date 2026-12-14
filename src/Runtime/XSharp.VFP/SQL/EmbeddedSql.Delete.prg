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

PARTIAL STATIC CLASS FoxEmbeddedSQL

    INTERNAL STATIC METHOD ExecuteDelete(deleteContext AS FoxDeleteContext) AS LOGIC
        USING VAR checkedReads := DbStatementReads.BeginCheckedReads()
        VAR areaScope := SqlWorkAreaScope.Capture()
        VAR filterScope := SqlFilterSuspensionScope.Capture()
        LOCAL sourceContext := deleteContext:FromContext AS FoxSelectContext
        LOCAL derivedScope := SqlDerivedTableScope{sourceContext} AS SqlDerivedTableScope
        LOCAL sourceWorkAreaScope := SqlSourceWorkAreaScope{sourceContext, TRUE} AS SqlSourceWorkAreaScope

        VAR previousTally := SqlDmlTally.Capture()
        LOCAL statementFailure := NULL AS Exception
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
        CATCH failure AS Exception
            previousTally:Restore()
            statementFailure := failure
            THROW
        FINALLY
            ReleaseSqlSources(statementFailure, sourceWorkAreaScope, derivedScope, areaScope, TRUE, filterScope)
        END TRY

    PRIVATE STATIC METHOD PrepareDeletePlan(whereClause AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>) AS SqlDmlPlan
        VAR subqueryResults := SqlSubqueryResultStore{}
        VAR outerScope := SqlCorrelationScope.Create(aliases)
        VAR plan := SqlDmlPlan{subqueryResults, outerScope}
        PrepareDmlWhere(whereClause, plan, SqlExpressionEvaluationContext{outerScope:AliasScope, NULL, subqueryResults})
        RETURN plan

    PRIVATE STATIC METHOD ApplySingleTableDelete(whereClause AS SqlExpressionContext, targetArea AS STRING, ;
        aliases AS Dictionary<STRING,STRING>, plan AS SqlDmlPlan) AS LONG
        VAR targetRdd := SqlWorkarea.GetRddRequired(targetArea, "DELETE target")
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        LOCAL finalRecord := (LONG)targetRdd:RecNo AS LONG
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        LOCAL recordCount := (LONG)targetRdd:RecCount AS LONG
        IF recordCount <= 0
            RETURN 0
        ENDIF

        VAR candidates := DmlCandidates(whereClause, recordCount, aliases, plan)
        LOCAL matchingRecords := IIF(plan:HasCorrelatedSubquery, List<LONG>{}, NULL) AS List<LONG>
        LOCAL deletedCount := 0 AS LONG
        LOCAL recordNumber := 0 AS LONG
        DO WHILE NextVisibleTarget(targetRdd, candidates, recordCount, respectDeleted, REF recordNumber)
            IF EvaluateDmlWhere(targetRdd, recordNumber, whereClause, plan)
                IF matchingRecords != NULL
                    matchingRecords:Add(recordNumber)
                ELSEIF DeleteSqlRecord(targetRdd, recordNumber)
                    deletedCount++
                    finalRecord := recordNumber
                ENDIF
            ENDIF
        ENDDO

        IF matchingRecords != NULL .AND. matchingRecords:Count > 0
            deletedCount := ApplyDeferredDeletions(targetRdd, matchingRecords, OUT finalRecord)
        ENDIF
        IF (LONG)targetRdd:RecNo != finalRecord
            SqlWorkarea.GoToChecked(targetRdd, (DWORD)finalRecord)
        ENDIF
        RETURN deletedCount

    PRIVATE STATIC METHOD ApplyMultiSourceDelete(whereClause AS SqlExpressionContext, ;
        targetInfo AS SqlDmlTargetInfo, sourceRows AS List<LONG[]>, ;
        executionContext AS FoxSelectContext, aliases AS Dictionary<STRING,STRING>, ;
        plan AS SqlDmlPlan) AS LONG
        VAR targetRdd := SqlWorkarea.GetRddRequired(targetInfo:TargetArea, "DELETE target")
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        LOCAL targetRowCount := (LONG)targetRdd:RecCount AS LONG
        IF targetRowCount <= 0
            RETURN 0
        ENDIF
        // Joined DELETE finishes on the last physical target, even without matches.
        IF sourceRows:Count == 0
            PositionDmlTarget(targetRdd, targetRowCount)
            RETURN 0
        ENDIF

        LOCAL respectDeleted := SetDeleted() AS LOGIC
        VAR sources := BuildDmlSources(executionContext, sourceRows, targetInfo, whereClause, aliases, plan)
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
        LOCAL targetRecord := 0 AS LONG
        DO WHILE NextVisibleTarget(targetRdd, targetCandidates, targetRowCount, respectDeleted, REF targetRecord)
            IF MatchDmlSource(sources, targetRdd, targetRecord, whereClause, plan)
                matchedTargets:Add(targetRecord)
            ENDIF
        ENDDO

        VAR deletedCount := ApplyDeferredDeletions(targetRdd, matchedTargets, OUT VAR _)
        PositionDmlTarget(targetRdd, targetRowCount)
        RETURN deletedCount

    PRIVATE STATIC METHOD ApplyDeferredDeletions(targetRdd AS IRdd, matchedRecords AS IList<LONG>, ;
        finalRecord OUT LONG) AS LONG
        finalRecord := 0
        LOCAL deletedCount := 0 AS LONG
        FOREACH VAR matchedRecord IN matchedRecords
            IF DeleteSqlRecord(targetRdd, matchedRecord)
                deletedCount++
                finalRecord := matchedRecord
            ENDIF
        NEXT
        RETURN deletedCount

    PRIVATE STATIC METHOD DeleteSqlRecord(targetRdd AS IRdd, recordNumber AS LONG) AS LOGIC
        PositionDmlTarget(targetRdd, recordNumber)
        WriteDmlRecord(targetRdd, NULL)
        RETURN TRUE

END CLASS

END NAMESPACE
