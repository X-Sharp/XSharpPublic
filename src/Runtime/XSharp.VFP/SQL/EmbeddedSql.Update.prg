// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.

USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlUpdateAssignment
    INTERNAL ColumnName AS STRING
    INTERNAL Expression AS SqlExpressionContext
    INTERNAL Evaluator AS CODEBLOCK
    INTERNAL ValuePlan AS SqlExpressionPlan
    INTERNAL HasSubquery AS LOGIC
    INTERNAL NeedsSubqueryRefresh AS LOGIC
END CLASS

INTERNAL CLASS SqlUpdateTargetInfo
    INTERNAL TargetAlias AS STRING
    INTERNAL TargetArea AS STRING
    INTERNAL TargetSourceIndex AS INT
END CLASS

INTERNAL CLASS SqlUpdatePlan
    INTERNAL Assignments AS List<SqlUpdateAssignment>
    INTERNAL WherePlan AS SqlExpressionPlan
    INTERNAL WhereHasSubquery AS LOGIC
    INTERNAL WhereNeedsSubqueryRefresh AS LOGIC
    INTERNAL CanUseBitmap AS LOGIC
    INTERNAL SubqueryResults AS SqlSubqueryResultStore

    INTERNAL CONSTRUCTOR(subqueryResults AS SqlSubqueryResultStore)
        SELF:Assignments := List<SqlUpdateAssignment>{}
        SELF:SubqueryResults := subqueryResults
        RETURN
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    INTERNAL STATIC METHOD ExecuteUpdate(updateContext AS FoxUpdateContext) AS LOGIC
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL sourceContext := updateContext:FromContext AS FoxSelectContext
        LOCAL executionContext := NULL AS FoxSelectContext
        LOCAL derivedScope := SqlDerivedTableScope{sourceContext} AS SqlDerivedTableScope
        LOCAL outerAliases := NULL AS List<STRING>
        LOCAL outerPaths := NULL AS List<STRING>

        TRY
            VAR targetInfo := ResolveUpdateTarget(updateContext, sourceContext)
            LOCAL aliases AS Dictionary<STRING,STRING>
            LOCAL sourceRows AS List<LONG[]>
            LOCAL outerRuntimeState AS SqlOuterJoinRuntimeState
            PrepareUpdateSources(sourceContext, targetInfo, derivedScope, ;
                OUT executionContext, OUT outerRuntimeState, OUT outerAliases, OUT outerPaths, OUT aliases, OUT sourceRows)

            VAR updatePlan := PrepareUpdatePlan(updateContext, targetInfo:TargetArea, aliases)
            LOCAL updatedCount AS LONG
            IF sourceContext == NULL
                updatedCount := ApplySingleTableUpdate(updateContext:WhereClause, targetInfo:TargetArea, aliases, updatePlan)
            ELSE
                updatedCount := ApplyUpdateRows(updateContext, targetInfo, sourceRows, ;
                    executionContext, outerRuntimeState, aliases, updatePlan)
            ENDIF

            RuntimeState.Tally := updatedCount
            _TALLY := updatedCount
            RETURN TRUE
        FINALLY
            CleanupUpdateOuterSources(outerAliases, outerPaths)
            derivedScope:Dispose()
            areaScope:Restore()
        END TRY

    PRIVATE STATIC METHOD ResolveUpdateTarget(updateContext AS FoxUpdateContext, ;
        sourceContext AS FoxSelectContext) AS SqlUpdateTargetInfo
        VAR info := SqlUpdateTargetInfo{}
        info:TargetAlias := AllTrim(updateContext:TableName)
        info:TargetArea := info:TargetAlias
        info:TargetSourceIndex := -1

        IF sourceContext == NULL
            RETURN info
        ENDIF
        IF !sourceContext:TableAliases:TryGetValue(info:TargetAlias, OUT VAR targetSourceName)
            RETURN info
        ENDIF
        IF sourceContext:DerivedTables:ContainsKey(info:TargetAlias)
            THROW Error{"VFP UPDATE cannot target a derived table result"}
        ENDIF

        info:TargetArea := targetSourceName
        FOR LOCAL sourceIndex := 0 AS INT TO sourceContext:TableList:Count - 1
            IF String.Equals((STRING)sourceContext:TableList[sourceIndex], targetSourceName, ;
                             StringComparison.OrdinalIgnoreCase)
                info:TargetSourceIndex := sourceIndex
                EXIT
            ENDIF
        NEXT
        IF info:TargetSourceIndex < 0
            THROW Error{"UPDATE target alias was not found in its FROM source list"}
        ENDIF

        ValidateUpdateTargetOuterJoinRules(sourceContext, info:TargetSourceIndex)
        RETURN info

    PRIVATE STATIC METHOD ValidateUpdateTargetOuterJoinRules(sourceContext AS FoxSelectContext, ;
        targetSourceIndex AS INT) AS VOID
        IF sourceContext:HasNestedJoinGroups
            LOCAL targetFound AS LOGIC
            LOCAL targetInFullJoin AS LOGIC
            VAR targetNullable := IsUpdateTargetNullable(sourceContext:FromRoot, targetSourceIndex, ;
                FALSE, OUT targetFound, OUT targetInFullJoin)
            IF targetInFullJoin
                THROW Error{"VFP UPDATE target cannot participate in a FULL OUTER JOIN"}
            ELSEIF targetFound .AND. targetNullable
                THROW Error{"VFP UPDATE target cannot be the secondary source of an outer join"}
            ENDIF
            RETURN
        ENDIF

        FOR LOCAL joinIndex := 0 AS INT TO sourceContext:Joins:Count - 1
            VAR joinKind := sourceContext:Joins[joinIndex]:Kind
            IF joinKind == FoxSelectJoinKind.Left .AND. joinIndex + 1 == targetSourceIndex
                THROW Error{"VFP UPDATE target cannot be the secondary source of an outer join"}
            ELSEIF joinKind == FoxSelectJoinKind.Right .AND. targetSourceIndex <= joinIndex
                THROW Error{"VFP UPDATE target cannot be the secondary source of an outer join"}
            ELSEIF joinKind == FoxSelectJoinKind.Full .AND. targetSourceIndex <= joinIndex + 1
                THROW Error{"VFP UPDATE target cannot participate in a FULL OUTER JOIN"}
            ENDIF
        NEXT
        RETURN

    PRIVATE STATIC METHOD PrepareUpdateSources(sourceContext AS FoxSelectContext, ;
        targetInfo AS SqlUpdateTargetInfo, derivedScope AS SqlDerivedTableScope, ;
        executionContext OUT FoxSelectContext, outerRuntimeState OUT SqlOuterJoinRuntimeState, ;
        outerAliases OUT List<STRING>, outerPaths OUT List<STRING>, ;
        aliases OUT Dictionary<STRING,STRING>, sourceRows OUT List<LONG[]>) AS VOID
        executionContext := NULL
        outerRuntimeState := NULL
        outerAliases := List<STRING>{}
        outerPaths := List<STRING>{}
        aliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
        sourceRows := List<LONG[]>{}

        IF !OpenArea(targetInfo:TargetArea)
            THROW Error{"Could not open UPDATE target table: " + targetInfo:TargetArea}
        ENDIF
        aliases[targetInfo:TargetAlias] := targetInfo:TargetArea

        IF sourceContext == NULL
            RETURN
        ENDIF

        derivedScope:Materialize("UPD", FALSE, ;
            { query => ExpandDatabaseViews(query, HashSet<STRING>{StringComparer.OrdinalIgnoreCase}) }, ;
            "UPDATE derived table did not produce a result cursor")

        FOR LOCAL sourceIndex := 0 AS INT TO sourceContext:TableList:Count - 1
            VAR sourceName := (STRING)sourceContext:TableList[sourceIndex]
            IF !OpenArea(sourceName)
                THROW Error{"Could not open UPDATE source table: " + sourceName}
            ENDIF
        NEXT

        LOCAL hasOuterJoin := FALSE AS LOGIC
        FOREACH VAR joinContext IN sourceContext:Joins
            IF joinContext:Kind == FoxSelectJoinKind.Left .OR. ;
               joinContext:Kind == FoxSelectJoinKind.Right .OR. ;
               joinContext:Kind == FoxSelectJoinKind.Full
                hasOuterJoin := TRUE
                EXIT
            ENDIF
        NEXT
        IF hasOuterJoin
            executionContext := CreateOuterJoinExecutionContext(sourceContext, targetInfo:TargetSourceIndex, TRUE, ;
                NULL, OUT outerRuntimeState, OUT outerAliases, OUT outerPaths)
        ELSE
            executionContext := sourceContext
        ENDIF

        FOREACH VAR aliasEntry IN executionContext:TableAliases
            aliases[aliasEntry:Key] := aliasEntry:Value
        NEXT
        IF targetInfo:TargetSourceIndex >= 0
            targetInfo:TargetArea := executionContext:TableAliases[targetInfo:TargetAlias]
            aliases[targetInfo:TargetAlias] := targetInfo:TargetArea
        ENDIF
        sourceRows := BuildLeftJoinRows(executionContext, TRUE, outerRuntimeState)
        RETURN

    PRIVATE STATIC METHOD PrepareUpdatePlan(updateContext AS FoxUpdateContext, ;
        targetArea AS STRING, aliases AS Dictionary<STRING,STRING>) AS SqlUpdatePlan
        VAR subqueryResults := SqlSubqueryResultStore{}
        VAR evaluationContext := SqlExpressionEvaluationContext{aliases, NULL, subqueryResults}
        VAR plan := SqlUpdatePlan{subqueryResults}
        LOCAL setSubqueryCount := 0 AS INT
        plan:CanUseBitmap := TRUE

        DbSelectArea(targetArea)
        FOR LOCAL assignmentIndex := 0 AS INT TO updateContext:ColumnList:Count - 1
            VAR expression := updateContext:ValueList[assignmentIndex]
            VAR analysis := SqlExpressionAnalysis.Analyze(expression)
            VAR assignment := SqlUpdateAssignment{}
            assignment:ColumnName := updateContext:ColumnList[assignmentIndex]
            assignment:Expression := expression
            assignment:HasSubquery := analysis:ContainsSubquery
            plan:CanUseBitmap := plan:CanUseBitmap .AND. !analysis:ContainsPotentiallyVolatileOperation
            IF FieldPos(assignment:ColumnName) == 0
                THROW Error{"UPDATE target column not found: " + assignment:ColumnName}
            ENDIF
            IF assignment:HasSubquery
                setSubqueryCount += analysis:SubqueryCount
                assignment:NeedsSubqueryRefresh := PrepareSubqueryExpression(expression, aliases, ;
                    SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults)
            ENDIF
            IF assignment:HasSubquery .OR. analysis:ContainsBetweenFunction
                assignment:ValuePlan := SqlExpressionExecutor.CompileValue(expression, evaluationContext)
            ELSE
                VAR assignmentText := expression:ToResolvedString(aliases)
                assignment:Evaluator := MCompile(assignmentText)
                IF assignment:Evaluator == NULL
                    THROW Error{"Could not compile UPDATE assignment: " + assignmentText}
                ENDIF
            ENDIF
            plan:Assignments:Add(assignment)
        NEXT

        IF setSubqueryCount > 1
            THROW Error{"VFP UPDATE supports at most one subquery in the SET list"}
        ENDIF
        IF setSubqueryCount > 0 .AND. updateContext:WhereClause != NULL .AND. ;
           SqlExpressionAnalysis.Analyze(updateContext:WhereClause):ContainsSubquery
            THROW Error{"VFP UPDATE cannot combine a SET subquery with a WHERE subquery"}
        ENDIF

        IF updateContext:WhereClause != NULL
            VAR whereAnalysis := SqlExpressionAnalysis.Analyze(updateContext:WhereClause)
            plan:WhereHasSubquery := whereAnalysis:ContainsSubquery
            IF plan:WhereHasSubquery
                plan:WhereNeedsSubqueryRefresh := PrepareSubqueryExpression(updateContext:WhereClause, aliases, ;
                    SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults)
            ENDIF
            plan:CanUseBitmap := plan:CanUseBitmap .AND. !plan:WhereNeedsSubqueryRefresh .AND. ;
                IsSafeForOuterBitmapPruning(updateContext:WhereClause, aliases, subqueryResults)
            plan:WherePlan := SqlExpressionExecutor.CompilePredicate(updateContext:WhereClause, evaluationContext)
        ENDIF
        RETURN plan

    PRIVATE STATIC METHOD ApplySingleTableUpdate(whereClause AS SqlExpressionContext, targetArea AS STRING, ;
        aliases AS Dictionary<STRING,STRING>, plan AS SqlUpdatePlan) AS LONG
        DbSelectArea(targetArea)
        LOCAL recordCount := (LONG)RecCount() AS LONG
        IF recordCount == 0
            RETURN 0
        ENDIF
        LOCAL finalRecord := (LONG)RecNo() AS LONG
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        LOCAL candidates := NULL AS RecordBitmap
        IF whereClause != NULL .AND. plan:CanUseBitmap .AND. RuntimeState.Optimize .AND. SqlOptimizationsEnabled()
            VAR bitmap := QueryOptimizer.OptimizeQuery(whereClause, recordCount, aliases, TRUE)
            IF !bitmap:IsAllMatch()
                candidates := bitmap
            ENDIF
        ENDIF

        LOCAL updatedCount := 0 AS LONG
        LOCAL recordNumber := 1 AS LONG
        DO WHILE recordNumber <= recordCount
            IF candidates != NULL
                recordNumber := candidates:NextMatch(recordNumber)
                IF recordNumber <= 0
                    EXIT
                ENDIF
            ENDIF
            IF PositionVisibleSqlRecord(targetArea, recordNumber, respectDeleted) .AND. EvaluateUpdateWhere(whereClause, aliases, plan)
                ApplyUpdateAssignments(plan:Assignments, aliases, plan:SubqueryResults)
                updatedCount++
                finalRecord := recordNumber
            ENDIF
            recordNumber++
        ENDDO
        LOCAL currentRecord := (LONG)(targetArea)->RecNo() AS LONG
        IF currentRecord != finalRecord
            DbGoto(finalRecord, targetArea)
        ENDIF
        RETURN updatedCount

    PRIVATE STATIC METHOD BuildSourceRowsByTargetRecord(sourceRows AS List<LONG[]>, ;
        targetSourceIndex AS INT) AS Dictionary<LONG, List<LONG[]>>
        VAR index := Dictionary<LONG, List<LONG[]>>{}
        FOREACH VAR sourceRow IN sourceRows
            VAR recordNumber := sourceRow[targetSourceIndex + 1]
            IF !index:TryGetValue(recordNumber, OUT VAR bucket)
                bucket := List<LONG[]>{}
                index[recordNumber] := bucket
            ENDIF
            bucket:Add(sourceRow)
        NEXT
        RETURN index

    PRIVATE STATIC METHOD ApplyUpdateRows(updateContext AS FoxUpdateContext, ;
        targetInfo AS SqlUpdateTargetInfo, sourceRows AS List<LONG[]>, ;
        executionContext AS FoxSelectContext, outerRuntimeState AS SqlOuterJoinRuntimeState, ;
        aliases AS Dictionary<STRING,STRING>, plan AS SqlUpdatePlan) AS LONG
        LOCAL targetArea := targetInfo:TargetArea AS STRING
        LOCAL targetSourceIndex := targetInfo:TargetSourceIndex AS INT
        LOCAL updatedCount := 0 AS LONG

        // Index source rows by target RecNo when the target participates in FROM,
        // avoiding an O(TargetRows * SourceRows) scan while preserving row order.
        LOCAL sourceRowsByTarget := NULL AS Dictionary<LONG, List<LONG[]>>
        IF targetSourceIndex >= 0
            sourceRowsByTarget := BuildSourceRowsByTargetRecord(sourceRows, targetSourceIndex)
        ENDIF

        DbSelectArea(targetArea)
        LOCAL targetRowCount := (LONG)RecCount() AS LONG
        IF targetRowCount <= 0
            RETURN 0
        ENDIF

        LOCAL respectDeleted := SetDeleted() AS LOGIC
        VAR hashLookup := TryCreateUpdateSourceLookup(updateContext:WhereClause, targetInfo, ;
            executionContext, sourceRows, aliases, plan)
        FOR LOCAL targetRecord := 1 AS LONG TO targetRowCount
            IF !PositionVisibleSqlRecord(targetArea, targetRecord, respectDeleted)
                LOOP
            ENDIF
            IF hashLookup != NULL
                FOREACH VAR sourceRecord IN hashLookup:FindMatches()
                    DbGoto(sourceRecord, executionContext:TableList[0])
                    IF TryApplyUpdateRow(targetArea, targetRecord, updateContext:WhereClause, aliases, plan)
                        updatedCount++
                        EXIT
                    ENDIF
                NEXT
                LOOP
            ENDIF
            LOCAL candidateRows := sourceRows AS List<LONG[]>
            IF sourceRowsByTarget != NULL
                IF !sourceRowsByTarget:TryGetValue(targetRecord, OUT candidateRows)
                    candidateRows := NULL
                ENDIF
            ENDIF

            IF candidateRows != NULL
                FOR LOCAL sourceRowIndex := 0 AS INT TO candidateRows:Count - 1
                    VAR sourceRow := candidateRows[sourceRowIndex]
                    IF targetSourceIndex >= 0 .AND. executionContext != NULL .AND. ;
                       IsUnmatchedRightJoinTarget(executionContext, targetSourceIndex, sourceRow, outerRuntimeState)
                        LOOP
                    ENDIF

                    IF executionContext != NULL
                        FOR LOCAL sourceIndex := 0 AS INT TO executionContext:TableList:Count - 1
                            DbGoto(sourceRow[sourceIndex + 1], executionContext:TableList[sourceIndex])
                        NEXT
                    ENDIF
                    IF TryApplyUpdateRow(targetArea, targetRecord, updateContext:WhereClause, aliases, plan)
                        updatedCount++
                        EXIT
                    ENDIF
                NEXT
            ENDIF
        NEXT
        RETURN updatedCount

    PRIVATE STATIC METHOD TryApplyUpdateRow(targetArea AS STRING, targetRecord AS LONG, ;
        whereClause AS SqlExpressionContext, aliases AS Dictionary<STRING,STRING>, plan AS SqlUpdatePlan) AS LOGIC
        DbSelectArea(targetArea)
        IF RecNo() != targetRecord
            DbGoto(targetRecord)
        ENDIF
        IF !EvaluateUpdateWhere(whereClause, aliases, plan)
            RETURN FALSE
        ENDIF
        DbSelectArea(targetArea)
        IF RecNo() != targetRecord
            DbGoto(targetRecord)
        ENDIF
        ApplyUpdateAssignments(plan:Assignments, aliases, plan:SubqueryResults)
        RETURN TRUE

    PRIVATE STATIC METHOD TryCreateUpdateSourceLookup(whereClause AS SqlExpressionContext, ;
        targetInfo AS SqlUpdateTargetInfo, executionContext AS FoxSelectContext, sourceRows AS List<LONG[]>, ;
        aliases AS Dictionary<STRING,STRING>, plan AS SqlUpdatePlan) AS SqlJoinHashLookup
        IF whereClause == NULL .OR. targetInfo:TargetSourceIndex >= 0 .OR. executionContext:TableList:Count != 1 .OR. ;
           sourceRows:Count == 0 .OR. !plan:CanUseBitmap .OR. !RuntimeState.Optimize .OR. !SqlOptimizationsEnabled()
            RETURN NULL
        ENDIF
        VAR sourceArea := (STRING)executionContext:TableList[0]
        IF Select(sourceArea) == Select(targetInfo:TargetArea)
            RETURN NULL
        ENDIF

        VAR records := List<LONG>{sourceRows:Count}
        FOREACH VAR row IN sourceRows
            records:Add(row[1])
        NEXT
        VAR outerTables := List<STRING>{1}
        outerTables:Add(targetInfo:TargetArea)
        VAR lookup := TryCreateJoinHashLookup(NULL, whereClause, TRUE, aliases, outerTables, sourceArea, records)
        IF lookup != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
        ENDIF
        RETURN lookup

    PRIVATE STATIC METHOD EvaluateUpdateWhere(whereClause AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, plan AS SqlUpdatePlan) AS LOGIC
        IF whereClause == NULL
            RETURN TRUE
        ENDIF
        IF plan:WhereNeedsSubqueryRefresh
            PrepareSubqueryExpression(whereClause, aliases, SqlSubqueryPreparationMode.RefreshCorrelated, ;
                plan:SubqueryResults)
        ENDIF
        RETURN plan:WherePlan:Evaluate() == SqlTriState.True

    PRIVATE STATIC METHOD ApplyUpdateAssignments(assignments AS IList<SqlUpdateAssignment>, ;
        aliases AS Dictionary<STRING,STRING>, subqueryResults AS SqlSubqueryResultStore) AS VOID
        DbAutoLock()
        TRY
            FOREACH VAR assignment IN assignments
                LOCAL value AS USUAL
                IF assignment:NeedsSubqueryRefresh
                    PrepareSubqueryExpression(assignment:Expression, aliases, ;
                        SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                ENDIF
                IF assignment:ValuePlan != NULL
                    value := assignment:ValuePlan:Value()
                ELSE
                    value := assignment:Evaluator:Eval()
                ENDIF
                __FieldSet(assignment:ColumnName, value)
            NEXT
        FINALLY
            DbAutoUnLock()
        END TRY
        RETURN

    PRIVATE STATIC METHOD IsUnmatchedRightJoinTarget(source AS FoxSelectContext, targetSourceIndex AS INT, ;
        sourceRow AS LONG[], outerRuntimeState AS SqlOuterJoinRuntimeState) AS LOGIC
        LOCAL nullRecordNumbers := IIF(outerRuntimeState != NULL, outerRuntimeState:OuterNullRecordNumbers, NULL) AS LONG[]
        IF source:HasNestedJoinGroups
            RETURN IsUnmatchedRightJoinTargetInNode(source:FromRoot, targetSourceIndex, sourceRow, ;
                                                    nullRecordNumbers)
        ENDIF
        FOR LOCAL joinIndex := 0 AS INT TO source:Joins:Count - 1
            IF source:Joins[joinIndex]:Kind != FoxSelectJoinKind.Right .OR. ;
               targetSourceIndex != joinIndex + 1
                LOOP
            ENDIF
            FOR LOCAL leftSourceIndex := 0 AS INT TO joinIndex
                IF nullRecordNumbers == NULL .OR. ;
                   nullRecordNumbers[leftSourceIndex + 1] == 0 .OR. ;
                   sourceRow[leftSourceIndex + 1] != nullRecordNumbers[leftSourceIndex + 1]
                    RETURN FALSE
                ENDIF
            NEXT
            // VFP does not update a target row that was produced only by the
            // preserved side of a RIGHT JOIN with no matching source row.
            RETURN TRUE
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD IsUpdateTargetNullable(node AS FoxSelectFromNode, targetSourceIndex AS INT, ;
        inheritedNullable AS LOGIC, targetFound OUT LOGIC, targetInFullJoin OUT LOGIC) AS LOGIC
        targetFound := FALSE
        targetInFullJoin := FALSE
        IF node == NULL
            RETURN FALSE
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            targetFound := node:LeafIndex == targetSourceIndex
            RETURN inheritedNullable .AND. targetFound
        ENDIF

        LOCAL leftFound AS LOGIC
        LOCAL rightFound AS LOGIC
        LOCAL leftFull AS LOGIC
        LOCAL rightFull AS LOGIC
        LOCAL leftNullable := inheritedNullable AS LOGIC
        LOCAL rightNullable := inheritedNullable AS LOGIC
        IF node:JoinKind == FoxSelectJoinKind.Left
            rightNullable := TRUE
        ELSEIF node:JoinKind == FoxSelectJoinKind.Right
            leftNullable := TRUE
        ELSEIF node:JoinKind == FoxSelectJoinKind.Full
            leftNullable := TRUE
            rightNullable := TRUE
        ENDIF
        LOCAL nullableLeft := IsUpdateTargetNullable(node:LeftNode, targetSourceIndex, ;
            leftNullable, OUT leftFound, OUT leftFull) AS LOGIC
        LOCAL nullableRight := IsUpdateTargetNullable(node:RightNode, targetSourceIndex, ;
            rightNullable, OUT rightFound, OUT rightFull) AS LOGIC
        targetFound := leftFound .OR. rightFound
        targetInFullJoin := leftFull .OR. rightFull .OR. ;
            (node:JoinKind == FoxSelectJoinKind.Full .AND. targetFound)
        RETURN nullableLeft .OR. nullableRight

    PRIVATE STATIC METHOD IsUnmatchedRightJoinTargetInNode(node AS FoxSelectFromNode, ;
        targetSourceIndex AS INT, sourceRow AS LONG[], nullRecordNumbers AS LONG[]) AS LOGIC
        IF node == NULL .OR. node:Kind == FoxSelectFromNodeKind.Source
            RETURN FALSE
        ENDIF
        IF node:JoinKind == FoxSelectJoinKind.Right .AND. ;
           JoinNodeContainsSource(node:RightNode, targetSourceIndex) .AND. ;
           JoinNodeIsNullExtended(node:LeftNode, sourceRow, nullRecordNumbers)
            RETURN TRUE
        ENDIF
        RETURN IsUnmatchedRightJoinTargetInNode(node:LeftNode, targetSourceIndex, sourceRow, nullRecordNumbers) .OR. ;
               IsUnmatchedRightJoinTargetInNode(node:RightNode, targetSourceIndex, sourceRow, nullRecordNumbers)

    PRIVATE STATIC METHOD JoinNodeContainsSource(node AS FoxSelectFromNode, sourceIndex AS INT) AS LOGIC
        IF node == NULL
            RETURN FALSE
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            RETURN node:LeafIndex == sourceIndex
        ENDIF
        RETURN JoinNodeContainsSource(node:LeftNode, sourceIndex) .OR. ;
               JoinNodeContainsSource(node:RightNode, sourceIndex)

    PRIVATE STATIC METHOD JoinNodeIsNullExtended(node AS FoxSelectFromNode, sourceRow AS LONG[], ;
        nullRecordNumbers AS LONG[]) AS LOGIC
        IF node == NULL
            RETURN TRUE
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            LOCAL nullRecord AS LONG
            IF nullRecordNumbers == NULL
                RETURN FALSE
            ENDIF
            nullRecord := nullRecordNumbers[node:LeafIndex + 1]
            RETURN nullRecord > 0 .AND. sourceRow[node:LeafIndex + 1] == nullRecord
        ENDIF
        RETURN JoinNodeIsNullExtended(node:LeftNode, sourceRow, nullRecordNumbers) .AND. ;
               JoinNodeIsNullExtended(node:RightNode, sourceRow, nullRecordNumbers)

    PRIVATE STATIC METHOD CleanupUpdateOuterSources(outerAliases AS List<STRING>, ;
        outerPaths AS List<STRING>) AS VOID
        IF outerAliases != NULL
            FOREACH VAR aliasName IN outerAliases
                IF Used(aliasName)
                    DbCloseArea(aliasName)
                ENDIF
            NEXT
        ENDIF
        IF outerPaths != NULL
            FOREACH VAR path IN outerPaths
                SqlTableFiles.DeleteTableFiles(path)
            NEXT
        ENDIF
        RETURN

END CLASS

END NAMESPACE
