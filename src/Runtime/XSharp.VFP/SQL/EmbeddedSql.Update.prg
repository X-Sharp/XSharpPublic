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

INTERNAL CLASS SqlDmlTargetInfo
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
        LOCAL derivedScope := SqlDerivedTableScope{sourceContext} AS SqlDerivedTableScope
        LOCAL sourceWorkAreaScope := SqlSourceWorkAreaScope{sourceContext} AS SqlSourceWorkAreaScope

        TRY
            VAR targetInfo := ResolveDmlTarget(updateContext:TableName, sourceContext, "UPDATE", TRUE)
            PrepareDmlSources(sourceContext, targetInfo, "UPDATE", "UPD", updateContext:WhereClause, ;
                derivedScope, sourceWorkAreaScope, ;
                OUT VAR executionContext, OUT VAR outerRuntimeState, OUT VAR aliases, OUT VAR sourceRows)

            VAR updatePlan := PrepareUpdatePlan(updateContext, targetInfo:TargetArea, aliases, outerRuntimeState?:NullExtendedTables)
            LOCAL updatedCount AS LONG
            IF executionContext == NULL
                updatedCount := ApplySingleTableUpdate(updateContext:WhereClause, targetInfo:TargetArea, aliases, updatePlan)
            ELSE
                updatedCount := ApplyUpdateRows(updateContext, targetInfo, sourceRows, ;
                    executionContext, outerRuntimeState, aliases, updatePlan)
            ENDIF

            SetSqlTally(updatedCount)
            RETURN TRUE
        FINALLY
            sourceWorkAreaScope:Dispose()
            derivedScope:Dispose()
            areaScope:Restore()
        END TRY

    PRIVATE STATIC METHOD GetDmlSourceAlias(sourceContext AS FoxSelectContext, sourceIndex AS INT) AS STRING
        IF sourceContext:SourceAliases != NULL .AND. sourceIndex < sourceContext:SourceAliases:Count .AND. ;
           !String.IsNullOrEmpty(sourceContext:SourceAliases[sourceIndex])
            RETURN sourceContext:SourceAliases[sourceIndex]
        ENDIF
        RETURN (STRING)sourceContext:TableList[sourceIndex]

    PRIVATE STATIC METHOD ResolveDmlTarget(targetName AS STRING, sourceContext AS FoxSelectContext, ;
        commandName AS STRING, validateOuterJoinRules AS LOGIC) AS SqlDmlTargetInfo
        VAR info := SqlDmlTargetInfo{}
        info:TargetAlias := AllTrim(targetName)
        info:TargetArea := info:TargetAlias
        info:TargetSourceIndex := -1

        IF sourceContext == NULL
            RETURN info
        ENDIF
        IF String.IsNullOrEmpty(info:TargetAlias)
            IF sourceContext:TableList:Count != 1
                THROW Error{commandName + " without an explicit target requires exactly one source"}
            ENDIF
            VAR singleAlias := GetDmlSourceAlias(sourceContext, 0)
            IF sourceContext:DerivedTables:ContainsKey(singleAlias)
                THROW Error{"VFP " + commandName + " cannot target a derived table result"}
            ENDIF
            info:TargetAlias := singleAlias
            info:TargetArea := (STRING)sourceContext:TableList[0]
            info:TargetSourceIndex := 0
            RETURN info
        ENDIF
        IF !sourceContext:TableAliases:TryGetValue(info:TargetAlias, OUT VAR targetSourceName)
            RETURN info
        ENDIF
        IF sourceContext:DerivedTables:ContainsKey(info:TargetAlias)
            THROW Error{"VFP " + commandName + " cannot target a derived table result"}
        ENDIF

        info:TargetArea := targetSourceName
        FOR LOCAL sourceIndex := 0 AS INT TO sourceContext:TableList:Count - 1
            IF String.Equals(GetDmlSourceAlias(sourceContext, sourceIndex), info:TargetAlias, StringComparison.OrdinalIgnoreCase)
                info:TargetSourceIndex := sourceIndex
                EXIT
            ENDIF
        NEXT
        IF info:TargetSourceIndex < 0
            THROW Error{commandName + " target alias was not found in its FROM source list"}
        ENDIF

        IF validateOuterJoinRules
            ValidateUpdateTargetOuterJoinRules(sourceContext, info:TargetSourceIndex)
        ENDIF
        RETURN info

    PRIVATE STATIC METHOD ValidateUpdateTargetOuterJoinRules(sourceContext AS FoxSelectContext, ;
        targetSourceIndex AS INT) AS VOID
        IF sourceContext:HasNestedJoinGroups
            VAR targetNullable := IsUpdateTargetNullable(sourceContext:FromRoot, targetSourceIndex, ;
                FALSE, OUT VAR targetFound, OUT VAR targetInFullJoin)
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

    PRIVATE STATIC METHOD PrepareDmlSources(sourceContext AS FoxSelectContext, ;
        targetInfo AS SqlDmlTargetInfo, commandName AS STRING, derivedPrefix AS STRING, ;
        whereClause AS SqlExpressionContext, derivedScope AS SqlDerivedTableScope, ;
        sourceWorkAreaScope AS SqlSourceWorkAreaScope, ;
        executionContext OUT FoxSelectContext, outerRuntimeState OUT SqlOuterJoinRuntimeState, ;
        aliases OUT Dictionary<STRING,STRING>, sourceRows OUT List<LONG[]>) AS VOID
        executionContext := NULL
        outerRuntimeState := NULL
        aliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
        sourceRows := List<LONG[]>{}

        IF !OpenArea(targetInfo:TargetArea)
            THROW Error{"Could not open " + commandName + " target table: " + targetInfo:TargetArea}
        ENDIF
        aliases[targetInfo:TargetAlias] := targetInfo:TargetArea

        IF sourceContext == NULL
            RETURN
        ENDIF

        derivedScope:Materialize(derivedPrefix, FALSE, ;
            { query => ExpandDatabaseViews(query, HashSet<STRING>{StringComparer.OrdinalIgnoreCase}) }, ;
            commandName + " derived table did not produce a result cursor")

        LOCAL reservedWorkAreas := IIF(targetInfo:TargetSourceIndex < 0, <STRING>{targetInfo:TargetArea}, NULL) AS IEnumerable<STRING>
        sourceWorkAreaScope:OpenDuplicateSources(reservedWorkAreas, targetInfo:TargetSourceIndex)

        FOR LOCAL sourceIndex := 0 AS INT TO sourceContext:TableList:Count - 1
            VAR sourceName := (STRING)sourceContext:TableList[sourceIndex]
            IF !OpenArea(sourceName)
                THROW Error{"Could not open " + commandName + " source table: " + sourceName}
            ENDIF
        NEXT

        FOREACH VAR aliasEntry IN sourceContext:TableAliases
            aliases[aliasEntry:Key] := aliasEntry:Value
        NEXT
        IF targetInfo:TargetSourceIndex >= 0
            targetInfo:TargetArea := sourceContext:TableAliases[targetInfo:TargetAlias]
            aliases[targetInfo:TargetAlias] := targetInfo:TargetArea
        ENDIF

        // Single-table statements (including aliased single-table FROM target t) use the fast single-table path.
        IF sourceContext:TableList:Count == 1 .AND. targetInfo:TargetSourceIndex == 0
            RETURN
        ENDIF

        executionContext := sourceContext
        IF HasOuterJoin(sourceContext)
            outerRuntimeState := CreateOuterJoinRuntimeState(sourceContext, targetInfo:TargetSourceIndex, NULL)
        ENDIF

        LOCAL previousWhere := executionContext:WhereClause AS SqlExpressionContext
        TRY
            IF whereClause != NULL .AND. previousWhere == NULL .AND. ;
               (targetInfo:TargetSourceIndex >= 0 .OR. !SqlExpressionAnalysis.Analyze(whereClause):ContainsSubquery)
                executionContext:WhereClause := whereClause
            ENDIF
            sourceRows := BuildLeftJoinRows(executionContext, TRUE, outerRuntimeState)
        FINALLY
            executionContext:WhereClause := previousWhere
        END TRY
        RETURN

    PRIVATE STATIC METHOD PrepareUpdatePlan(updateContext AS FoxUpdateContext, ;
        targetArea AS STRING, aliases AS Dictionary<STRING,STRING>, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>) AS SqlUpdatePlan
        VAR subqueryResults := SqlSubqueryResultStore{}
        VAR evaluationContext := SqlExpressionEvaluationContext{aliases, NULL, subqueryResults, NULL, nullExtendedTables}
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
                    SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults, nullExtendedTables)
            ENDIF
            IF assignment:HasSubquery .OR. analysis:ContainsBetweenFunction .OR. nullExtendedTables != NULL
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
                    SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults, nullExtendedTables)
            ENDIF
            plan:CanUseBitmap := plan:CanUseBitmap .AND. !plan:WhereNeedsSubqueryRefresh .AND. ;
                IsSafeForOuterBitmapPruning(updateContext:WhereClause, aliases, subqueryResults)
            plan:WherePlan := SqlExpressionExecutor.CompilePredicate(updateContext:WhereClause, evaluationContext)
        ENDIF
        RETURN plan

    PRIVATE STATIC METHOD ApplySingleTableUpdate(whereClause AS SqlExpressionContext, targetArea AS STRING, ;
        aliases AS Dictionary<STRING,STRING>, plan AS SqlUpdatePlan) AS LONG
        VAR targetRdd := SqlWorkarea.GetRddRequired(targetArea, "UPDATE target")
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        LOCAL recordCount := (LONG)targetRdd:RecCount AS LONG
        IF recordCount == 0
            RETURN 0
        ENDIF
        LOCAL finalRecord := (LONG)targetRdd:RecNo AS LONG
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
            IF PositionVisibleSqlRecord(targetRdd, recordNumber, respectDeleted)
                SqlWorkarea.SelectAreaFast(targetRdd:Area)
                IF EvaluateUpdateWhere(whereClause, aliases, plan)
                    SqlWorkarea.SelectAreaFast(targetRdd:Area)
                    ApplyUpdateAssignments(plan:Assignments, aliases, plan:SubqueryResults)
                    updatedCount++
                    finalRecord := recordNumber
                ENDIF
            ENDIF
            recordNumber++
        ENDDO
        IF (LONG)targetRdd:RecNo != finalRecord
            targetRdd:GoTo((DWORD)finalRecord)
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
        targetInfo AS SqlDmlTargetInfo, sourceRows AS List<LONG[]>, ;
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

        VAR targetRdd := SqlWorkarea.GetRddRequired(targetArea, "UPDATE target")
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        LOCAL targetRowCount := (LONG)targetRdd:RecCount AS LONG
        IF targetRowCount <= 0
            RETURN 0
        ENDIF

        VAR sourceRdds := IIF(executionContext != NULL, SqlWorkarea.ResolveRdds(executionContext:TableList), NULL)
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        VAR hashLookup := TryCreateDmlSourceLookup(updateContext:WhereClause, targetInfo, ;
            executionContext, sourceRows, aliases, plan:CanUseBitmap)
        FOR LOCAL targetRecord := 1 AS LONG TO targetRowCount
            IF !PositionVisibleSqlRecord(targetRdd, targetRecord, respectDeleted)
                LOOP
            ENDIF
            IF hashLookup != NULL
                VAR firstSourceRdd := sourceRdds[1]
                FOREACH VAR sourceRecord IN hashLookup:FindMatches()
                    firstSourceRdd:GoTo((DWORD)sourceRecord)
                    IF TryApplyUpdateRow(targetRdd, targetRecord, updateContext:WhereClause, aliases, plan)
                        updatedCount++
                        EXIT
                    ENDIF
                NEXT
                LOOP
            ENDIF
            LOCAL candidateRows := sourceRows AS List<LONG[]>
            IF sourceRowsByTarget != NULL
                candidateRows := IIF(sourceRowsByTarget:TryGetValue(targetRecord, OUT VAR targetRows), targetRows, NULL)
            ENDIF

            IF candidateRows != NULL
                FOR LOCAL sourceRowIndex := 0 AS INT TO candidateRows:Count - 1
                    VAR sourceRow := candidateRows[sourceRowIndex]
                    IF targetSourceIndex >= 0 .AND. executionContext != NULL .AND. ;
                       IsUnmatchedRightJoinTarget(executionContext, targetSourceIndex, sourceRow)
                        LOOP
                    ENDIF

                    IF executionContext != NULL
                        PositionJoinSources(executionContext:TableList, sourceRdds, sourceRow, outerRuntimeState)
                    ENDIF
                    IF TryApplyUpdateRow(targetRdd, targetRecord, updateContext:WhereClause, aliases, plan, outerRuntimeState?:NullExtendedTables)
                        updatedCount++
                        EXIT
                    ENDIF
                NEXT
            ENDIF
        NEXT
        outerRuntimeState?:ResetNullState()
        RETURN updatedCount

    PRIVATE STATIC METHOD TryApplyUpdateRow(targetRdd AS IRdd, targetRecord AS LONG, ;
        whereClause AS SqlExpressionContext, aliases AS Dictionary<STRING,STRING>, plan AS SqlUpdatePlan, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>) AS LOGIC
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        IF (LONG)targetRdd:RecNo != targetRecord
            targetRdd:GoTo((DWORD)targetRecord)
        ENDIF
        IF !EvaluateUpdateWhere(whereClause, aliases, plan, nullExtendedTables)
            RETURN FALSE
        ENDIF
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        IF (LONG)targetRdd:RecNo != targetRecord
            targetRdd:GoTo((DWORD)targetRecord)
        ENDIF
        ApplyUpdateAssignments(plan:Assignments, aliases, plan:SubqueryResults, nullExtendedTables)
        RETURN TRUE

    PRIVATE STATIC METHOD TryCreateDmlSourceLookup(whereClause AS SqlExpressionContext, ;
        targetInfo AS SqlDmlTargetInfo, executionContext AS FoxSelectContext, sourceRows AS List<LONG[]>, ;
        aliases AS Dictionary<STRING,STRING>, canUseBitmap AS LOGIC) AS SqlJoinHashLookup
        IF whereClause == NULL .OR. targetInfo:TargetSourceIndex >= 0 .OR. executionContext:TableList:Count != 1 .OR. ;
           sourceRows:Count == 0 .OR. !canUseBitmap .OR. !RuntimeState.Optimize .OR. !SqlOptimizationsEnabled()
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
        aliases AS Dictionary<STRING,STRING>, plan AS SqlUpdatePlan, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>) AS LOGIC
        IF whereClause == NULL
            RETURN TRUE
        ENDIF
        IF plan:WhereNeedsSubqueryRefresh
            PrepareSubqueryExpression(whereClause, aliases, SqlSubqueryPreparationMode.RefreshCorrelated, ;
                plan:SubqueryResults, nullExtendedTables)
        ENDIF
        RETURN plan:WherePlan:Evaluate() == SqlTriState.True

    PRIVATE STATIC METHOD ApplyUpdateAssignments(assignments AS IList<SqlUpdateAssignment>, ;
        aliases AS Dictionary<STRING,STRING>, subqueryResults AS SqlSubqueryResultStore, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>) AS VOID
        DbAutoLock()
        TRY
            FOREACH VAR assignment IN assignments
                LOCAL value AS USUAL
                IF assignment:NeedsSubqueryRefresh
                    PrepareSubqueryExpression(assignment:Expression, aliases, ;
                        SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults, nullExtendedTables)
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
        sourceRow AS LONG[]) AS LOGIC
        IF source:HasNestedJoinGroups
            RETURN IsUnmatchedRightJoinTargetInNode(source:FromRoot, targetSourceIndex, sourceRow)
        ENDIF
        FOR LOCAL joinIndex := 0 AS INT TO source:Joins:Count - 1
            IF source:Joins[joinIndex]:Kind != FoxSelectJoinKind.Right .OR. ;
               targetSourceIndex != joinIndex + 1
                LOOP
            ENDIF
            FOR LOCAL leftSourceIndex := 0 AS INT TO joinIndex
                IF sourceRow[leftSourceIndex + 1] != 0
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
            leftNullable, OUT VAR leftFound, OUT VAR leftFull) AS LOGIC
        LOCAL nullableRight := IsUpdateTargetNullable(node:RightNode, targetSourceIndex, ;
            rightNullable, OUT VAR rightFound, OUT VAR rightFull) AS LOGIC
        targetFound := leftFound .OR. rightFound
        targetInFullJoin := leftFull .OR. rightFull .OR. ;
            (node:JoinKind == FoxSelectJoinKind.Full .AND. targetFound)
        RETURN nullableLeft .OR. nullableRight

    PRIVATE STATIC METHOD IsUnmatchedRightJoinTargetInNode(node AS FoxSelectFromNode, ;
        targetSourceIndex AS INT, sourceRow AS LONG[]) AS LOGIC
        IF node == NULL .OR. node:Kind == FoxSelectFromNodeKind.Source
            RETURN FALSE
        ENDIF
        IF node:JoinKind == FoxSelectJoinKind.Right .AND. ;
           JoinNodeContainsSource(node:RightNode, targetSourceIndex) .AND. ;
           JoinNodeIsNullExtended(node:LeftNode, sourceRow)
            RETURN TRUE
        ENDIF
        RETURN IsUnmatchedRightJoinTargetInNode(node:LeftNode, targetSourceIndex, sourceRow) .OR. ;
               IsUnmatchedRightJoinTargetInNode(node:RightNode, targetSourceIndex, sourceRow)

    PRIVATE STATIC METHOD JoinNodeContainsSource(node AS FoxSelectFromNode, sourceIndex AS INT) AS LOGIC
        IF node == NULL
            RETURN FALSE
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            RETURN node:LeafIndex == sourceIndex
        ENDIF
        RETURN JoinNodeContainsSource(node:LeftNode, sourceIndex) .OR. ;
               JoinNodeContainsSource(node:RightNode, sourceIndex)

    PRIVATE STATIC METHOD JoinNodeIsNullExtended(node AS FoxSelectFromNode, sourceRow AS LONG[]) AS LOGIC
        IF node == NULL
            RETURN TRUE
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            RETURN sourceRow[node:LeafIndex + 1] == 0
        ENDIF
        RETURN JoinNodeIsNullExtended(node:LeftNode, sourceRow) .AND. ;
               JoinNodeIsNullExtended(node:RightNode, sourceRow)

END CLASS

END NAMESPACE
