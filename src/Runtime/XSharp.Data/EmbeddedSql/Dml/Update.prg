// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlUpdateAssignment
    INTERNAL ColumnName AS STRING
    INTERNAL Field AS RddFieldInfo
    INTERNAL Expression AS SqlExpressionContext
    INTERNAL Evaluator AS CODEBLOCK
    INTERNAL ValuePlan AS SqlExpressionPlan
    INTERNAL HasSubquery AS LOGIC
    INTERNAL NeedsSubqueryRefresh AS LOGIC
END CLASS

INTERNAL CLASS SqlUpdatePlan INHERIT SqlDmlPlan
    INTERNAL Assignments := List<SqlUpdateAssignment>{} AS List<SqlUpdateAssignment>

    INTERNAL CONSTRUCTOR(subqueryResults AS SqlSubqueryResultStore, outerScope AS SqlCorrelationScope)
        SUPER(subqueryResults, outerScope)
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

    INTERNAL STATIC METHOD ExecuteUpdate(sCommand AS STRING) AS LOGIC
        VAR parser := SQLParser.FromCommand(sCommand)
        IF !parser:ParseUpdateStatement(OUT VAR updateContext)
            THROW Error{"Could not parse UPDATE command: " + parser:Error} { SubCode := 10u }
        ENDIF
        USING VAR checkedReads := DbStatementReads.BeginCheckedReads()
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL sourceContext := updateContext:FromContext AS FoxSelectContext
        LOCAL derivedScope := SqlDerivedTableScope{sourceContext} AS SqlDerivedTableScope
        LOCAL sourceWorkAreaScope := SqlSourceWorkAreaScope{sourceContext, TRUE} AS SqlSourceWorkAreaScope

        VAR previousTally := RuntimeState.Tally
        LOCAL statementFailure := NULL AS Exception
        TRY
            VAR targetInfo := ResolveDmlTarget(updateContext:TableName, sourceContext, "UPDATE", TRUE)
            PrepareDmlSources(sourceContext, targetInfo, "UPDATE", "UPD", updateContext:WhereClause, ;
                derivedScope, sourceWorkAreaScope, ;
                OUT VAR executionContext, OUT VAR outerRuntimeState, OUT VAR aliases, OUT VAR sourceRows)

            VAR updatePlan := PrepareUpdatePlan(updateContext, targetInfo:TargetArea, aliases, outerRuntimeState?:NullExtendedTables)
            CheckWriteTarget(targetInfo:Target)
            LOCAL updatedCount AS LONG
            IF executionContext == NULL
                updatedCount := ApplySingleTableUpdate(updateContext:WhereClause, targetInfo:TargetArea, aliases, updatePlan)
            ELSE
                updatedCount := ApplyUpdateRows(updateContext, targetInfo, sourceRows, ;
                    executionContext, outerRuntimeState, aliases, updatePlan)
            ENDIF

            SetSqlTally(updatedCount)
            RETURN TRUE
        CATCH failure AS Exception
            RuntimeState.Tally := previousTally
            statementFailure := failure
            THROW
        FINALLY
            SqlEngine.ReleaseSqlSources(statementFailure, sourceWorkAreaScope, derivedScope, areaScope)
        END TRY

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

    PRIVATE STATIC METHOD PrepareUpdatePlan(updateContext AS FoxUpdateContext, ;
        targetArea AS STRING, aliases AS Dictionary<STRING,STRING>, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>) AS SqlUpdatePlan
        VAR subqueryResults := SqlSubqueryResultStore{}
        VAR outerScope := SqlCorrelationScope.Create(aliases, nullExtendedTables)
        VAR evaluationContext := SqlExpressionEvaluationContext{outerScope:AliasScope, NULL, subqueryResults, NULL, nullExtendedTables}
        VAR plan := SqlUpdatePlan{subqueryResults, outerScope}
        LOCAL setSubqueryCount := 0 AS INT

        DbSelectArea(targetArea)
        FOR LOCAL assignmentIndex := 0 AS INT TO updateContext:ColumnList:Count - 1
            VAR expression := updateContext:ValueList[assignmentIndex]
            VAR analysis := SqlExpressionAnalysis.Analyze(expression)
            VAR assignment := SqlUpdateAssignment{}
            assignment:ColumnName := updateContext:ColumnList[assignmentIndex]
            assignment:Expression := expression
            assignment:HasSubquery := analysis:ContainsSubquery
            plan:CanUseBitmap := plan:CanUseBitmap .AND. !analysis:ContainsPotentiallyVolatileOperation
            VAR pos := FieldPos(assignment:ColumnName)
            IF pos == 0
                THROW Error{"UPDATE target column not found: " + assignment:ColumnName}
            ENDIF
            assignment:Field := RuntimeState.Workareas:CurrentWorkarea:GetField((INT)pos)
            IF assignment:HasSubquery
                SqlEngine.ValidateNestedSubqueries(expression, outerScope)
                setSubqueryCount += analysis:SubqueryCount
                assignment:NeedsSubqueryRefresh := SqlEngine.PrepareSubqueryExpression(expression, outerScope, ;
                    SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults)
            ENDIF
            IF assignment:HasSubquery .OR. analysis:RequiresSqlValuePlan .OR. nullExtendedTables != NULL
                assignment:ValuePlan := SqlExpressionExecutor.CompileValue(expression, evaluationContext)
            ELSE
                VAR assignmentText := expression:ToResolvedString(outerScope:AliasScope)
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
        PrepareDmlWhere(updateContext:WhereClause, plan, evaluationContext, setSubqueryCount > 0)
        RETURN plan

    PRIVATE STATIC METHOD ApplySingleTableUpdate(whereClause AS SqlExpressionContext, targetArea AS STRING, ;
        aliases AS Dictionary<STRING,STRING>, plan AS SqlUpdatePlan) AS LONG
        VAR targetRdd := SqlWorkarea.GetRddRequired(targetArea, "UPDATE target")
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        LOCAL recordCount := (LONG)targetRdd:RecCount AS LONG
        IF recordCount == 0
            RETURN 0
        ENDIF
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        VAR candidates := DmlCandidates(targetRdd, whereClause, recordCount, aliases, plan)
        LOCAL updatedCount := 0 AS LONG
        LOCAL recordNumber := 0 AS LONG
        DO WHILE NextVisibleTarget(targetRdd, candidates, recordCount, respectDeleted, REF recordNumber)
            IF EvaluateDmlWhere(targetRdd, recordNumber, whereClause, plan)
                PositionDmlTarget(targetRdd, recordNumber)
                ApplyUpdateAssignments(targetRdd, plan)
                updatedCount++
            ENDIF
        ENDDO
        IF recordNumber > 0
            PositionDmlTarget(targetRdd, recordNumber)
        ENDIF
        RETURN updatedCount

    PRIVATE STATIC METHOD ApplyUpdateRows(updateContext AS FoxUpdateContext, ;
        targetInfo AS SqlDmlTargetInfo, sourceRows AS List<LONG[]>, ;
        executionContext AS FoxSelectContext, outerRuntimeState AS SqlOuterJoinRuntimeState, ;
        aliases AS Dictionary<STRING,STRING>, plan AS SqlUpdatePlan) AS LONG
        VAR targetRdd := SqlWorkarea.GetRddRequired(targetInfo:TargetArea, "UPDATE target")
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        LOCAL targetRowCount := (LONG)targetRdd:RecCount AS LONG
        IF targetRowCount <= 0
            RETURN 0
        ENDIF
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        VAR sources := BuildDmlSources(executionContext, sourceRows, targetInfo, updateContext:WhereClause, ;
            aliases, plan, outerRuntimeState)
        VAR candidates := DmlCandidates(targetRdd, updateContext:WhereClause, targetRowCount, aliases, plan, targetInfo)
        LOCAL updatedCount := 0 AS LONG
        LOCAL targetRecord := 0 AS LONG
        TRY
            DO WHILE NextVisibleTarget(targetRdd, candidates, targetRowCount, respectDeleted, REF targetRecord)
                IF MatchDmlSource(sources, targetRdd, targetRecord, updateContext:WhereClause, plan)
                    PositionDmlTarget(targetRdd, targetRecord)
                    ApplyUpdateAssignments(targetRdd, plan)
                    updatedCount++
                ENDIF
            ENDDO
        FINALLY
            outerRuntimeState?:ResetNullState()
        END TRY
        RETURN updatedCount

    PRIVATE STATIC METHOD ApplyUpdateAssignments(targetRdd AS IRdd, plan AS SqlUpdatePlan) AS VOID
        VAR record := (LONG)targetRdd:RecNo
        WriteDmlRecord(targetRdd, { =>
            FOREACH VAR assignment IN plan:Assignments
                LOCAL value AS USUAL
                IF assignment:NeedsSubqueryRefresh
                    SqlEngine.PrepareSubqueryExpression(assignment:Expression, plan:OuterScope, ;
                        SqlSubqueryPreparationMode.RefreshCorrelated, plan:SubqueryResults)
                ENDIF
                IF assignment:ValuePlan != NULL
                    value := assignment:ValuePlan:Value()
                ELSE
                    value := assignment:Evaluator:Eval()
                ENDIF
                CheckWriteTarget(targetRdd, record)
                VAR converted := SingleAssignmentValue(assignment:Field, value)
                __FieldSet(assignment:ColumnName, SqlValue.FromField(converted))
                CheckWriteTarget(targetRdd, record)
            NEXT
        })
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
