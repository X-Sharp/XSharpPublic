// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.

USING System
USING System.Collections.Generic
USING System.Runtime.ExceptionServices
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
    INTERNAL ValuePlan AS SqlExpressionPlan
    INTERNAL NeedsSubqueryRefresh AS LOGIC
END CLASS

INTERNAL CLASS SqlUpdatePlan INHERIT SqlDmlPlan
    INTERNAL Assignments := List<SqlUpdateAssignment>{} AS List<SqlUpdateAssignment>
    INTERNAL SetScalar AS SqlSubqueryExpressionContext
    INTERNAL SetResult AS SqlSubqueryResult
    INTERNAL SetEvaluator AS SqlCorrelatedScalarEvaluator

    INTERNAL CONSTRUCTOR(aliases AS Dictionary<STRING,STRING>, hasVolatileExpressions AS LOGIC, ;
        whereClause AS SqlExpressionContext, nullExtendedTables AS Dictionary<STRING,LOGIC>)
        SUPER(aliases, hasVolatileExpressions, whereClause, nullExtendedTables)
        RETURN
END CLASS

INTERNAL STRUCTURE SqlUpdateMatch
    INTERNAL Record AS LONG
    INTERNAL SourceRow AS LONG[]
    INTERNAL Scalar AS USUAL
    INTERNAL Failure AS ExceptionDispatchInfo
END STRUCTURE

INTERNAL SEALED CLASS SqlUpdateMatches INHERIT SqlStoredRows<SqlUpdateMatch>
    // Preparation stops at the first assignment failure. Keep that exception
    // intact, including its stack, until the corresponding write is reached.
    PRIVATE _failure AS ExceptionDispatchInfo

    PROTECTED OVERRIDE METHOD Encode(item AS SqlUpdateMatch) AS USUAL[]
        VAR count := item:SourceRow?:Length ?? 0
        VAR values := USUAL[]{3 + count}
        values[1] := item:Record
        values[2] := item:Scalar
        values[3] := item:Failure != NULL
        IF item:Failure != NULL
            SELF:_failure := item:Failure
        ENDIF
        FOR VAR i := 1 TO count
            values[i + 3] := item:SourceRow[i]
        NEXT
        RETURN values

    PROTECTED OVERRIDE METHOD Decode(values AS USUAL[]) AS SqlUpdateMatch
        VAR item := SqlUpdateMatch{}{Record := (LONG)values[1], Scalar := values[2]}
        IF (LOGIC)values[3]
            item:Failure := SELF:_failure
        ENDIF
        IF values:Length > 3
            item:SourceRow := LONG[]{values:Length - 3}
            FOR VAR i := 1 TO item:SourceRow:Length
                item:SourceRow[i] := (LONG)values[i + 3]
            NEXT
        ENDIF
        RETURN item
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

    INTERNAL STATIC METHOD ExecuteUpdate(sCommand AS STRING) AS LOGIC
        VAR parser := SQLParser.FromCommand(sCommand)
        IF !parser:ParseUpdateStatement(OUT VAR updateContext)
            THROW SqlErrors.Create(SqlErrorCode.SyntaxError, "Could not parse UPDATE command: " + parser:Error)
        ENDIF
        RETURN ExecuteDml(updateContext, NULL)

    PRIVATE STATIC METHOD ExecuteUpdatePlan(updateContext AS FoxUpdateContext, targetInfo AS SqlDmlTargetInfo, ;
        sources AS SqlDmlSources, aliases AS Dictionary<STRING,STRING>, hasVolatileExpressions AS LOGIC) AS LONG
        VAR plan := PrepareUpdatePlan(updateContext, targetInfo, aliases, hasVolatileExpressions, sources)
        SqlWriteTarget.Check(targetInfo:Target)
        RETURN ApplyUpdateRows(updateContext:WhereClause, targetInfo, sources, aliases, plan)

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
        targetInfo AS SqlDmlTargetInfo, aliases AS Dictionary<STRING,STRING>, ;
        hasVolatileExpressions AS LOGIC, sources AS SqlDmlSources) AS SqlUpdatePlan
        VAR nullExtendedTables := sources?:OuterState?:NullExtendedTables
        VAR plan := SqlUpdatePlan{aliases, hasVolatileExpressions, updateContext:WhereClause, nullExtendedTables}
        VAR evaluationContext := DmlEvaluationContext(plan, IIF(sources == NULL, targetInfo:Target, NULL))
        // A subquery in a later assignment also prevents binding earlier operands.
        VAR facts := SqlExpressionFacts[]{updateContext:ColumnList:Count}
        LOCAL setSubqueryCount := 0 AS INT
        FOR VAR i := 1 TO facts:Length
            facts[i] := SqlExpressionAnalysis.Analyze(updateContext:ValueList[i - 1])
            setSubqueryCount += facts[i]:SubqueryCount
        NEXT
        IF setSubqueryCount > 0
            evaluationContext:DirectFieldScope := NULL
        ENDIF

        DbSelectArea(targetInfo:TargetArea)
        FOR LOCAL assignmentIndex := 0 AS INT TO updateContext:ColumnList:Count - 1
            VAR expression := updateContext:ValueList[assignmentIndex]
            VAR analysis := facts[assignmentIndex + 1]
            VAR assignment := SqlUpdateAssignment{}
            assignment:ColumnName := updateContext:ColumnList[assignmentIndex]
            assignment:Expression := expression
            VAR pos := FieldPos(assignment:ColumnName)
            IF pos == 0
                THROW MissingColumn(assignment:ColumnName)
            ENDIF
            assignment:Field := RuntimeState.Workareas:CurrentWorkarea:GetField((INT)pos)
            IF analysis:ContainsSubquery
                SqlEngine.ValidateNestedSubqueries(expression, plan:OuterScope)
                assignment:NeedsSubqueryRefresh := SqlEngine.PrepareSubqueryExpression(expression, plan:OuterScope, ;
                    SqlSubqueryPreparationMode.DeferCorrelated, plan:SubqueryResults)
                IF analysis:ScalarSubquery != NULL
                    VAR result := plan:SubqueryResults:GetRequired(analysis:ScalarSubquery, "Scalar")
                    IF assignment:NeedsSubqueryRefresh .OR. result:Strategy:ScalarEvaluator != NULL
                        // Resolve even a decorrelated probe against the original key. The
                        // remaining SET expression still reads fields in assignment order.
                        plan:SetScalar := analysis:ScalarSubquery
                        plan:SetResult := result
                        plan:SetEvaluator := result:Strategy:ScalarEvaluator
                        result:Strategy:ScalarEvaluator := NULL
                        assignment:NeedsSubqueryRefresh := FALSE
                    ENDIF
                ENDIF
            ENDIF
            assignment:ValuePlan := SqlExpressionExecutor.CompileValue(expression, evaluationContext, analysis)
            plan:Assignments:Add(assignment)
        NEXT

        IF setSubqueryCount > 1
            THROW Error{"VFP UPDATE supports at most one subquery in the SET list"}
        ENDIF
        PrepareDmlWhere(updateContext:WhereClause, plan, evaluationContext, setSubqueryCount > 0)
        RETURN plan

    PRIVATE STATIC METHOD PrepareUpdateScalar(plan AS SqlUpdatePlan) AS VOID
        IF plan:SetEvaluator != NULL
            plan:SetResult:Value := plan:SetEvaluator:Evaluate()
        ELSEIF plan:SetScalar != NULL
            PrepareScalarSubquery(plan:SetScalar, plan:OuterScope, SqlSubqueryPreparationMode.RefreshCorrelated, plan:SubqueryResults)
        ENDIF
        RETURN

    // Cardinality errors on qualifying rows precede writes. Do not look ahead
    // when an intervening callback or source edit can change the next match.
    PRIVATE STATIC METHOD CanPrepareUpdateMatches(plan AS SqlUpdatePlan, target AS IRdd, sources AS SqlDmlSources) AS LOGIC
        VAR scalar := plan:SetScalar ?? IIF(plan:HasCorrelatedSubquery, plan:WhereFacts:ScalarSubquery, NULL)
        IF scalar == NULL .OR. plan:OuterScope:HasVolatileExpressions .OR. !StableDmlTarget(target)
            RETURN FALSE
        ENDIF
        FOREACH VAR table IN scalar:Subquery:TableList
            IF !CanBindSubquerySource(SqlWorkarea.TryGetRdd(table))
                RETURN FALSE
            ENDIF
        NEXT
        IF sources != NULL
            FOREACH VAR source IN sources:Rdds
                IF !CanBindSubquerySource(source)
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD ApplyUpdateRows(whereClause AS SqlExpressionContext, ;
        targetInfo AS SqlDmlTargetInfo, sources AS SqlDmlSources, ;
        aliases AS Dictionary<STRING,STRING>, plan AS SqlUpdatePlan) AS LONG
        VAR targetRdd := SqlWorkarea.GetRddRequired(targetInfo:TargetArea, "UPDATE target")
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        LOCAL targetRowCount := (LONG)targetRdd:RecCount AS LONG
        IF targetRowCount <= 0
            RETURN 0
        ENDIF
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        VAR candidates := IIF(sources == NULL, DmlCandidates(targetRdd, whereClause, targetRowCount, aliases, plan), ;
            JoinedDmlCandidates(sources, targetInfo, whereClause, aliases, plan, targetRowCount))
        USING VAR matches := IIF(CanPrepareUpdateMatches(plan, targetRdd, sources), SqlUpdateMatches{}, NULL)
        VAR saved := IIF(matches == NULL, SqlRecordPosition{}, SqlRecordPosition{targetRdd})
        LOCAL updatedCount := 0 AS LONG
        LOCAL targetRecord := 0 AS LONG
        TRY
            DO WHILE NextVisibleTarget(targetRdd, candidates, targetRowCount, respectDeleted, REF targetRecord)
                IF !IIF(sources == NULL, EvaluateDmlWhere(targetRdd, targetRecord, whereClause, plan), ;
                        MatchDmlSource(sources, targetRdd, targetRecord, whereClause, plan))
                    LOOP
                ENDIF
                SqlWriteTarget.Position(targetRdd, targetRecord)
                IF matches == NULL
                    ApplyUpdateAssignments(targetRdd, plan, FALSE)
                ELSE
                    VAR match := SqlUpdateMatch{}{Record := targetRecord}
                    IF plan:SetResult != NULL
                        TRY
                            PrepareUpdateScalar(plan)
                            match:Scalar := plan:SetResult:Value
                        CATCH failure AS Exception WHEN !(failure IS SqlProjectionError) .AND. IsSubqueryCalculationError(failure)
                            // Assignment errors belong to WriteRecord. Keep earlier writes and
                            // the original exception without evaluating the scalar twice.
                            match:Failure := ExceptionDispatchInfo.Capture(failure)
                        END TRY
                    ENDIF
                    IF sources != NULL
                        match:SourceRow := sources:MatchedRow ?? <LONG>{(LONG)sources:Rdds[1]:RecNo}
                    ENDIF
                    matches:Add(match)
                    IF match:Failure != NULL
                        EXIT
                    ENDIF
                ENDIF
                updatedCount++
            ENDDO
            IF matches != NULL
                saved := SqlRecordPosition{}
                FOREACH VAR pending IN matches
                    IF sources != NULL
                        SqlRowPosition.Restore(sources:Context:TableList, sources:Rdds, pending:SourceRow, sources:OuterState)
                    ENDIF
                    SqlWriteTarget.Position(targetRdd, pending:Record)
                    IF plan:SetResult != NULL
                        plan:SetResult:Value := pending:Scalar
                        plan:SetResult:Execution:IsPrepared := pending:Failure == NULL
                    ENDIF
                    ApplyUpdateAssignments(targetRdd, plan, TRUE, pending:Failure)
                NEXT
            ENDIF
            IF targetRecord > 0 .AND. (sources == NULL .OR. matches != NULL)
                SqlWriteTarget.Position(targetRdd, targetRecord)
            ENDIF
        FINALLY
            sources?:OuterState?:ResetNullState(sources:Context:TableList)
            IF saved:Rdd != NULL
                saved:RestoreIfChanged()
            ENDIF
        END TRY
        RETURN updatedCount

    PRIVATE STATIC METHOD ApplyUpdateAssignments(targetRdd AS IRdd, plan AS SqlUpdatePlan, ;
        prepared AS LOGIC, failure := NULL AS ExceptionDispatchInfo) AS VOID
        VAR record := (LONG)targetRdd:RecNo
        SqlWriteTarget.WriteRecord(targetRdd, { =>
            failure?:Throw()
            IF !prepared .AND. plan:SetScalar != NULL
                PrepareUpdateScalar(plan)
                SqlWriteTarget.Check(targetRdd, record)
            ENDIF
            FOREACH VAR assignment IN plan:Assignments
                IF assignment:NeedsSubqueryRefresh
                    SqlEngine.PrepareSubqueryExpression(assignment:Expression, plan:OuterScope, ;
                        SqlSubqueryPreparationMode.RefreshCorrelated, plan:SubqueryResults)
                ENDIF
                VAR value := assignment:ValuePlan:Value()
                SqlWriteTarget.Check(targetRdd, record)
                VAR converted := SingleAssignmentValue(assignment:Field, value)
                CheckMemoValue(targetRdd, assignment:Field, converted)
                __FieldSet(assignment:ColumnName, SqlValue.FromField(converted))
                SqlWriteTarget.Check(targetRdd, record)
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

        NullableJoinInputs(node:JoinKind, inheritedNullable, OUT VAR leftNullable, OUT VAR rightNullable)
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
