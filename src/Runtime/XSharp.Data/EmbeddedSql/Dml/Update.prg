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

    PRIVATE STATIC METHOD PrepareUpdatePlan(updateContext AS FoxUpdateContext, ;
        targetInfo AS SqlDmlTargetInfo, aliases AS Dictionary<STRING,STRING>, ;
        hasVolatileExpressions AS LOGIC, sources AS SqlDmlSources) AS SqlUpdatePlan
        VAR nullExtendedTables := sources?:OuterState?:NullExtendedTables
        VAR plan := SqlUpdatePlan{aliases, hasVolatileExpressions, updateContext:WhereClause, nullExtendedTables}
        VAR evaluationContext := SqlDmlPredicate.DmlEvaluationContext(plan, IIF(sources == NULL, targetInfo:Target, NULL))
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
                THROW SqlColumnValidation.MissingColumn(assignment:ColumnName)
            ENDIF
            assignment:Field := RuntimeState.Workareas:CurrentWorkarea:GetField((INT)pos)
            IF analysis:ContainsSubquery
                SqlColumnValidation.ValidateNestedSubqueries(expression, plan:OuterScope)
                assignment:NeedsSubqueryRefresh := SqlSubqueryPreparation.PrepareExpression(expression, plan:OuterScope, ;
                    SqlSubqueryPreparationMode.DeferCorrelated, plan:SubqueryResults)
                IF analysis:ScalarSubquery != NULL
                    VAR result := plan:SubqueryResults:GetRequired(analysis:ScalarSubquery, "Scalar")
                    IF assignment:NeedsSubqueryRefresh .OR. result:Strategy:ScalarEvaluator != NULL
                        // Resolve even a decorrelated probe against the original key. The
                        // remaining SET expression still reads fields in assignment order.
                        plan:SetScalar := analysis:ScalarSubquery
                        plan:SetResult := result
                        plan:SetEvaluator := result:Strategy:TakeScalarEvaluator()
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
        SqlDmlPredicate.PrepareDmlWhere(updateContext:WhereClause, plan, evaluationContext, setSubqueryCount > 0)
        RETURN plan

    PRIVATE STATIC METHOD PrepareUpdateScalar(plan AS SqlUpdatePlan) AS VOID
        IF plan:SetEvaluator != NULL
            plan:SetResult:Value := plan:SetEvaluator:Evaluate()
        ELSEIF plan:SetScalar != NULL
            SqlSubqueryPreparation.PrepareSubquery(plan:SetScalar, plan:OuterScope, SqlSubqueryPreparationMode.RefreshCorrelated, plan:SubqueryResults)
        ENDIF
        RETURN

    // Cardinality errors on qualifying rows precede writes. Do not look ahead
    // when an intervening callback or source edit can change the next match.
    PRIVATE STATIC METHOD CanPrepareUpdateMatches(plan AS SqlUpdatePlan, target AS IRdd, sources AS SqlDmlSources) AS LOGIC
        VAR scalar := plan:SetScalar ?? IIF(plan:HasCorrelatedSubquery, plan:WhereFacts:ScalarSubquery, NULL)
        IF scalar == NULL .OR. plan:OuterScope:HasVolatileExpressions .OR. !SqlDmlPredicate.StableDmlTarget(target)
            RETURN FALSE
        ENDIF
        FOREACH VAR table IN scalar:Subquery:TableList
            IF !SqlSourceStability.CanBindFields(SqlWorkarea.TryGetRdd(table))
                RETURN FALSE
            ENDIF
        NEXT
        IF sources != NULL
            FOREACH VAR source IN sources:Rdds
                IF !SqlSourceStability.CanBindFields(source)
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD ApplyUpdateRows(whereClause AS SqlExpressionContext, ;
        targetInfo AS SqlDmlTargetInfo, sources AS SqlDmlSources, ;
        aliases AS Dictionary<STRING,STRING>, plan AS SqlUpdatePlan) AS LONG
        VAR matcher := PrepareDmlTargets(whereClause, targetInfo, sources, aliases, plan)
        IF matcher:Count == 0
            RETURN 0
        ENDIF
        VAR targetRdd := matcher:Target
        USING VAR matches := IIF(CanPrepareUpdateMatches(plan, targetRdd, sources), SqlUpdateMatches{}, NULL)
        VAR saved := IIF(matches == NULL, SqlRecordPosition{}, SqlRecordPosition{targetRdd})
        LOCAL updatedCount := 0 AS LONG
        TRY
            DO WHILE matcher:MoveNext()
                VAR targetRecord := matcher:Record
                SqlWriteTarget.Position(targetRdd, targetRecord)
                IF matches == NULL
                    ApplyUpdateAssignments(targetRdd, plan, FALSE)
                ELSE
                    VAR match := SqlUpdateMatch{}{Record := targetRecord}
                    IF plan:SetResult != NULL
                        TRY
                            PrepareUpdateScalar(plan)
                            match:Scalar := plan:SetResult:Value
                        CATCH failure AS Exception WHEN !(failure IS SqlProjectionError) .AND. SqlSubqueryPreparation.IsSubqueryCalculationError(failure)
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
                        plan:SetResult:RestoreScalar(pending:Scalar, pending:Failure == NULL)
                    ENDIF
                    ApplyUpdateAssignments(targetRdd, plan, TRUE, pending:Failure)
                NEXT
            ENDIF
            IF sources == NULL .OR. matches != NULL
                matcher:Finish()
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
                    SqlSubqueryPreparation.PrepareExpression(assignment:Expression, plan:OuterScope, ;
                        SqlSubqueryPreparationMode.RefreshCorrelated, plan:SubqueryResults)
                ENDIF
                VAR value := assignment:ValuePlan:Value()
                SqlWriteTarget.Check(targetRdd, record)
                VAR converted := SqlAssignmentConversion.SingleValue(assignment:Field, value)
                SqlAssignmentConversion.CheckMemo(targetRdd, assignment:Field, converted)
                __FieldSet(assignment:ColumnName, SqlValue.FromField(converted))
                SqlWriteTarget.Check(targetRdd, record)
            NEXT
        })
        RETURN

END CLASS

END NAMESPACE
