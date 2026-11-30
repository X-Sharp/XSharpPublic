//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.Data.Query
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.VFP

/// Three-valued SQL logic outcome.
INTERNAL ENUM SqlTriState
    MEMBER Unknown := -1
    MEMBER False := 0
    MEMBER True := 1
END ENUM

INTERNAL ENUM SqlExpressionPlanKind
    MEMBER Value := 0
    MEMBER Bool := 1
    MEMBER NotOp := 2
    MEMBER AndOp := 3
    MEMBER OrOp := 4
    MEMBER Compare := 5
    MEMBER Exists := 6
    MEMBER InOp := 7
    MEMBER Quantified := 8
    MEMBER IsNull := 9
    MEMBER FunctionCall := 10
    MEMBER Arithmetic := 11
    MEMBER Prefix := 12
END ENUM

/// Runtime result values for one subquery expression node during a single query execution.
INTERNAL CLASS SqlSubqueryResult
    INTERNAL HasRows AS LOGIC
    INTERNAL Value AS USUAL
    INTERNAL ResultFieldDefinition AS ARRAY
    INTERNAL Values AS IList<USUAL>
    INTERNAL IsPrepared AS LOGIC
END CLASS

/// Per-execution storage mapping parsed subquery AST nodes to their prepared runtime results,
/// keeping parsed AST nodes free of mutable execution state.
INTERNAL CLASS SqlSubqueryResultStore
    PRIVATE _results AS Dictionary<SqlSubqueryExpressionContext, SqlSubqueryResult>

    INTERNAL CONSTRUCTOR()
        SELF:_results := Dictionary<SqlSubqueryExpressionContext, SqlSubqueryResult>{}
        RETURN

    INTERNAL METHOD GetOrCreate(expression AS SqlSubqueryExpressionContext) AS SqlSubqueryResult
        LOCAL result AS SqlSubqueryResult
        IF !SELF:_results:TryGetValue(expression, OUT result)
            result := SqlSubqueryResult{}
            SELF:_results[expression] := result
        ENDIF
        RETURN result

    INTERNAL METHOD TryGet(expression AS SqlSubqueryExpressionContext, result OUT SqlSubqueryResult) AS LOGIC
        IF expression == NULL
            result := NULL
            RETURN FALSE
        ENDIF
        RETURN SELF:_results:TryGetValue(expression, OUT result)

    INTERNAL METHOD GetRequired(expression AS SqlSubqueryExpressionContext, kind AS STRING) AS SqlSubqueryResult
        LOCAL result AS SqlSubqueryResult
        IF expression != NULL .AND. SELF:_results:TryGetValue(expression, OUT result) .AND. result:IsPrepared
            RETURN result
        ENDIF
        THROW InvalidOperationException{kind + " subquery has not been prepared for execution"}
END CLASS

/// Facts gathered from one structured expression tree. Subquery SELECT bodies
/// are separate scopes; only the subquery's value expression is visited here.
INTERNAL CLASS SqlExpressionFacts
    INTERNAL SubqueryCount AS INT
    INTERNAL ContainsSubquery AS LOGIC
    INTERNAL ContainsScalarOrQuantifiedSubquery AS LOGIC
    INTERNAL ContainsNullSensitiveOperation AS LOGIC
    INTERNAL ContainsNegatedMembership AS LOGIC
    INTERNAL ContainsPotentiallyVolatileOperation AS LOGIC
END CLASS

INTERNAL STATIC CLASS SqlExpressionAnalysis
    INTERNAL STATIC METHOD Analyze(expression AS SqlExpressionContext) AS SqlExpressionFacts
        VAR facts := SqlExpressionFacts{}
        Visit(expression, facts, FALSE)
        RETURN facts

    PRIVATE STATIC METHOD Visit(expression AS SqlExpressionContext, facts AS SqlExpressionFacts, ;
        negated := FALSE AS LOGIC) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        LOCAL childNegated := negated AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR subquery
            facts:SubqueryCount++
            facts:ContainsSubquery := TRUE
            facts:ContainsPotentiallyVolatileOperation := TRUE
            IF subquery:IsScalar() .OR. subquery:IsQuantified()
                facts:ContainsScalarOrQuantifiedSubquery := TRUE
            ENDIF
            IF subquery:IsIn()
                facts:ContainsNullSensitiveOperation := TRUE
                IF negated
                    facts:ContainsNegatedMembership := TRUE
                ENDIF
            ENDIF
            childNegated := FALSE
        ELSEIF expression IS SqlCompareExpressionContext .OR. expression IS SqlLogicExpressionContext
            facts:ContainsNullSensitiveOperation := TRUE
            childNegated := FALSE
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            IF prefix:Op != NULL .AND. prefix:Op:Type == XTokenType.NOT
                facts:ContainsNullSensitiveOperation := TRUE
                childNegated := TRUE
            ENDIF
        ELSEIF expression IS SqlAggregateExpressionContext
            childNegated := FALSE
        ELSEIF expression IS SqlInListExpressionContext
            facts:ContainsNullSensitiveOperation := TRUE
            IF negated
                facts:ContainsNegatedMembership := TRUE
            ENDIF
            childNegated := FALSE
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            facts:ContainsPotentiallyVolatileOperation := TRUE
            IF functionCall:FunctionToken != NULL .AND. functionCall:FunctionToken:Type == XTokenType.INLIST
                facts:ContainsNullSensitiveOperation := TRUE
            ENDIF
            childNegated := FALSE
        ELSEIF expression IS SqlSimpleExpressionContext
            facts:ContainsPotentiallyVolatileOperation := TRUE
        ENDIF
        expression:ForEachChild({ child => Visit(child, facts, childNegated) })
        RETURN
END CLASS

/// Supplies expression rendering details and per-execution subquery results to
/// the SQL expression executor.
INTERNAL CLASS SqlExpressionEvaluationContext
    INTERNAL TableAliases AS IDictionary<STRING,STRING>
    INTERNAL GroupExpressionSourceResolver AS Func<SqlExpressionContext,STRING>
    INTERNAL SubqueryResults AS SqlSubqueryResultStore

    INTERNAL CONSTRUCTOR(tableAliases AS IDictionary<STRING,STRING>, ;
        groupExpressionSourceResolver := NULL AS Func<SqlExpressionContext,STRING>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore)
        SELF:TableAliases := tableAliases
        SELF:GroupExpressionSourceResolver := groupExpressionSourceResolver
        SELF:SubqueryResults := subqueryResults
        RETURN

    INTERNAL METHOD ResolveExpressionSource(expression AS SqlExpressionContext) AS STRING
        IF SELF:GroupExpressionSourceResolver != NULL
            RETURN SELF:GroupExpressionSourceResolver:Invoke(expression)
        ENDIF
        RETURN expression:ToResolvedString(SELF:TableAliases)
END CLASS

/// Compiles expression contexts into reusable value or predicate plans.
/// Query preparation, work-area positioning, and optimization stay with the caller.
INTERNAL STATIC CLASS SqlExpressionExecutor
    INTERNAL STATIC METHOD CompileValue(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS SqlExpressionPlan
        RETURN CompileOperand(expression, context)

    INTERNAL STATIC METHOD CompilePredicate(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS SqlExpressionPlan
        RETURN CompilePredicateNode(expression, context)

    INTERNAL STATIC METHOD ContainsNullSensitiveExpression(expression AS SqlExpressionContext) AS LOGIC
        RETURN SqlExpressionAnalysis.Analyze(expression):ContainsNullSensitiveOperation

    PRIVATE STATIC METHOD CompileOperand(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS SqlExpressionPlan
        IF expression IS SqlSubqueryExpressionContext VAR scalar .AND. scalar:IsScalar()
            VAR scalarOperand := SqlExpressionPlan{}
            scalarOperand:Kind := SqlExpressionPlanKind.Value
            scalarOperand:Subquery := scalar
            scalarOperand:SubqueryResults := context:SubqueryResults
            RETURN scalarOperand
        ENDIF
        VAR facts := SqlExpressionAnalysis.Analyze(expression)
        IF facts:ContainsNullSensitiveOperation .OR. facts:ContainsSubquery
            RETURN CompilePredicateNode(expression, context)
        ENDIF
        LOCAL source := context:ResolveExpressionSource(expression) AS STRING
        VAR operand := SqlExpressionPlan{}
        operand:Kind := SqlExpressionPlanKind.Value
        operand:ValueBlock := MCompile(source)
        IF operand:ValueBlock == NULL
            THROW Error{"Could not compile SQL expression operand: " + source}
        ENDIF
        RETURN operand

    PRIVATE STATIC METHOD CompileFunctionEvaluator(functionToken AS XToken, argumentCount AS INT) AS CODEBLOCK
        IF functionToken == NULL
            RETURN NULL
        ENDIF
        VAR parameters := StringBuilder{}
        VAR invocation := StringBuilder{}
        FOR LOCAL argumentIndex := 1 AS INT TO argumentCount
            IF argumentIndex > 1
                parameters:Append(", ")
                invocation:Append(", ")
            ENDIF
            VAR argumentName := "__sqlArg" + argumentIndex:ToString()
            parameters:Append(argumentName)
            invocation:Append(argumentName)
        NEXT
        VAR source := "{|" + parameters:ToString() + "| " + functionToken:Text + ;
            "(" + invocation:ToString() + ")}"
        TRY
            RETURN MCompile(source)
        CATCH AS Exception
            // Keep the row-time compiler as a fallback if this macro cannot be
            // prepared in the current runtime context.
            RETURN NULL
        END TRY

    PRIVATE STATIC METHOD CompileOperationEvaluator(operatorToken AS XToken, unary AS LOGIC) AS CODEBLOCK
        IF operatorToken == NULL
            RETURN NULL
        ENDIF
        VAR source := StringBuilder{}
        source:Append("{|__sqlLeft")
        IF !unary
            source:Append(", __sqlRight")
        ENDIF
        source:Append("| ")
        IF unary
            source:Append(operatorToken:Text)
            source:Append("__sqlLeft")
        ELSE
            source:Append("__sqlLeft ")
            source:Append(operatorToken:Text)
            source:Append(" __sqlRight")
        ENDIF
        source:Append("}")
        TRY
            RETURN MCompile(source:ToString())
        CATCH AS Exception
            // Keep the row-time compiler as a fallback if this macro cannot be
            // prepared in the current runtime context.
            RETURN NULL
        END TRY

    PRIVATE STATIC METHOD CompilePredicateNode(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS SqlExpressionPlan
        VAR node := SqlExpressionPlan{}
        node:SubqueryResults := context:SubqueryResults
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN CompilePredicateNode(paren:Expr, context)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op:Type == XTokenType.NOT
            node:Kind := SqlExpressionPlanKind.NotOp
            node:Left := CompilePredicateNode(prefix:Expr, context)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression
            IF logicExpression:Op:Type == XTokenType.AND
                node:Kind := SqlExpressionPlanKind.AndOp
            ELSEIF logicExpression:Op:Type == XTokenType.OR
                node:Kind := SqlExpressionPlanKind.OrOp
            ELSE
                THROW Error{"Unsupported logical operator in scalar subquery predicate"}
            ENDIF
            node:Left := CompilePredicateNode(logicExpression:Left, context)
            node:Right := CompilePredicateNode(logicExpression:Right, context)
        ELSEIF expression IS SqlCompareExpressionContext VAR comparison
            node:Kind := SqlExpressionPlanKind.Compare
            node:Op := comparison:Op:Type
            node:Left := CompileOperand(comparison:Left, context)
            node:Right := CompileOperand(comparison:Right, context)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR existsExpression .AND. existsExpression:IsExists()
            node:Kind := SqlExpressionPlanKind.Exists
            node:Subquery := existsExpression
        ELSEIF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            node:Kind := SqlExpressionPlanKind.InOp
            node:Subquery := inExpression
            node:Negated := inExpression:IsNegated
            node:Left := CompileOperand(inExpression:ValueExpression, context)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR quantifiedExpression .AND. quantifiedExpression:IsQuantified()
            node:Kind := SqlExpressionPlanKind.Quantified
            node:Subquery := quantifiedExpression
            node:Op := quantifiedExpression:Op:Type
            node:Left := CompileOperand(quantifiedExpression:ValueExpression, context)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            node:Kind := SqlExpressionPlanKind.Bool
            node:Subquery := scalarExpression
        ELSEIF expression IS SqlInListExpressionContext VAR inList
            node:Kind := SqlExpressionPlanKind.InOp
            node:Negated := inList:IsNegated
            node:Left := CompileOperand(inList:ValueExpression, context)
            node:Items := List<SqlExpressionPlan>{inList:Items:Count}
            FOREACH VAR item IN inList:Items
                node:Items:Add(CompileOperand(item, context))
            NEXT
            node:InitializeArgumentBuffer(node:Items:Count)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            IF functionCall:FunctionToken:Type == XTokenType.ISNULL
                node:Kind := SqlExpressionPlanKind.IsNull
                node:Left := CompileOperand(functionCall:Exprs[0], context)
            ELSEIF functionCall:FunctionToken:Type == XTokenType.INLIST
                node:Kind := SqlExpressionPlanKind.InOp
                node:Left := CompileOperand(functionCall:Exprs[0], context)
                node:Items := List<SqlExpressionPlan>{functionCall:Exprs:Count - 1}
                FOR LOCAL itemIndex := 1 AS INT TO functionCall:Exprs:Count - 1
                    node:Items:Add(CompileOperand(functionCall:Exprs[itemIndex], context))
                NEXT
                node:InitializeArgumentBuffer(node:Items:Count)
            ELSE
                node:Kind := SqlExpressionPlanKind.FunctionCall
                node:FunctionToken := functionCall:FunctionToken
                node:Items := List<SqlExpressionPlan>{functionCall:Exprs:Count}
                FOREACH VAR argument IN functionCall:Exprs
                    node:Items:Add(CompileOperand(argument, context))
                NEXT
                node:InitializeArgumentBuffer(node:Items:Count)
                node:ValueEvaluator := CompileFunctionEvaluator(functionCall:FunctionToken, node:Items:Count)
            ENDIF
        ELSEIF expression IS SqlBinaryExpressionContext VAR arithmeticExpression
            node:Kind := SqlExpressionPlanKind.Arithmetic
            node:OperatorToken := arithmeticExpression:Op
            node:Left := CompileOperand(arithmeticExpression:Left, context)
            node:Right := CompileOperand(arithmeticExpression:Right, context)
            node:InitializeArgumentBuffer(2)
            node:ValueEvaluator := CompileOperationEvaluator(arithmeticExpression:Op, FALSE)
        ELSEIF expression IS SqlPrefixExpressionContext VAR valuePrefix
            node:Kind := SqlExpressionPlanKind.Prefix
            node:OperatorToken := valuePrefix:Op
            node:Left := CompileOperand(valuePrefix:Expr, context)
            node:InitializeArgumentBuffer(1)
            node:ValueEvaluator := CompileOperationEvaluator(valuePrefix:Op, TRUE)
        ELSEIF expression IS SqlNameExpressionContext .OR. expression IS SqlLiteralExpressionContext .OR. ;
               expression IS SqlSimpleExpressionContext
            node := CompileOperand(expression, context)
            node:Kind := SqlExpressionPlanKind.Bool
        ELSE
            THROW Error{"Unsupported predicate in WHERE containing a scalar subquery"}
        ENDIF
        RETURN node
END CLASS

INTERNAL CLASS SqlExpressionPlan
    INTERNAL Kind AS SqlExpressionPlanKind
    INTERNAL Op AS XTokenType
    INTERNAL OperatorToken AS XToken
    INTERNAL Left AS SqlExpressionPlan
    INTERNAL Right AS SqlExpressionPlan
    INTERNAL ValueBlock AS CODEBLOCK
    INTERNAL ValueEvaluator AS CODEBLOCK
    INTERNAL Subquery AS SqlSubqueryExpressionContext
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL Items AS List<SqlExpressionPlan>
    INTERNAL FunctionToken AS XToken
    INTERNAL Negated AS LOGIC
    PRIVATE _argBuffer AS USUAL[]

    INTERNAL METHOD InitializeArgumentBuffer(size AS INT) AS VOID
        SELF:_argBuffer := USUAL[]{size}
        RETURN

    INTERNAL METHOD Value() AS USUAL
        IF SELF:Subquery != NULL .AND. SELF:Subquery:IsScalar()
            VAR scalarValue := SELF:GetScalarValue()
            IF IsNil(scalarValue)
                RETURN USUAL{DBNull.Value}
            ENDIF
            RETURN scalarValue
        ENDIF
        IF SELF:ValueBlock != NULL
            RETURN SELF:ValueBlock:Eval()
        ENDIF
        SWITCH SELF:Kind
        CASE SqlExpressionPlanKind.Compare
        CASE SqlExpressionPlanKind.InOp
        CASE SqlExpressionPlanKind.NotOp
        CASE SqlExpressionPlanKind.AndOp
        CASE SqlExpressionPlanKind.OrOp
        CASE SqlExpressionPlanKind.Exists
        CASE SqlExpressionPlanKind.Quantified
            RETURN StateValue(SELF:Evaluate())
        CASE SqlExpressionPlanKind.IsNull
            RETURN IsUnknown(SELF:Left:Value())
        CASE SqlExpressionPlanKind.FunctionCall
            RETURN SELF:EvaluateFunction()
        CASE SqlExpressionPlanKind.Arithmetic
        CASE SqlExpressionPlanKind.Prefix
            RETURN SELF:EvaluateMacroOperation()
        END SWITCH
        RETURN NIL

    PRIVATE METHOD GetScalarValue() AS USUAL
        IF SELF:SubqueryResults != NULL
            RETURN SELF:SubqueryResults:GetRequired(SELF:Subquery, "Scalar"):Value
        ENDIF
        RETURN SELF:Subquery:Value

    PRIVATE METHOD GetExistsHasRows() AS LOGIC
        IF SELF:SubqueryResults != NULL
            RETURN SELF:SubqueryResults:GetRequired(SELF:Subquery, "EXISTS"):HasRows
        ENDIF
        RETURN SELF:Subquery:HasRows

    PRIVATE METHOD GetSubqueryValues(kind AS STRING) AS IList<USUAL>
        IF SELF:SubqueryResults != NULL
            RETURN SELF:SubqueryResults:GetRequired(SELF:Subquery, kind):Values
        ENDIF
        RETURN SELF:Subquery:Values

    INTERNAL STATIC METHOD IsUnknown(value AS USUAL) AS LOGIC
        RETURN IsNil(value) .OR. value:IsNull

    INTERNAL STATIC METHOD StateValue(state AS SqlTriState) AS USUAL
        IF state == SqlTriState.Unknown
            RETURN USUAL{DBNull.Value}
        ENDIF
        RETURN state == SqlTriState.True

    INTERNAL STATIC METHOD CompareValues(leftValue AS USUAL, rightValue AS USUAL, op AS XTokenType) AS SqlTriState
        IF IsUnknown(leftValue) .OR. IsUnknown(rightValue)
            RETURN SqlTriState.Unknown
        ENDIF
        LOCAL matches := FALSE AS LOGIC
        SWITCH op
        CASE XTokenType.EQ
            matches := leftValue = rightValue
        CASE XTokenType.EEQ
            matches := leftValue == rightValue
        CASE XTokenType.NEQ
            matches := leftValue != rightValue
        CASE XTokenType.LT
            matches := leftValue < rightValue
        CASE XTokenType.LTE
            matches := leftValue <= rightValue
        CASE XTokenType.GT
            matches := leftValue > rightValue
        CASE XTokenType.GTE
            matches := leftValue >= rightValue
        END SWITCH
        RETURN IIF(matches, SqlTriState.True, SqlTriState.False)

    INTERNAL STATIC METHOD MembershipState(candidate AS USUAL, values AS IList<USUAL>, negated AS LOGIC) AS SqlTriState
        IF values:Count == 0
            RETURN IIF(negated, SqlTriState.True, SqlTriState.False)
        ENDIF
        LOCAL hasNull := FALSE AS LOGIC
        LOCAL found := FALSE AS LOGIC
        FOREACH VAR value IN values
            IF IsUnknown(value)
                hasNull := TRUE
            ELSEIF !IsUnknown(candidate) .AND. candidate = value
                found := TRUE
            ENDIF
        NEXT
        IF IsUnknown(candidate)
            RETURN SqlTriState.Unknown
        ENDIF
        IF found
            RETURN IIF(negated, SqlTriState.False, SqlTriState.True)
        ENDIF
        IF hasNull
            RETURN SqlTriState.Unknown
        ENDIF
        RETURN IIF(negated, SqlTriState.True, SqlTriState.False)

    PRIVATE METHOD EvaluateFunction() AS USUAL
        IF SELF:FunctionToken == NULL
            THROW Error{"SQL function expression has no function token"}
        ENDIF
        IF SELF:ValueEvaluator != NULL
            VAR arguments := SELF:_argBuffer
            FOR LOCAL argumentIndex := 0 AS INT TO SELF:Items:Count - 1
                arguments[argumentIndex + 1] := SELF:Items[argumentIndex]:Value()
            NEXT
            RETURN SELF:ValueEvaluator:Eval(arguments)
        ENDIF
        VAR source := StringBuilder{}
        source:Append(SELF:FunctionToken:Text)
        source:Append("(")
        FOR LOCAL argumentIndex := 0 AS INT TO SELF:Items:Count - 1
            IF argumentIndex > 0
                source:Append(", ")
            ENDIF
            SqlExpressionContext.AppendLiteralValue(source, SELF:Items[argumentIndex]:Value())
        NEXT
        source:Append(")")
        LOCAL functionSource := source:ToString() AS STRING
        LOCAL functionEvalBlock := MCompile(functionSource) AS CODEBLOCK
        IF functionEvalBlock == NULL
            THROW Error{"Could not compile SQL function call: " + functionSource}
        ENDIF
        RETURN functionEvalBlock:Eval()

    PRIVATE METHOD EvaluateMacroOperation() AS USUAL
        IF SELF:ValueEvaluator != NULL
            VAR arguments := SELF:_argBuffer
            arguments[1] := SELF:Left:Value()
            IF SELF:Kind != SqlExpressionPlanKind.Prefix
                arguments[2] := SELF:Right:Value()
            ENDIF
            RETURN SELF:ValueEvaluator:Eval(arguments)
        ENDIF
        VAR source := StringBuilder{}
        IF SELF:Kind == SqlExpressionPlanKind.Prefix
            IF SELF:OperatorToken == NULL
                THROW Error{"SQL prefix expression has no operator token"}
            ENDIF
            source:Append(SELF:OperatorToken:Text)
            SqlExpressionContext.AppendLiteralValue(source, SELF:Left:Value())
        ELSE
            IF SELF:OperatorToken == NULL
                THROW Error{"SQL arithmetic expression has no operator token"}
            ENDIF
            SqlExpressionContext.AppendLiteralValue(source, SELF:Left:Value())
            source:Append(SELF:OperatorToken:Text)
            SqlExpressionContext.AppendLiteralValue(source, SELF:Right:Value())
        ENDIF
        LOCAL expressionSource := source:ToString() AS STRING
        LOCAL operationEvalBlock := MCompile(expressionSource) AS CODEBLOCK
        IF operationEvalBlock == NULL
            THROW Error{"Could not compile SQL expression: " + expressionSource}
        ENDIF
        RETURN operationEvalBlock:Eval()

    INTERNAL METHOD Evaluate() AS SqlTriState
        SWITCH SELF:Kind
        CASE SqlExpressionPlanKind.NotOp
            VAR state := SELF:Left:Evaluate()
            IF state == SqlTriState.Unknown
                RETURN SqlTriState.Unknown
            ENDIF
            RETURN IIF(state == SqlTriState.True, SqlTriState.False, SqlTriState.True)
        CASE SqlExpressionPlanKind.AndOp
            VAR leftState := SELF:Left:Evaluate()
            IF leftState == SqlTriState.False
                RETURN SqlTriState.False
            ENDIF
            VAR rightState := SELF:Right:Evaluate()
            IF rightState == SqlTriState.False
                RETURN SqlTriState.False
            ENDIF
            RETURN IIF(leftState == SqlTriState.Unknown .OR. rightState == SqlTriState.Unknown, ;
                SqlTriState.Unknown, SqlTriState.True)
        CASE SqlExpressionPlanKind.OrOp
            VAR leftOrState := SELF:Left:Evaluate()
            IF leftOrState == SqlTriState.True
                RETURN SqlTriState.True
            ENDIF
            VAR rightOrState := SELF:Right:Evaluate()
            IF rightOrState == SqlTriState.True
                RETURN SqlTriState.True
            ENDIF
            RETURN IIF(leftOrState == SqlTriState.Unknown .OR. rightOrState == SqlTriState.Unknown, ;
                SqlTriState.Unknown, SqlTriState.False)
        CASE SqlExpressionPlanKind.Exists
            RETURN IIF(SELF:GetExistsHasRows(), SqlTriState.True, SqlTriState.False)
        CASE SqlExpressionPlanKind.Compare
            RETURN CompareValues(SELF:Left:Value(), SELF:Right:Value(), SELF:Op)
        CASE SqlExpressionPlanKind.InOp
            VAR candidate := SELF:Left:Value()
            IF SELF:Subquery != NULL
                RETURN MembershipState(candidate, SELF:GetSubqueryValues("IN"), SELF:Negated)
            ENDIF
            // Evaluate every list argument exactly once, in source order.
            VAR values := SELF:_argBuffer
            FOR LOCAL i := 0 AS INT TO SELF:Items:Count - 1
                values[i + 1] := SELF:Items[i]:Value()
            NEXT
            RETURN MembershipState(candidate, values, SELF:Negated)
        CASE SqlExpressionPlanKind.Quantified
            VAR leftValue := SELF:Left:Value()
            LOCAL hasUnknown := FALSE AS LOGIC
            LOCAL isAll := SELF:Subquery:LeadingToken:Type == XTokenType.ALL AS LOGIC
            FOREACH VAR rightValue IN SELF:GetSubqueryValues("Quantified")
                VAR comparison := CompareValues(leftValue, rightValue, SELF:Op)
                IF comparison == SqlTriState.Unknown
                    hasUnknown := TRUE
                    LOOP
                ENDIF
                IF isAll .AND. comparison == SqlTriState.False
                    RETURN SqlTriState.False
                ELSEIF !isAll .AND. comparison == SqlTriState.True
                    RETURN SqlTriState.True
                ENDIF
            NEXT
            IF hasUnknown
                RETURN SqlTriState.Unknown
            ENDIF
            RETURN IIF(isAll, SqlTriState.True, SqlTriState.False)
        CASE SqlExpressionPlanKind.Bool
        CASE SqlExpressionPlanKind.Value
        CASE SqlExpressionPlanKind.FunctionCall
        CASE SqlExpressionPlanKind.Arithmetic
        CASE SqlExpressionPlanKind.Prefix
            VAR boolValue := SELF:Value()
            IF IsUnknown(boolValue)
                RETURN SqlTriState.Unknown
            ENDIF
            RETURN IIF((LOGIC)boolValue, SqlTriState.True, SqlTriState.False)
        CASE SqlExpressionPlanKind.IsNull
            RETURN IIF(IsUnknown(SELF:Left:Value()), SqlTriState.True, SqlTriState.False)
        END SWITCH
        THROW Error{"Unsupported SQL predicate"}
END CLASS

END NAMESPACE
