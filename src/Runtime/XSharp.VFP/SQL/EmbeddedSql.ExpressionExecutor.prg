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
        IF expression IS SqlSubqueryExpressionContext VAR subquery
            facts:SubqueryCount++
            facts:ContainsSubquery := TRUE
            facts:ContainsPotentiallyVolatileOperation := TRUE
            IF subquery:IsScalar() .OR. subquery:IsQuantified()
                facts:ContainsScalarOrQuantifiedSubquery := TRUE
            ENDIF
            IF subquery:IsIn()
                facts:ContainsNullSensitiveOperation := TRUE
            ENDIF
            IF subquery:IsIn() .AND. negated
                facts:ContainsNegatedMembership := TRUE
            ENDIF
            Visit(subquery:ValueExpression, facts, FALSE)
        ELSEIF expression IS SqlCompareExpressionContext VAR compare
            facts:ContainsNullSensitiveOperation := TRUE
            Visit(compare:Left, facts, FALSE)
            Visit(compare:Right, facts, FALSE)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicalExpression
            facts:ContainsNullSensitiveOperation := TRUE
            Visit(logicalExpression:Left, facts, FALSE)
            Visit(logicalExpression:Right, facts, FALSE)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            Visit(binary:Left, facts, negated)
            Visit(binary:Right, facts, negated)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            LOCAL negatedChild := negated AS LOGIC
            IF prefix:Op != NULL .AND. prefix:Op:Type == XTokenType.NOT
                facts:ContainsNullSensitiveOperation := TRUE
                negatedChild := TRUE
            ENDIF
            Visit(prefix:Expr, facts, negatedChild)
        ELSEIF expression IS SqlParenExpressionContext VAR paren
            Visit(paren:Expr, facts, negated)
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregate
            Visit(aggregate:Argument, facts, FALSE)
        ELSEIF expression IS SqlInListExpressionContext VAR inList
            facts:ContainsNullSensitiveOperation := TRUE
            IF negated
                facts:ContainsNegatedMembership := TRUE
            ENDIF
            Visit(inList:ValueExpression, facts, FALSE)
            FOREACH VAR item IN inList:Items
                Visit(item, facts, FALSE)
            NEXT
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            facts:ContainsPotentiallyVolatileOperation := TRUE
            IF functionCall:FunctionToken != NULL .AND. functionCall:FunctionToken:Type == XTokenType.INLIST
                facts:ContainsNullSensitiveOperation := TRUE
            ENDIF
            FOREACH VAR argument IN functionCall:Exprs
                Visit(argument, facts, FALSE)
            NEXT
        ELSEIF expression IS SqlSimpleExpressionContext
            facts:ContainsPotentiallyVolatileOperation := TRUE
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR child IN composite:Exprs
                Visit(child, facts, negated)
            NEXT
        ENDIF
END CLASS

/// Supplies expression rendering details to the SQL expression executor.
/// Subqueries must already be prepared by the owning query executor.
INTERNAL CLASS SqlExpressionEvaluationContext
    INTERNAL TableAliases AS IDictionary<STRING,STRING>
    INTERNAL GroupExpressionSourceResolver AS Func<SqlExpressionContext,STRING>

    INTERNAL CONSTRUCTOR(tableAliases AS IDictionary<STRING,STRING>, ;
        groupExpressionSourceResolver := NULL AS Func<SqlExpressionContext,STRING>)
        SELF:TableAliases := tableAliases
        SELF:GroupExpressionSourceResolver := groupExpressionSourceResolver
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
        VAR operand := SqlExpressionPlan{}
        IF expression IS SqlSubqueryExpressionContext VAR scalar .AND. scalar:IsScalar()
            operand:Kind := "VALUE"
            operand:Subquery := scalar
        ELSEIF ContainsNullSensitiveExpression(expression)
            RETURN CompilePredicateNode(expression, context)
        ELSE
            LOCAL source := context:ResolveExpressionSource(expression) AS STRING
            operand:Kind := "VALUE"
            operand:ValueBlock := MCompile(source)
            IF operand:ValueBlock == NULL
                THROW Error{"Could not compile SQL expression operand: " + source}
            ENDIF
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
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN CompilePredicateNode(paren:Expr, context)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op:Type == XTokenType.NOT
            node:Kind := "NOT"
            node:Left := CompilePredicateNode(prefix:Expr, context)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression
            IF logicExpression:Op:Type == XTokenType.AND
                node:Kind := "AND"
            ELSEIF logicExpression:Op:Type == XTokenType.OR
                node:Kind := "OR"
            ELSE
                THROW Error{"Unsupported logical operator in scalar subquery predicate"}
            ENDIF
            node:Left := CompilePredicateNode(logicExpression:Left, context)
            node:Right := CompilePredicateNode(logicExpression:Right, context)
        ELSEIF expression IS SqlCompareExpressionContext VAR comparison
            node:Kind := "COMPARE"
            node:Op := comparison:Op:Type
            node:Left := CompileOperand(comparison:Left, context)
            node:Right := CompileOperand(comparison:Right, context)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR existsExpression .AND. existsExpression:IsExists()
            node:Kind := "EXISTS"
            node:Subquery := existsExpression
        ELSEIF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            node:Kind := "IN"
            node:Subquery := inExpression
            node:Negated := inExpression:IsNegated
            node:Left := CompileOperand(inExpression:ValueExpression, context)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR quantifiedExpression .AND. quantifiedExpression:IsQuantified()
            node:Kind := "QUANTIFIED"
            node:Subquery := quantifiedExpression
            node:Op := quantifiedExpression:Op:Type
            node:Left := CompileOperand(quantifiedExpression:ValueExpression, context)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            node:Kind := "BOOL"
            node:Subquery := scalarExpression
        ELSEIF expression IS SqlInListExpressionContext VAR inList
            node:Kind := "IN"
            node:Negated := inList:IsNegated
            node:Left := CompileOperand(inList:ValueExpression, context)
            node:Items := List<SqlExpressionPlan>{}
            FOREACH VAR item IN inList:Items
                node:Items:Add(CompileOperand(item, context))
            NEXT
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            IF functionCall:FunctionToken:Type == XTokenType.ISNULL
                node:Kind := "ISNULL"
                node:Left := CompileOperand(functionCall:Exprs[0], context)
            ELSEIF functionCall:FunctionToken:Type == XTokenType.INLIST
                node:Kind := "IN"
                node:Left := CompileOperand(functionCall:Exprs[0], context)
                node:Items := List<SqlExpressionPlan>{}
                FOR LOCAL itemIndex := 1 AS INT TO functionCall:Exprs:Count - 1
                    node:Items:Add(CompileOperand(functionCall:Exprs[itemIndex], context))
                NEXT
            ELSE
                node:Kind := "FUNCTION"
                node:FunctionToken := functionCall:FunctionToken
                node:Items := List<SqlExpressionPlan>{}
                FOREACH VAR argument IN functionCall:Exprs
                    node:Items:Add(CompileOperand(argument, context))
                NEXT
                node:ValueEvaluator := CompileFunctionEvaluator(functionCall:FunctionToken, node:Items:Count)
            ENDIF
        ELSEIF expression IS SqlBinaryExpressionContext VAR arithmeticExpression
            node:Kind := "ARITHMETIC"
            node:OperatorToken := arithmeticExpression:Op
            node:Left := CompileOperand(arithmeticExpression:Left, context)
            node:Right := CompileOperand(arithmeticExpression:Right, context)
            node:ValueEvaluator := CompileOperationEvaluator(arithmeticExpression:Op, FALSE)
        ELSEIF expression IS SqlPrefixExpressionContext VAR valuePrefix
            node:Kind := "PREFIX"
            node:OperatorToken := valuePrefix:Op
            node:Left := CompileOperand(valuePrefix:Expr, context)
            node:ValueEvaluator := CompileOperationEvaluator(valuePrefix:Op, TRUE)
        ELSEIF expression IS SqlNameExpressionContext .OR. expression IS SqlLiteralExpressionContext .OR. ;
               expression IS SqlSimpleExpressionContext
            node := CompileOperand(expression, context)
            node:Kind := "BOOL"
        ELSE
            THROW Error{"Unsupported predicate in WHERE containing a scalar subquery"}
        ENDIF
        RETURN node
END CLASS

// -1 is UNKNOWN, 0 is FALSE and 1 is TRUE.
INTERNAL CLASS SqlExpressionPlan
    INTERNAL Kind AS STRING
    INTERNAL Op AS XTokenType
    INTERNAL OperatorToken AS XToken
    INTERNAL Left AS SqlExpressionPlan
    INTERNAL Right AS SqlExpressionPlan
    INTERNAL ValueBlock AS CODEBLOCK
    INTERNAL ValueEvaluator AS CODEBLOCK
    INTERNAL Subquery AS SqlSubqueryExpressionContext
    INTERNAL Items AS List<SqlExpressionPlan>
    INTERNAL FunctionToken AS XToken
    INTERNAL Negated AS LOGIC

    INTERNAL METHOD Value() AS USUAL
        IF SELF:Subquery != NULL .AND. SELF:Subquery:IsScalar()
            RETURN SELF:Subquery:Value
        ENDIF
        IF SELF:ValueBlock != NULL
            RETURN SELF:ValueBlock:Eval()
        ENDIF
        SWITCH SELF:Kind
        CASE "COMPARE"
        CASE "IN"
        CASE "NOT"
        CASE "AND"
        CASE "OR"
        CASE "EXISTS"
        CASE "QUANTIFIED"
            RETURN StateValue(SELF:Evaluate())
        CASE "ISNULL"
            RETURN IsUnknown(SELF:Left:Value())
        CASE "FUNCTION"
            RETURN SELF:EvaluateFunction()
        CASE "ARITHMETIC"
        CASE "PREFIX"
            RETURN SELF:EvaluateMacroOperation()
        END SWITCH
        RETURN NIL

    INTERNAL STATIC METHOD IsUnknown(value AS USUAL) AS LOGIC
        RETURN IsNil(value) .OR. value:IsNull

    INTERNAL STATIC METHOD StateValue(state AS INT) AS USUAL
        IF state < 0
            RETURN USUAL{DBNull.Value}
        ENDIF
        RETURN state == 1

    INTERNAL STATIC METHOD CompareValues(leftValue AS USUAL, rightValue AS USUAL, op AS XTokenType) AS INT
        IF IsUnknown(leftValue) .OR. IsUnknown(rightValue)
            RETURN -1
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
        RETURN IIF(matches, 1, 0)

    INTERNAL STATIC METHOD MembershipState(candidate AS USUAL, values AS IList<USUAL>, negated AS LOGIC) AS INT
        IF values:Count == 0
            RETURN IIF(negated, 1, 0)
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
            RETURN -1
        ENDIF
        IF found
            RETURN IIF(negated, 0, 1)
        ENDIF
        IF hasNull
            RETURN -1
        ENDIF
        RETURN IIF(negated, 1, 0)

    PRIVATE METHOD EvaluateFunction() AS USUAL
        IF SELF:FunctionToken == NULL
            THROW Error{"SQL function expression has no function token"}
        ENDIF
        IF SELF:ValueEvaluator != NULL
            VAR arguments := USUAL[]{SELF:Items:Count}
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
            SqlSubqueryExpressionContext.AppendValue(source, SELF:Items[argumentIndex]:Value())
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
            LOCAL argumentCount := IIF(SELF:Kind == "PREFIX", 1, 2) AS INT
            VAR arguments := USUAL[]{argumentCount}
            arguments[1] := SELF:Left:Value()
            IF argumentCount == 2
                arguments[2] := SELF:Right:Value()
            ENDIF
            RETURN SELF:ValueEvaluator:Eval(arguments)
        ENDIF
        VAR source := StringBuilder{}
        IF SELF:Kind == "PREFIX"
            IF SELF:OperatorToken == NULL
                THROW Error{"SQL prefix expression has no operator token"}
            ENDIF
            source:Append(SELF:OperatorToken:Text)
            SqlSubqueryExpressionContext.AppendValue(source, SELF:Left:Value())
        ELSE
            IF SELF:OperatorToken == NULL
                THROW Error{"SQL arithmetic expression has no operator token"}
            ENDIF
            SqlSubqueryExpressionContext.AppendValue(source, SELF:Left:Value())
            source:Append(SELF:OperatorToken:Text)
            SqlSubqueryExpressionContext.AppendValue(source, SELF:Right:Value())
        ENDIF
        LOCAL expressionSource := source:ToString() AS STRING
        LOCAL operationEvalBlock := MCompile(expressionSource) AS CODEBLOCK
        IF operationEvalBlock == NULL
            THROW Error{"Could not compile SQL expression: " + expressionSource}
        ENDIF
        RETURN operationEvalBlock:Eval()

    INTERNAL METHOD Evaluate() AS INT
        SWITCH SELF:Kind
        CASE "NOT"
            VAR state := SELF:Left:Evaluate()
            RETURN IIF(state < 0, -1, 1 - state)
        CASE "AND"
            VAR leftState := SELF:Left:Evaluate()
            IF leftState == 0
                RETURN 0
            ENDIF
            VAR rightState := SELF:Right:Evaluate()
            IF rightState == 0
                RETURN 0
            ENDIF
            RETURN IIF(leftState < 0 .OR. rightState < 0, -1, 1)
        CASE "OR"
            VAR leftOrState := SELF:Left:Evaluate()
            IF leftOrState == 1
                RETURN 1
            ENDIF
            VAR rightOrState := SELF:Right:Evaluate()
            IF rightOrState == 1
                RETURN 1
            ENDIF
            RETURN IIF(leftOrState < 0 .OR. rightOrState < 0, -1, 0)
        CASE "EXISTS"
            RETURN IIF(SELF:Subquery:HasRows, 1, 0)
        CASE "COMPARE"
            VAR leftValue := SELF:Left:Value()
            VAR rightValue := SELF:Right:Value()
            RETURN CompareValues(leftValue, rightValue, SELF:Op)
        CASE "IN"
            VAR candidate := SELF:Left:Value()
            LOCAL itemCount AS INT
            IF SELF:Subquery != NULL
                itemCount := SELF:Subquery:Values:Count
            ELSE
                itemCount := SELF:Items:Count
            ENDIF
            VAR values := List<USUAL>{}
            FOR LOCAL i := 0 AS INT TO itemCount - 1
                IF SELF:Subquery != NULL
                    values:Add(SELF:Subquery:Values[i])
                ELSE
                    // Evaluate every list argument exactly once, in source order.
                    values:Add(SELF:Items[i]:Value())
                ENDIF
            NEXT
            RETURN MembershipState(candidate, values, SELF:Negated)
        CASE "QUANTIFIED"
            VAR leftValue := SELF:Left:Value()
            LOCAL hasUnknown := FALSE AS LOGIC
            FOREACH VAR rightValue IN SELF:Subquery:Values
                IF IsUnknown(leftValue) .OR. IsUnknown(rightValue)
                    hasUnknown := TRUE
                    LOOP
                ENDIF
                LOCAL matches := FALSE AS LOGIC
                SWITCH SELF:Op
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
                IF SELF:Subquery:LeadingToken:Type == XTokenType.ALL .AND. !matches
                    RETURN 0
                ELSEIF SELF:Subquery:LeadingToken:Type != XTokenType.ALL .AND. matches
                    RETURN 1
                ENDIF
            NEXT
            IF hasUnknown
                RETURN -1
            ENDIF
            RETURN IIF(SELF:Subquery:LeadingToken:Type == XTokenType.ALL, 1, 0)
        CASE "BOOL"
        CASE "VALUE"
        CASE "FUNCTION"
        CASE "ARITHMETIC"
        CASE "PREFIX"
            VAR boolValue := SELF:Value()
            IF IsUnknown(boolValue)
                RETURN -1
            ENDIF
            RETURN IIF((LOGIC)boolValue, 1, 0)
        CASE "ISNULL"
            RETURN IIF(IsUnknown(SELF:Left:Value()), 1, 0)
        END SWITCH
        THROW Error{"Unsupported SQL predicate"}
END CLASS

END NAMESPACE
