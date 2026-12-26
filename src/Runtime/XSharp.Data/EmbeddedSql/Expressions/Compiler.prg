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
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

/// Compiles expression contexts into reusable value or predicate plans.
/// Query preparation, work-area positioning, and optimization stay with the caller.
INTERNAL STATIC CLASS SqlExpressionExecutor
    INTERNAL STATIC METHOD CompileValue(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext, facts := NULL AS SqlExpressionFacts) AS SqlExpressionPlan
        RETURN CompileOperand(expression, context, facts)

    // Optional plans can fall back to ordinary execution on expression compilation errors.
    INTERNAL STATIC METHOD TryCompileValue(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext, plan OUT SqlExpressionPlan) AS LOGIC
        TRY
            plan := CompileValue(expression, context)
            RETURN plan != NULL
        CATCH failure AS Exception WHEN !SqlErrors.IsFatalOrStorageException(failure)
            plan := NULL
            RETURN FALSE
        END TRY

    INTERNAL STATIC METHOD CompilePredicate(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext, facts := NULL AS SqlExpressionFacts) AS SqlExpressionPlan
        IF !context:UseSqlComparison
            RETURN CompilePredicateNode(expression, context)
        ENDIF
        // Check declared operands even when the source has no records. Dynamic
        // values and conditional branches are checked only when evaluated.
        ValidateLogicalOperand(expression, context, SqlErrorCode.InvalidWhereClause)
        RETURN CompileOperand(expression, context, facts, TRUE)

    INTERNAL STATIC METHOD ValidateLogicalOperand(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext, code AS SqlErrorCode) AS VOID
        VAR operand := SqlExpressionContext.Unwrap(expression)
        IF operand IS SqlLogicExpressionContext VAR logicExpr
            ValidateLogicalOperand(logicExpr:Left, context, SqlErrorCode.InvalidFunctionArgument)
            ValidateLogicalOperand(logicExpr:Right, context, SqlErrorCode.InvalidFunctionArgument)
        ELSEIF operand IS SqlPrefixExpressionContext VAR prefix .AND. ;
               SqlExpressionAnalysis.CanonicalOperator(prefix:Op:Type) == XTokenType.NOT
            ValidateLogicalOperand(prefix:Expr, context, SqlErrorCode.DataTypeMismatch)
        ELSEIF operand IS SqlFunctionCallExpressionContext VAR fn .AND. code == SqlErrorCode.InvalidWhereClause .AND. ;
               (fn:FunctionToken:Type == XTokenType.FN_IIF .OR. fn:FunctionToken:Type == XTokenType.FN_ICASE)
            ValidateLogicalOperand(fn:Exprs[0], context, SqlErrorCode.InvalidFunctionArgument)
        ELSEIF operand IS SqlLiteralExpressionContext VAR literal
            IF literal:Token:Type != XTokenType.TRUE_CONST .AND. literal:Token:Type != XTokenType.FALSE_CONST .AND. ;
               (literal:Token:Type != XTokenType.NULL .OR. code == SqlErrorCode.InvalidWhereClause)
                THROW SqlExpressionPlan.LogicalError(code)
            ENDIF
        ELSEIF operand IS SqlNameExpressionContext .OR. operand IS SqlCastExpressionContext
            VAR typeCode := InferNullType(operand, context)
            IF typeCode != "X" .AND. typeCode != "L"
                THROW SqlExpressionPlan.LogicalError(code)
            ENDIF
        ENDIF
        RETURN

    PRIVATE STATIC METHOD TryCompileGroupedOperand(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext, plan OUT SqlExpressionPlan) AS LOGIC
        plan := NULL
        VAR groupScope := context:GroupScope
        IF groupScope == NULL .OR. expression == NULL
            RETURN FALSE
        ENDIF
        VAR aggCtx := groupScope:AggregationContext
        VAR selectCtx := groupScope:SelectContext

        IF expression IS SqlAggregateExpressionContext VAR aggExpr
            IF aggCtx:AggregateIndexMap:TryGetValue(aggExpr, OUT VAR aggSlot)
                plan := SqlExpressionPlan{}
                plan:Kind := SqlExpressionPlanKind.AggregateRef
                plan:Op := aggExpr:FunctionToken:Type
                plan:GroupScope := groupScope
                plan:SlotIndex := aggSlot
                RETURN TRUE
            ENDIF
            THROW Error{"Aggregate expression was not registered in aggregation context"}
        ENDIF

        IF !SqlExpressionAnalysis.Analyze(expression):ContainsSubquery
            IF aggCtx:TryMatchExpression(expression, context:TableAliases, OUT VAR matchedGroupIndex)
                plan := SqlExpressionPlan{}
                plan:Kind := SqlExpressionPlanKind.GroupKey
                plan:GroupScope := groupScope
                plan:SlotIndex := matchedGroupIndex + 1
                RETURN TRUE
            ENDIF
        ENDIF

        IF expression IS SqlNameExpressionContext VAR nameExpr
            IF SqlExpressionAnalysis.TrySelectAlias(nameExpr, selectCtx, OUT VAR aliasedExpr)
                // A composite alias can re-enter this method through any nested operand.
                groupScope:ResolvingAliases ??= HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
                IF !groupScope:ResolvingAliases:Add(nameExpr:Name)
                    THROW Error{"Circular GROUP BY alias reference: " + nameExpr:Name}
                ENDIF
                TRY
                    plan := CompileOperand(aliasedExpr, context)
                    RETURN TRUE
                FINALLY
                    groupScope:ResolvingAliases:Remove(nameExpr:Name)
                END TRY
            ENDIF

            IF SqlFieldBinding.IsSourceTableColumn(nameExpr, selectCtx, context)
                THROW SqlErrors.Create(context:GroupColumnError, ;
                    "Column '" + nameExpr:Name + "' must appear in GROUP BY or be used in an aggregate")
            ENDIF
        ENDIF

        RETURN FALSE

    PRIVATE STATIC METHOD ContainsGroupSlotReference(expression AS SqlExpressionContext, ;
        groupScope AS SqlGroupEvaluationScope) AS LOGIC
        IF expression == NULL .OR. groupScope == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlAggregateExpressionContext .OR. expression IS SqlNameExpressionContext
            RETURN TRUE
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. ContainsGroupSlotReference(child, groupScope) })
        RETURN found

    PRIVATE STATIC METHOD ExpressionReferencesNullExtendedTable(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS LOGIC
        IF expression == NULL .OR. context:NullExtendedTables == NULL .OR. context:NullExtendedTables:Count == 0 .OR. ;
           expression IS SqlSimpleExpressionContext .OR. expression IS SqlSubqueryExpressionContext
            RETURN FALSE
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpr
            RETURN SqlFieldBinding.TryResolveDirectField(nameExpr, context, OUT VAR _, OUT VAR _, OUT VAR _)
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. ExpressionReferencesNullExtendedTable(child, context) })
        RETURN found

    // A whole-expression macro can choose different overloads for literal
    // and field operands. Keep dialect-sensitive operations in SQL.
    PRIVATE STATIC METHOD NeedsSqlArithmetic(expression AS SqlExpressionContext, context AS SqlExpressionEvaluationContext) AS LOGIC
        IF expression IS SqlLiteralExpressionContext VAR literal
            RETURN context:Dialect:RequiresToken(literal:Token:Type)
        ELSEIF expression IS SqlNameExpressionContext
            RETURN context:Dialect:RequiresOperand(InferNullType(expression, context))
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary .AND. context:Dialect:RequiresToken(binary:Op:Type)
            RETURN TRUE
        ELSEIF expression IS SqlFunctionCallExpressionContext .AND. context:Dialect:RequiresOperand("X")
            RETURN TRUE
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. NeedsSqlArithmetic(child, context) })
        RETURN found

    PRIVATE STATIC METHOD CompileOperand(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext, facts := NULL AS SqlExpressionFacts, ;
        logicalOnly := FALSE AS LOGIC) AS SqlExpressionPlan
        IF SqlExpressionContext.Unwrap(expression) IS SqlLiteralExpressionContext VAR literal
            SWITCH literal:Token:Type
            CASE XTokenType.NULL
                RETURN SqlExpressionPlan{} { Kind := SqlExpressionPlanKind.NullLiteral }
            CASE XTokenType.DATE_CONST
            CASE XTokenType.DATETIME_CONST
                // The host macro compiler can interpret an empty date as an array
                // and a date without a time as a DateTime.
                VAR text := literal:Token:Text
                IF text:Trim(c'{', c'/', c':', c' ', c'}'):Length == 0
                    IF literal:Token:Type == XTokenType.DATETIME_CONST
                        RETURN SqlExpressionPlan.ForLiteral(DateTime.MinValue)
                    ENDIF
                    RETURN SqlExpressionPlan.ForLiteral(DATE{})
                ENDIF
                IF literal:Token:Type == XTokenType.DATE_CONST .AND. ;
                   DateTime.TryParseExact(text, "'{^'yyyy-M-d'}'", System.Globalization.CultureInfo.InvariantCulture, ;
                       System.Globalization.DateTimeStyles.None, OUT VAR day)
                    RETURN SqlExpressionPlan.ForLiteral(DATE{day})
                ENDIF
            END SWITCH
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR scalar .AND. scalar:IsScalar()
            VAR scalarOperand := SqlExpressionPlan{}
            scalarOperand:Kind := SqlExpressionPlanKind.Value
            scalarOperand:Subquery := scalar
            scalarOperand:SubqueryResults := context:SubqueryResults
            RETURN scalarOperand
        ENDIF
        IF context:GroupScope != NULL
            IF TryCompileGroupedOperand(expression, context, OUT VAR groupedPlan)
                RETURN groupedPlan
            ENDIF
            IF !(expression IS SqlNameExpressionContext) .AND. ContainsGroupSlotReference(expression, context:GroupScope)
                RETURN CompilePredicateNode(expression, context)
            ENDIF
        ENDIF
        IF context:DirectFieldScope != NULL
            VAR fieldPlan := SqlFieldBinding.BindSelectField(expression, context:DirectFieldScope, logicalOnly)
            IF fieldPlan != NULL
                RETURN fieldPlan
            ENDIF
        ELSEIF !context:UseSqlComparison .OR. (context:NullExtendedTables != NULL .AND. context:NullExtendedTables:Count > 0)
            IF expression IS SqlNameExpressionContext VAR nameExpr
                IF SqlFieldBinding.TryResolveDirectField(nameExpr, context, OUT VAR fieldTable, OUT VAR fieldRdd, OUT VAR fieldPos)
                    VAR fieldNode := SqlExpressionPlan.ForField(fieldRdd, fieldPos)
                    fieldNode:FieldTable := fieldTable
                    fieldNode:NullExtendedTables := context:NullExtendedTables
                    RETURN fieldNode
                ENDIF
            ELSEIF context:NullExtendedTables != NULL .AND. !(expression IS SqlLiteralExpressionContext) .AND. ;
                   !(expression IS SqlSimpleExpressionContext) .AND. ;
                   ExpressionReferencesNullExtendedTable(expression, context)
                RETURN CompilePredicateNode(expression, context)
            ENDIF
        ENDIF
        facts ??= SqlExpressionAnalysis.Analyze(expression)
        // A physical M->field needs to be evaluated before the macro binder resolves overloads.
        IF facts:ContainsSqlOperation .OR. facts:ContainsSubquery .OR. ;
           (facts:ContainsArithmetic .AND. NeedsSqlArithmetic(expression, context)) .OR. ;
           (facts:ContainsFunction .AND. SqlAliasScope.HasTableName(context:TableAliases, "M"))
            RETURN CompilePredicateNode(expression, context)
        ENDIF
        LOCAL source := expression:ToResolvedString(context:TableAliases) AS STRING
        // SQL line breaks are whitespace. The macro compiler treats them as statement boundaries.
        IF (source:Contains(e"\n") .OR. source:Contains(e"\r")) .AND. ;
            !(expression IS SqlNameExpressionContext .OR. expression IS SqlLiteralExpressionContext .OR. expression IS SqlSimpleExpressionContext)
            RETURN CompilePredicateNode(expression, context)
        ENDIF
        VAR operand := SqlExpressionPlan{}
        operand:Kind := SqlExpressionPlanKind.Value
        operand:IsLiteral := context:ReuseValues .AND. SqlExpressionAnalysis.IsIndexLiteral(expression)
        operand:ValueBlock := MCompile(source:Trim())
        IF operand:ValueBlock == NULL
            THROW Error{"Could not compile SQL expression operand: " + source}
        ENDIF
        RETURN operand

    // VARTYPE(expr, .T.) needs the declared type only when the value is NULL.
    // Infer it without evaluating the argument or treating a bare NULL as logical.
    PRIVATE STATIC METHOD InferNullType(expression AS SqlExpressionContext, context AS SqlExpressionEvaluationContext) AS STRING
        VAR query := context:GroupScope?:SelectContext
        IF query != NULL .AND. SqlExpressionContext.Unwrap(expression) IS SqlNameExpressionContext VAR name .AND. ;
           SqlExpressionAnalysis.TrySelectAlias(name, query, OUT VAR aliased)
            expression := aliased
        ENDIF
        IF SqlExpressionAnalysis.IsNullLiteralExpression(expression)
            RETURN "X"
        ENDIF
        VAR field := SqlEngine.InferScalarProjectionFieldDefinition(expression, context:TableAliases, ;
            query?:DerivedTables, context:SubqueryResults)
        IF field == NULL .OR. field:FieldType == DbFieldType.Unknown
            RETURN "X"
        ENDIF
        SWITCH field:FieldType
        CASE DbFieldType.Integer
        CASE DbFieldType.Float
        CASE DbFieldType.Double
            RETURN "N"
        CASE DbFieldType.VarChar
        CASE DbFieldType.Memo
            RETURN "C"
        CASE DbFieldType.Blob
            RETURN "Q"
        END SWITCH
        RETURN field:TypeCode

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

    PRIVATE STATIC METHOD CompileTextOperand(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS SqlExpressionPlan
        VAR plan := CompileOperand(expression, context)
        VAR operand := SqlExpressionContext.Unwrap(expression)
        IF operand IS SqlNameExpressionContext .OR. operand IS SqlCastExpressionContext
            plan:NullType := InferNullType(operand, context)
        ENDIF
        RETURN plan

    PRIVATE STATIC METHOD CompileMembership(node AS SqlExpressionPlan, candidate AS SqlExpressionContext, ;
        items AS IList<SqlExpressionContext>, context AS SqlExpressionEvaluationContext) AS VOID
        LOCAL first := IIF(node:UseExactMembership, 1, 0) AS INT
        node:Kind := SqlExpressionPlanKind.InOp
        node:Left := CompileOperand(candidate, context)
        node:Items := List<SqlExpressionPlan>{items:Count - first}
        node:ReuseList := context:ReuseValues
        node:LiteralList := context:ReuseValues
        FOR VAR i := first TO items:Count - 1
            VAR item := CompileOperand(items[i], context)
            node:Items:Add(item)
            node:LiteralList := node:LiteralList .AND. (item:IsLiteral .OR. item:Kind == SqlExpressionPlanKind.NullLiteral)
        NEXT
        RETURN

    PRIVATE STATIC METHOD CompilePredicateNode(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS SqlExpressionPlan
        VAR node := SqlExpressionPlan{}
        node:SubqueryResults := context:SubqueryResults
        node:UseSqlComparison := context:UseSqlComparison
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN CompilePredicateNode(paren:Expr, context)
        ENDIF
        IF context:GroupScope != NULL
            IF TryCompileGroupedOperand(expression, context, OUT VAR groupedNode)
                RETURN groupedNode
            ENDIF
        ENDIF
        IF expression IS SqlPrefixExpressionContext VAR prefix .AND. ;
               SqlExpressionAnalysis.CanonicalOperator(prefix:Op:Type) == XTokenType.NOT
            node:Kind := SqlExpressionPlanKind.NotOp
            node:Left := CompilePredicateNode(prefix:Expr, context)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression
            IF logicExpression:Op:Type == XTokenType.AND
                node:Kind := SqlExpressionPlanKind.AndOp
            ELSEIF logicExpression:Op:Type == XTokenType.OR
                node:Kind := SqlExpressionPlanKind.OrOp
            ELSE
                THROW Error{"Unsupported logical operator in SQL expression"}
            ENDIF
            node:Left := CompilePredicateNode(logicExpression:Left, context)
            node:Right := CompilePredicateNode(logicExpression:Right, context)
        ELSEIF expression IS SqlCompareExpressionContext VAR comparison
            IF comparison:Op:Type == XTokenType.DOLLAR
                node:Kind := SqlExpressionPlanKind.ContainsOp
                node:Left := CompileTextOperand(comparison:Left, context)
                node:Right := CompileTextOperand(comparison:Right, context)
            ELSE
                node:Kind := SqlExpressionPlanKind.Compare
                node:Op := SqlExpressionAnalysis.CanonicalOperator(comparison:Op:Type)
                node:Left := CompileOperand(comparison:Left, context)
                node:Right := CompileOperand(comparison:Right, context)
            ENDIF
        ELSEIF expression IS SqlIsNullExpressionContext VAR isNullExpr
            node:Kind := SqlExpressionPlanKind.IsNull
            node:Negated := isNullExpr:IsNegated
            node:Left := CompileOperand(isNullExpr:Expr, context)
        ELSEIF expression IS SqlLikeExpressionContext VAR likeExpr
            node:Kind := SqlExpressionPlanKind.LikeOp
            node:Negated := likeExpr:IsNegated
            node:Left := CompileTextOperand(likeExpr:ValueExpression, context)
            node:Right := CompileTextOperand(likeExpr:PatternExpression, context)
            IF likeExpr:EscapeExpression != NULL
                node:Items := List<SqlExpressionPlan>{1}
                node:Items:Add(CompileTextOperand(likeExpr:EscapeExpression, context))
            ENDIF
        ELSEIF expression IS SqlBetweenExpressionContext VAR betweenExpr
            node:Kind := SqlExpressionPlanKind.BetweenOp
            node:Negated := betweenExpr:IsNegated
            node:Left := CompileOperand(betweenExpr:ValueExpression, context)
            node:Items := List<SqlExpressionPlan>{2}
            node:Items:Add(CompileOperand(betweenExpr:LowerExpression, context))
            node:Items:Add(CompileOperand(betweenExpr:UpperExpression, context))
        ELSEIF expression IS SqlCastExpressionContext VAR castExpr
            node:Kind := SqlExpressionPlanKind.CastOp
            node:CastField := SqlEngine.InferCastFieldDefinition(castExpr)
            IF !SqlExpressionAnalysis.IsNullLiteralExpression(castExpr:Expr)
                node:CastInput := SqlEngine.InferScalarProjectionFieldDefinition(castExpr:Expr, context:TableAliases, ;
                    context:GroupScope?:SelectContext?:DerivedTables, context:SubqueryResults)
            ENDIF
            node:ConstantArithmetic := SqlExpressionContext.Unwrap(castExpr:Expr) IS SqlBinaryExpressionContext .AND. ;
                SqlExpressionAnalysis.IsConstantArithmetic(castExpr:Expr)
            node:Left := CompileOperand(castExpr:Expr, context)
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
            node:Op := SqlExpressionAnalysis.CanonicalOperator(quantifiedExpression:Op:Type)
            node:Left := CompileOperand(quantifiedExpression:ValueExpression, context)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            node:Kind := SqlExpressionPlanKind.Bool
            node:Subquery := scalarExpression
        ELSEIF expression IS SqlAggregateExpressionContext VAR rowCall
            // Grouped calls were bound above. Allow a host function of the same name.
            node:Kind := SqlExpressionPlanKind.FunctionCall
            node:FunctionToken := rowCall:FunctionToken
            node:Items := List<SqlExpressionPlan>{1}
            node:Items:Add(CompileOperand(rowCall:Argument, context))
            node:ValueEvaluator := CompileFunctionEvaluator(node:FunctionToken, 1)
        ELSEIF expression IS SqlInListExpressionContext VAR inList
            node:Negated := inList:IsNegated
            CompileMembership(node, inList:ValueExpression, inList:Items, context)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            IF functionCall:FunctionToken:Type == XTokenType.ISNULL
                node:Kind := SqlExpressionPlanKind.IsNull
                node:Left := CompileOperand(functionCall:Exprs[0], context)
            ELSEIF functionCall:FunctionToken:Type == XTokenType.INLIST
                node:UseExactMembership := TRUE
                CompileMembership(node, functionCall:Exprs[0], functionCall:Exprs, context)
            ELSE
                node:Kind := SqlExpressionPlanKind.FunctionCall
                node:FunctionToken := functionCall:FunctionToken
                node:Items := List<SqlExpressionPlan>{functionCall:Exprs:Count}
                FOREACH VAR argument IN functionCall:Exprs
                    node:Items:Add(CompileOperand(argument, context))
                NEXT
                IF node:FunctionToken:Type == XTokenType.FN_VARTYPE .AND. node:Items:Count == 2
                    node:NullType := InferNullType(functionCall:Exprs[0], context)
                ELSEIF node:FunctionToken:Type == XTokenType.FN_MOD .AND. SqlFunctionMetadata.IsSqlScalar(functionCall)
                    node:NullMode := SqlFunctionNullMode.Propagate
                    node:ValueEvaluator := context:Dialect:BindOperation(XTokenType.MOD)
                ELSEIF !SqlFunctionMetadata.IsSqlScalar(functionCall)
                    node:NullMode := context:Dialect:FunctionNullMode(node:FunctionToken:Type, node:Items:Count)
                    IF node:NullMode == SqlFunctionNullMode.Runtime .AND. node:FunctionToken:Type == XTokenType.FN_REPLICATE .AND. ;
                        node:Items[0]:Kind != SqlExpressionPlanKind.NullLiteral
                        VAR source := SqlEngine.InferScalarProjectionFieldDefinition(functionCall:Exprs[0], context:TableAliases, ;
                            context:GroupScope?:SelectContext?:DerivedTables, context:SubqueryResults)
                        node:NullSourceWidth := source?:Width ?? 1
                    ENDIF
                    node:ValueEvaluator := CompileFunctionEvaluator(functionCall:FunctionToken, node:Items:Count)
                    node:ReuseList := context:ReuseValues .AND. node:NullMode == SqlFunctionNullMode.Runtime
                ENDIF
            ENDIF
        ELSEIF expression IS SqlBinaryExpressionContext VAR arithmeticExpression
            node:Kind := SqlExpressionPlanKind.Arithmetic
            node:OperatorToken := arithmeticExpression:Op
            node:Left := CompileOperand(arithmeticExpression:Left, context)
            node:Right := CompileOperand(arithmeticExpression:Right, context)
            node:ValueEvaluator := context:Dialect:BindOperation(arithmeticExpression:Op:Type) ?? ;
                CompileOperationEvaluator(arithmeticExpression:Op, FALSE)
        ELSEIF expression IS SqlPrefixExpressionContext VAR valuePrefix
            node:Kind := SqlExpressionPlanKind.Prefix
            node:OperatorToken := valuePrefix:Op
            node:Left := CompileOperand(valuePrefix:Expr, context)
            node:ValueEvaluator := CompileOperationEvaluator(valuePrefix:Op, TRUE)
        ELSEIF expression IS SqlNameExpressionContext .OR. expression IS SqlLiteralExpressionContext .OR. ;
               expression IS SqlSimpleExpressionContext
            node := CompileOperand(expression, context)
            IF node:Kind != SqlExpressionPlanKind.FieldRef .AND. node:Kind != SqlExpressionPlanKind.NullLiteral
                node:Kind := SqlExpressionPlanKind.Bool
            ENDIF
        ELSE
            THROW Error{"Unsupported predicate in WHERE containing a scalar subquery"}
        ENDIF
        node:Source := expression
        RETURN node
END CLASS

END NAMESPACE
