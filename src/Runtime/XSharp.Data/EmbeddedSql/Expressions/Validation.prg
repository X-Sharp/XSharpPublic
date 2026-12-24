//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD IsTextField(code AS STRING) AS LOGIC
        RETURN code == "C" .OR. code == "V" .OR. code == "M"

    // Use declared types and safe conditional sampling. Never evaluate a
    // projection just to validate it, especially before a write.
    PRIVATE STATIC METHOD ValidateProjectionType(expression AS SqlExpressionContext, scope AS SqlAliasScope, ;
        query AS FoxSelectContext, needsType := TRUE AS LOGIC) AS VOID
        VAR item := SqlExpressionContext.Unwrap(expression)
        VAR fox := RuntimeState.Dialect == XSharpDialect.FoxPro
        IF SqlExpressionAnalysis.IsNullLiteralExpression(item)
            IF needsType
                THROW UnknownColumnType()
            ENDIF
        ELSEIF item IS SqlCastExpressionContext VAR castExpr
            IF SqlExpressionAnalysis.IsNullLiteralExpression(castExpr:Expr)
                IF castExpr:Nullable:HasValue .AND. !castExpr:Nullable:Value
                    THROW SqlErrors.Create(SqlErrorCode.CastDoesNotAcceptNull, "CAST expression does not accept NULL values")
                ENDIF
            ELSE
                IF fox
                    ValidateProjectionType(castExpr:Expr, scope, query, FALSE)
                ENDIF
                VAR input := InferScalarProjectionFieldDefinition(castExpr:Expr, scope, query:DerivedTables)
                SqlExpressionPlan.ValidateCastTypes(input?:TypeCode, castExpr:TargetType)
            ENDIF
        ELSEIF item IS SqlBinaryExpressionContext VAR binary .AND. !(item IS SqlLogicExpressionContext)
            VAR comparison := item IS SqlCompareExpressionContext
            IF !comparison .OR. fox
                ValidateProjectionType(binary:Left, scope, query, needsType .AND. !comparison)
                ValidateProjectionType(binary:Right, scope, query, needsType .AND. !comparison)
            ENDIF
            IF SqlExpressionAnalysis.IsNullLiteralExpression(binary:Left) .OR. SqlExpressionAnalysis.IsNullLiteralExpression(binary:Right)
                RETURN
            ENDIF
            IF !comparison
                SqlDialectEvaluator.Current:ValidateArithmetic(binary:Op:Type, binary:Left, binary:Right, ;
                    SqlFunctionInference{scope, query:DerivedTables, NULL, NULL})
            ENDIF
            VAR left := InferScalarProjectionFieldDefinition(binary:Left, scope, query:DerivedTables)
            VAR right := InferScalarProjectionFieldDefinition(binary:Right, scope, query:DerivedTables)
            IF fox .AND. left != NULL .AND. right != NULL .AND. ;
               (IsTextField(left:TypeCode) .OR. IsTextField(right:TypeCode))
                SWITCH binary:Op:Type
                CASE XTokenType.MULT
                CASE XTokenType.DIV
                    THROW SqlExpressionPlan.LogicalError(SqlErrorCode.DataTypeMismatch)
                CASE XTokenType.MOD
                CASE XTokenType.EXP
                    THROW SqlExpressionPlan.LogicalError(SqlErrorCode.InvalidFunctionArgument)
                END SWITCH
            ENDIF
            IF left != NULL .AND. right != NULL .AND. ;
               ((SqlKeySemantics.IsNumeric(left:TypeCode) .AND. IsTextField(right:TypeCode)) .OR. ;
                (SqlKeySemantics.IsNumeric(right:TypeCode) .AND. IsTextField(left:TypeCode)))
                THROW SqlErrors.Create(SqlErrorCode.OperatorOperandMismatch, "Operator/operand type mismatch")
            ENDIF
        ELSEIF item IS SqlPrefixExpressionContext VAR prefix
            IF prefix:Op:Type == XTokenType.PLUS .OR. prefix:Op:Type == XTokenType.MINUS
                ValidateProjectionType(prefix:Expr, scope, query, needsType)
            ELSEIF fox .AND. SqlExpressionAnalysis.CanonicalOperator(prefix:Op:Type) == XTokenType.NOT
                ValidateProjectionType(prefix:Expr, scope, query, FALSE)
                SqlExpressionExecutor.ValidateLogicalOperand(prefix:Expr, SqlExpressionEvaluationContext{scope}, SqlErrorCode.DataTypeMismatch)
            ENDIF
        ELSEIF item IS SqlFunctionCallExpressionContext VAR fn .AND. fn:Exprs != NULL .AND. fn:Exprs:Count > 0
            VAR kind := fn:FunctionToken:Type
            IF kind == XTokenType.FN_IIF .OR. kind == XTokenType.FN_ICASE
                VAR inference := SqlFunctionInference{scope, query:DerivedTables, NULL, NULL}
                VAR selected := inference:PreferredArgument(kind, fn:Exprs)
                IF fox
                    // Check only conditions reached by the safe metadata sample.
                    FOR VAR i := 0 TO Math.Min(fn:Exprs:Count - 2, Math.Max(0, selected - 1)) STEP 2
                        ValidateProjectionType(fn:Exprs[i], scope, query, FALSE)
                        SqlExpressionExecutor.ValidateLogicalOperand(fn:Exprs[i], SqlExpressionEvaluationContext{scope}, SqlErrorCode.InvalidFunctionArgument)
                    NEXT
                ENDIF
                IF selected >= 0 .AND. !SqlExpressionAnalysis.IsNullLiteralExpression(fn:Exprs[selected])
                    ValidateProjectionType(fn:Exprs[selected], scope, query, needsType)
                ENDIF
            ELSEIF kind == XTokenType.FN_NVL .OR. kind == XTokenType.FN_EVL .OR. ;
                   (fox .AND. (SqlFunctionMetadata.IsSqlScalar(fn) .OR. SqlFunctionInference.IsKnownNullPropagatingFunction(kind)))
                FOR VAR i := 0 TO fn:Exprs:Count - 1
                    VAR arg := fn:Exprs[i]
                    IF fox .AND. needsType .AND. SqlExpressionAnalysis.IsNullLiteralExpression(arg) .AND. ;
                       (kind == XTokenType.FN_MOD .OR. kind == XTokenType.FN_LEFT .OR. kind == XTokenType.FN_RIGHT .OR. ;
                        kind == XTokenType.FN_SPACE .OR. kind == XTokenType.FN_REPLICATE .OR. (kind == XTokenType.FN_STR .AND. i == 1))
                        THROW UnknownColumnType()
                    ENDIF
                    IF !SqlExpressionAnalysis.IsNullLiteralExpression(arg)
                        ValidateProjectionType(arg, scope, query, needsType .AND. ;
                            (kind == XTokenType.FN_NVL .OR. kind == XTokenType.FN_EVL .OR. kind == XTokenType.FN_ABS))
                        IF fox .AND. needsType
                            SqlVfpDialectEvaluator.ValidateDimension(kind, i, arg, SqlFunctionInference{scope, query:DerivedTables, NULL, NULL})
                        ENDIF
                        VAR accepted := SqlFunctionInference.ArgumentTypes(kind, i)
                        IF fox .AND. accepted != NULL
                            VAR field := InferScalarProjectionFieldDefinition(arg, scope, query:DerivedTables)
                            IF field != NULL
                                SqlFunctionInference.ValidateArgument(accepted, field:TypeCode)
                            ENDIF
                        ENDIF
                    ENDIF
                NEXT
                IF fox .AND. kind == XTokenType.FN_MOD
                    SqlDialectEvaluator.Current:ValidateArithmetic(XTokenType.MOD, fn:Exprs[0], fn:Exprs[1], ;
                        SqlFunctionInference{scope, query:DerivedTables, NULL, NULL})
                ENDIF
            ENDIF
        ENDIF
        RETURN

    // Bind names after opening the sources, before an empty scan or a short-circuit
    // can hide a missing column. Do not evaluate the expressions themselves.
    PRIVATE STATIC METHOD ValidateSelectColumns(query AS FoxSelectContext, scope AS SqlAliasScope, ;
        unusedProjection := FALSE AS LOGIC) AS VOID
        FOREACH VAR item IN query:SelectList
            ValidateColumns(item, scope, NULL, TRUE)
            // A wrapped aggregate is typed by its enclosing expression.
            IF SqlExpressionContext.Unwrap(item) IS SqlAggregateExpressionContext VAR aggregate .AND. !aggregate:IsStar
                VAR argument := aggregate:Argument
                ValidateProjectionType(argument, scope, query)
                VAR kind := aggregate:FunctionToken:Type
                IF SqlAggregateState.IsTotal(kind)
                    VAR column := InferScalarProjectionFieldDefinition(argument, scope, query:DerivedTables)
                    IF column != NULL .AND. !SqlKeySemantics.IsNumeric(column:TypeCode)
                        THROW SqlAggregateState.NumericOperandError(kind)
                    ENDIF
                ENDIF
            ELSEIF !unusedProjection
                ValidateProjectionType(item, scope, query)
            ENDIF
        NEXT
        SqlBranchExpressions.Any(query, query:WhereClause, { expression, allowAlias =>
            ValidateColumns(expression, scope, IIF(allowAlias, query, NULL), allowAlias)
            RETURN FALSE
        }, TRUE, SqlBranchPass.ColumnBinding)
        IF scope:Parent != NULL .AND. query:WhereClause != NULL
            ValidateCorrelation(query:WhereClause, scope)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD ValidateColumns(expression AS SqlExpressionContext, scope AS SqlAliasScope, ;
        output := NULL AS FoxSelectContext, projection := FALSE AS LOGIC) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        // In a row expression VFP interprets a plain call as a scalar function.
        // Aggregate-only syntax must fail even in a short-circuited branch.
        IF !projection .AND. output == NULL .AND. expression IS SqlAggregateExpressionContext VAR rowCall
            IF rowCall:IsStar .OR. rowCall:IsDistinct
                THROW SqlErrors.Create(SqlErrorCode.MissingClosingParenthesis, "Function name is missing ).")
            ENDIF
            IF rowCall:FunctionToken:Type == XTokenType.MIN .OR. rowCall:FunctionToken:Type == XTokenType.MAX
                THROW SqlErrors.Create(SqlErrorCode.TooFewArguments, "Too few arguments.")
            ENDIF
        ENDIF
        IF expression IS SqlNameExpressionContext VAR field
            IF output != NULL .AND. SqlExpressionAnalysis.TrySelectAlias(field, output, OUT VAR _)
                RETURN
            ENDIF
            IF !field:IsMemoryVariable(scope) .AND. SqlAliasScope.TryResolveName(field, scope, OUT VAR table)
                VAR qualified := !String.IsNullOrEmpty(field:Table)
                IF (qualified .OR. (projection .AND. scope:Parent != NULL)) .AND. ;
                   scope:TryResolveField(field, OUT VAR _, OUT VAR depth) .AND. depth >= 0 .AND. ;
                   ((projection .AND. depth > 0) .OR. (qualified .AND. !scope:ContainsAliasKey(field:Table)))
                    IF !qualified
                        THROW MissingColumn(field:Name)
                    ELSEIF !Used(field:Table)
                        THROW SqlErrors.Create(SqlErrorCode.AliasNotFound, "Alias '" + field:Table + "' is not found.")
                    ELSEIF String.Equals(field:Table, scope:Sources?:DmlTarget, StringComparison.OrdinalIgnoreCase)
                        THROW MissingColumn(field:Name)
                    ENDIF
                    IF !SqlCommandPolicy.RequiresOpenAliases
                        scope:Sources?:BindWorkAreaField(field)
                    ENDIF
                ENDIF
                IF SqlWorkarea.TryGetRdd(table)?:FieldIndex(field:Name) > 0
                    RETURN
                ENDIF
            ELSEIF String.IsNullOrEmpty(field:Table) .OR. field:IsMemoryVariable(scope)
                IF field:Name:StartsWith("[", StringComparison.Ordinal) .OR. field:TryResolveVariableOrConstant(OUT VAR _, OUT VAR _)
                    RETURN
                ENDIF
            ELSEIF XSharp.MemVar.TryGet(field:Table, OUT VAR _)
                // A caller object property shares the alias.column syntax.
                RETURN
            ELSE
                THROW SqlErrors.Create(SqlErrorCode.AliasNotFound, "Alias '" + field:Table + "' is not found.")
            ENDIF
            THROW MissingColumn(field:Name)
        ELSEIF RuntimeState.Dialect == XSharpDialect.FoxPro .AND. expression IS SqlPrefixExpressionContext VAR prefix .AND. ;
               SqlExpressionAnalysis.CanonicalOperator(prefix:Op:Type) == XTokenType.NOT .AND. ;
               SqlExpressionContext.Unwrap(prefix:Expr) IS SqlSubqueryExpressionContext VAR excluded .AND. excluded:IsExists() .AND. ;
               HasFalseConjunct(excluded:Subquery:WhereClause)
            // VFP prepares the projection when NOT EXISTS folds to true.
            ValidateNoAggregatesInExistsQuery(excluded:Subquery)
            ValidateNestedColumns(excluded:Subquery, scope, FALSE)
            RETURN
        ELSEIF expression IS SqlSubqueryExpressionContext VAR nested
            IF nested:IsExists()
                ValidateNoAggregatesInExistsQuery(nested:Subquery)
            ENDIF
            ValidateNestedColumns(nested:Subquery, scope, nested:IsExists())
        ENDIF
        expression:ForEachChild({ child => ValidateColumns(child, scope, output, projection) })
        RETURN

    PRIVATE STATIC METHOD HasFalseConjunct(expression AS SqlExpressionContext) AS LOGIC
        VAR term := SqlExpressionContext.Unwrap(expression)
        IF term IS SqlLogicExpressionContext VAR pair .AND. pair:Op:Type == XTokenType.AND
            RETURN HasFalseConjunct(pair:Left) .OR. HasFalseConjunct(pair:Right)
        ENDIF
        RETURN term IS SqlLiteralExpressionContext VAR literal .AND. literal:Token:Type == XTokenType.FALSE_CONST

    PRIVATE STATIC METHOD ValidateNestedColumns(query AS FoxSelectContext, parent AS SqlAliasScope, exists AS LOGIC) AS VOID
        // Unopened sources can shadow outer names. Derived schemas become
        // available when materialized, so leave those branches to SELECT.
        IF query:DerivedTables:Count == 0
            VAR scope := SqlAliasScope{query:TableAliases, parent}
            IF AreAllAliasesOpen(query:TableAliases)
                ValidateSelectColumns(query, scope, exists)
            ELSE
                VAR area := SqlWorkAreaScope.Capture()
                VAR opened := List<SqlOwnedCursor>{}
                LOCAL statementFailure := NULL AS Exception
                TRY
                    IF OpenInferenceTables(query, opened) .AND. AreAllAliasesOpen(query:TableAliases)
                        ValidateSelectColumns(query, scope, exists)
                    ENDIF
                CATCH failure AS Exception
                    statementFailure := failure
                    THROW
                FINALLY
                    CloseInferenceTables(opened, area, statementFailure)
                END TRY
            ENDIF
        ENDIF
        FOREACH VAR branch IN query:UnionBranches
            ValidateNestedColumns(branch, parent, exists)
        NEXT
        RETURN

    // In a correlated WHERE each outer reference must stand alone opposite an
    // inner expression. OR cannot combine a correlation with other predicates.
    PRIVATE STATIC METHOD ValidateCorrelation(expression AS SqlExpressionContext, scope AS SqlAliasScope) AS VOID
        VAR term := SqlExpressionContext.Unwrap(expression)
        IF term IS SqlLogicExpressionContext VAR pair .AND. pair:Op:Type == XTokenType.AND
            ValidateCorrelation(pair:Left, scope)
            ValidateCorrelation(pair:Right, scope)
            RETURN
        ELSEIF term IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op:Type == XTokenType.NOT
            ValidateCorrelation(prefix:Expr, scope)
            RETURN
        ENDIF
        IF term IS SqlCompareExpressionContext VAR comparison
            VAR left := SqlExpressionContext.Unwrap(comparison:Left)
            VAR right := SqlExpressionContext.Unwrap(comparison:Right)
            VAR leftScope := CorrelationDepth(left, scope)
            VAR rightScope := CorrelationDepth(right, scope)
            IF (leftScope <= 0 .AND. rightScope <= 0) .OR. ;
               (left IS SqlNameExpressionContext .AND. leftScope > 0 .AND. rightScope == 0) .OR. ;
               (right IS SqlNameExpressionContext .AND. rightScope > 0 .AND. leftScope == 0)
                RETURN
            ENDIF
        ELSEIF CorrelationDepth(term, scope) <= 0
            RETURN
        ENDIF
        THROW SqlErrors.Create(SqlErrorCode.InvalidCorrelation, "SQL: Error correlating fields.")

    // Maximum lexical depth, or -1 for an expression without SQL fields.
    PRIVATE STATIC METHOD CorrelationDepth(expression AS SqlExpressionContext, scope AS SqlAliasScope) AS INT
        LOCAL depth := -1 AS INT
        IF expression IS SqlNameExpressionContext VAR field
            IF String.IsNullOrEmpty(field:Table) .OR. scope:ContainsAliasKey(field:Table)
                scope:TryResolveField(field, OUT VAR _, OUT depth)
            ENDIF
        ELSE
            expression:ForEachChild({ child => depth := Math.Max(depth, CorrelationDepth(child, scope)) })
        ENDIF
        RETURN depth

    PRIVATE STATIC METHOD UnknownColumnType() AS Error
        RETURN SqlErrors.Create(SqlErrorCode.CannotDetermineColumnType, "Cannot determine datatype of SQL column")

    PRIVATE STATIC METHOD MissingColumn(column AS STRING) AS Error
        RETURN SqlErrors.Create(SqlErrorCode.ColumnNotFound, "SQL: Column '" + column + "' is not found.")

    PRIVATE STATIC METHOD ValidateSelectTableBuffering(query AS FoxSelectContext) AS VOID
        IF query == NULL .OR. query:SourceBufferingExpressions == NULL .OR. query:SourceBufferingExpressions:Count == 0
            RETURN
        ENDIF
        VAR emptyContext := SqlExpressionEvaluationContext{NULL}
        FOREACH VAR bufferingExpr IN query:SourceBufferingExpressions
            IF bufferingExpr == NULL
                LOOP
            ENDIF
            IF SqlExpressionAnalysis.Analyze(bufferingExpr):ContainsSubquery
                THROW Error{"WITH (BUFFERING = ...) expression cannot contain subqueries"}
            ENDIF
            VAR aggregates := List<SqlAggregateExpressionContext>{}
            CollectAggregates(bufferingExpr, aggregates)
            IF aggregates:Count > 0
                THROW Error{"WITH (BUFFERING = ...) expression cannot contain aggregate functions"}
            ENDIF
            VAR plan := SqlExpressionExecutor.CompileValue(bufferingExpr, emptyContext)
            VAR value := plan:Value()
            IF IsNil(value) .OR. value:IsNull .OR. UsualType(value) != __UsualType.Logic
                THROW Error{"WITH (BUFFERING = ...) requires a logical expression"}
            ENDIF
            IF (LOGIC)value
                THROW Error{"WITH (BUFFERING = .T.) is not supported because table and row buffering are not implemented"}
            ENDIF
        NEXT
        RETURN

    PRIVATE STATIC METHOD ValidateSubqueryReferences(subquery AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope) AS VOID
        IF subquery == NULL
            RETURN
        ENDIF
        SqlBranchExpressions.Any(subquery, subquery:WhereClause, { expression, allowAlias =>
            ValidateSubqueryExpressionQualifiers(expression, subquery:TableAliases, outerScope)
            RETURN FALSE
        })
        FOREACH VAR branch IN subquery:UnionBranches
            ValidateSubqueryReferences(branch, outerScope)
        NEXT
        RETURN

    PRIVATE STATIC METHOD ValidateSubqueryExpressionQualifiers(expression AS SqlExpressionContext, ;
        innerAliases AS Dictionary<STRING,STRING>, outerScope AS SqlCorrelationScope) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlWildcardExpressionContext VAR wildcard
            IF !String.IsNullOrEmpty(wildcard:Table) .AND. ;
               !innerAliases:ContainsKey(wildcard:Table) .AND. ;
               !SqlAliasScope.HasTableName(innerAliases, wildcard:Table)
                THROW Error{"Invalid alias specification: " + wildcard:Table}
            ENDIF
            RETURN
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpression
            IF !String.IsNullOrEmpty(nameExpression:Table) .AND. ;
               !IsLocalSubqueryQualifier(nameExpression:Table, innerAliases, NULL, outerScope) .AND. ;
               !IsOuterScopeQualifier(nameExpression:Table, outerScope) .AND. ;
               (SqlAliasScope.IsMemoryVariable(nameExpression:Table, innerAliases) .OR. ;
                (!Used(nameExpression:Table) .AND. !XSharp.MemVar.TryGet(nameExpression:Table, OUT VAR _)))
                THROW SqlErrors.Create(SqlErrorCode.AliasNotFound, "Unknown table alias in subquery: " + nameExpression:Table)
            ENDIF
            RETURN
        ENDIF
        expression:ForEachChild({ child => ValidateSubqueryExpressionQualifiers(child, innerAliases, outerScope) })
        RETURN

    INTERNAL STATIC METHOD ValidateNestedSubqueries(expression AS SqlExpressionContext, ;
        parentScope AS SqlCorrelationScope, outputQuery := NULL AS FoxSelectContext) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        // Aggregate arguments read the input row, before any grouping restrictions apply.
        VAR childOutput := IIF(expression IS SqlAggregateExpressionContext, NULL, outputQuery)
        expression:ForEachChild({ child => ValidateNestedSubqueries(child, parentScope, childOutput) })
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. ;
           subqueryExpression:Subquery != NULL
            VAR child := subqueryExpression:Subquery
            ValidateSubqueryReferences(child, parentScope)
            // A global aggregate retains the existing scalar projection restriction.
            IF outputQuery != NULL .AND. (outputQuery:GroupByItems:Count > 0 .OR. ;
               (subqueryExpression:IsScalar() .AND. HasExternalSubqueryReference(child, parentScope) .AND. IsAggregateSelect(outputQuery))) .AND. ;
               HasUngroupedOuterReferenceInQuery(child, outputQuery, parentScope:AliasScope)
                THROW UngroupedCorrelationError()
            ENDIF
            ValidateSelectSubqueries(child, parentScope)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD UngroupedCorrelationError() AS Error
        RETURN SqlErrors.Create(SqlErrorCode.InvalidGroupByClause, ;
            "Correlated subquery references must appear in GROUP BY")

    // Keep the parser syntax-focused. VFP rejects logical special-function
    // results when used with arithmetic operators; validate that semantic
    // mismatch here before row execution so empty sources behave consistently.
    PRIVATE STATIC METHOD ValidateSpecialFunctionArithmetic(query AS FoxSelectContext) AS VOID
        IF query == NULL
            RETURN
        ENDIF
        SqlBranchExpressions.Any(query, query:WhereClause, { expression, allowAlias =>
            ValidateSpecialFunctionArithmeticExpression(expression)
            RETURN FALSE
        }, FALSE, SqlBranchPass.Validation)
        FOREACH VAR derivedTable IN query:DerivedTables
            ValidateSpecialFunctionArithmetic(derivedTable:Value)
        NEXT
        FOREACH VAR unionBranch IN query:UnionBranches
            ValidateSpecialFunctionArithmetic(unionBranch)
        NEXT
        RETURN

    PRIVATE STATIC METHOD ValidateSpecialFunctionArithmeticExpression(expression AS SqlExpressionContext) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlBinaryExpressionContext VAR binaryExpression
            IF binaryExpression:Op:Type:IsArithmeticOperator() .AND. ;
               (IsSpecialFunctionValue(binaryExpression:Left) .OR. ;
                IsSpecialFunctionValue(binaryExpression:Right))
                THROW Error{Gencode.EG_DATATYPE, "SQL", "Operator/operand type mismatch"}
            ENDIF
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            IF (prefixExpression:Op:Type == XTokenType.PLUS .OR. ;
                prefixExpression:Op:Type == XTokenType.MINUS) .AND. ;
               IsSpecialFunctionValue(prefixExpression:Expr)
                THROW Error{Gencode.EG_DATATYPE, "SQL", "Operator/operand type mismatch"}
            ENDIF
        ELSEIF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            ValidateSpecialFunctionArithmetic(subqueryExpression:Subquery)
        ENDIF
        expression:ForEachChild({ child => ValidateSpecialFunctionArithmeticExpression(child) })
        RETURN

    PRIVATE STATIC METHOD IsSpecialFunctionValue(expression AS SqlExpressionContext) AS LOGIC
        IF SqlExpressionContext.Unwrap(expression) IS SqlFunctionCallExpressionContext VAR functionCall .AND. ;
           functionCall:FunctionToken != NULL
            RETURN functionCall:FunctionToken:Type == XTokenType.ISNULL .OR. ;
                   functionCall:FunctionToken:Type == XTokenType.INLIST
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD ValidateSelectSubqueries(query AS FoxSelectContext, ;
        outerScope := NULL AS SqlCorrelationScope) AS VOID
        IF outerScope == NULL
            ValidateSpecialFunctionArithmetic(query)
        ENDIF
        ValidateSelectTableBuffering(query)
        VAR nextScope := SqlCorrelationScope.Create(query:TableAliases, NULL, outerScope)
        FOREACH VAR derivedEntry IN query:DerivedTables
            IF HasExternalSubqueryReference(derivedEntry:Value, nextScope)
                THROW Error{"Derived table subqueries cannot be correlated"}
            ENDIF
            ValidateSelectSubqueries(derivedEntry:Value, NULL)
        NEXT
        FOREACH VAR expression IN query:SelectList
            IF SqlExpressionContext.Unwrap(expression) IS SqlFunctionCallExpressionContext VAR fn .AND. ;
               (fn:FunctionToken:Type == XTokenType.FN_EVL .OR. fn:FunctionToken:Type == XTokenType.FN_NVL) .AND. ;
               SqlExpressionAnalysis.IsNullLiteralExpression(fn:Exprs[0]) .AND. ;
               (fn:FunctionToken:Type == XTokenType.FN_EVL .OR. SqlExpressionAnalysis.IsNullLiteralExpression(fn:Exprs[1]))
                THROW UnknownColumnType()
            ENDIF
            ValidateNestedSubqueries(expression, nextScope, query)
        NEXT
        SqlBranchExpressions.Any(query, query:WhereClause, { expression, allowAlias =>
            ValidateNestedSubqueries(expression, nextScope, IIF(allowAlias .AND. query:GroupByItems:Count > 0, query, NULL))
            RETURN FALSE
        }, TRUE, SqlBranchPass.Validation)
        FOREACH VAR branch IN query:UnionBranches
            ValidateSelectSubqueries(branch, outerScope)
        NEXT
        RETURN
END CLASS

END NAMESPACE
