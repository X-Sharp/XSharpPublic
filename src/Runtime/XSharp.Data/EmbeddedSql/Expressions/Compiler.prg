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

BEGIN NAMESPACE XSharp.Data.Sql

/// Compiles expression contexts into reusable value or predicate plans.
/// Query preparation, work-area positioning, and optimization stay with the caller.
INTERNAL STATIC CLASS SqlExpressionExecutor
    INTERNAL STATIC METHOD CompileValue(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS SqlExpressionPlan
        RETURN CompileOperand(expression, context)

    // Optional plans can fall back to ordinary execution on expression compilation errors.
    INTERNAL STATIC METHOD TryCompileValue(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext, plan OUT SqlExpressionPlan) AS LOGIC
        TRY
            plan := CompileValue(expression, context)
            RETURN plan != NULL
        CATCH failure AS Exception WHEN !SqlIndexHelper.IsFatalOrStorageException(failure)
            plan := NULL
            RETURN FALSE
        END TRY

    INTERNAL STATIC METHOD CompilePredicate(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS SqlExpressionPlan
        RETURN CompilePredicateNode(expression, context)

    PRIVATE STATIC METHOD IsSourceTableColumn(nameExpr AS SqlNameExpressionContext, ;
        selectCtx AS FoxSelectContext, context AS SqlExpressionEvaluationContext) AS LOGIC
        IF nameExpr == NULL .OR. nameExpr:IsMemoryVariable(context:TableAliases)
            RETURN FALSE
        ENDIF
        IF context:TableAliases IS SqlAliasScope VAR aliasScope
            IF aliasScope:TryResolveField(nameExpr, OUT VAR _, OUT VAR scopeDepth, FALSE)
                RETURN scopeDepth == 0
            ENDIF
            RETURN !String.IsNullOrEmpty(nameExpr:Table) .AND. ;
                   nameExpr:TryResolveQualifier(context:TableAliases, OUT VAR _)
        ENDIF
        IF !String.IsNullOrEmpty(nameExpr:Table)
            RETURN nameExpr:TryResolveQualifier(context:TableAliases, OUT VAR _)
        ENDIF
        IF selectCtx == NULL .OR. selectCtx:TableList == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR tableName IN selectCtx:TableList
            VAR rdd := SqlWorkarea.TryGetRdd((STRING)tableName)
            IF rdd != NULL .AND. rdd:FieldIndex(nameExpr:Name) > 0
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD TryResolveNameTable(nameExpr AS SqlNameExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, tableName OUT STRING) AS LOGIC
        tableName := NULL
        IF nameExpr == NULL .OR. nameExpr:IsMemoryVariable(tableAliases)
            RETURN FALSE
        ENDIF
        IF tableAliases IS SqlAliasScope VAR aliasScope
            RETURN aliasScope:TryResolveField(nameExpr, OUT tableName, OUT VAR _, FALSE)
        ENDIF
        IF !String.IsNullOrEmpty(nameExpr:Table)
            tableName := SqlEngine.ResolveSourceTable(nameExpr:Table, tableAliases)
            RETURN !String.IsNullOrEmpty(tableName)
        ENDIF
        IF tableAliases != NULL
            FOREACH VAR candidate IN tableAliases:Values
                VAR rdd := SqlWorkarea.TryGetRdd(candidate)
                IF rdd != NULL .AND. rdd:FieldIndex(nameExpr:Name) > 0
                    tableName := candidate
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD TryCompileGroupedOperand(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext, plan OUT SqlExpressionPlan, ;
        resolvingAliases := NULL AS HashSet<STRING>) AS LOGIC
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
            IF SqlEngine.TryMatchGroupExpressionIndex(expression, context:TableAliases, aggCtx, OUT VAR matchedGroupIndex)
                plan := SqlExpressionPlan{}
                plan:Kind := SqlExpressionPlanKind.GroupKey
                plan:GroupScope := groupScope
                plan:SlotIndex := matchedGroupIndex + 1
                RETURN TRUE
            ENDIF
        ENDIF

        IF expression IS SqlNameExpressionContext VAR nameExpr
            IF String.IsNullOrEmpty(nameExpr:Table) .AND. selectCtx:FieldSelectionList != NULL
                FOR LOCAL selectIndex := 0 AS INT TO selectCtx:FieldSelectionList:Count - 1
                    VAR selAlias := selectCtx:FieldSelectionList[selectIndex]:Alias
                    IF !String.IsNullOrEmpty(selAlias) .AND. ;
                       nameExpr:Name:Equals(selAlias, StringComparison.OrdinalIgnoreCase)
                        IF resolvingAliases == NULL .OR. !resolvingAliases:Contains(selAlias)
                            VAR nextSeen := IIF(resolvingAliases != NULL, ;
                                HashSet<STRING>{resolvingAliases, StringComparer.OrdinalIgnoreCase}, ;
                                HashSet<STRING>{StringComparer.OrdinalIgnoreCase})
                            nextSeen:Add(selAlias)
                            VAR aliasedExpr := selectCtx:FieldSelectionList[selectIndex]:Expression
                            IF TryCompileGroupedOperand(aliasedExpr, context, OUT plan, nextSeen)
                                RETURN TRUE
                            ENDIF
                            plan := CompileOperand(aliasedExpr, context)
                            RETURN TRUE
                        ENDIF
                    ENDIF
                NEXT
            ENDIF

            VAR groupExpressions := aggCtx:GroupExpressions
            LOCAL hasResolvedName := TryResolveNameTable(nameExpr, context:TableAliases, OUT VAR resolvedNameTable) AS LOGIC
            FOR LOCAL i := 0 AS INT TO groupExpressions:Count - 1
                IF groupExpressions[i] IS SqlNameExpressionContext VAR groupName
                    IF nameExpr:Name:Equals(groupName:Name, StringComparison.OrdinalIgnoreCase)
                        LOCAL sameTable AS LOGIC
                        IF hasResolvedName .AND. TryResolveNameTable(groupName, context:TableAliases, OUT VAR resolvedGroupTable)
                            sameTable := String.Equals(resolvedNameTable, resolvedGroupTable, StringComparison.OrdinalIgnoreCase)
                        ELSE
                            sameTable := String.IsNullOrEmpty(nameExpr:Table) .OR. String.IsNullOrEmpty(groupName:Table) .OR. ;
                                nameExpr:Table:Equals(groupName:Table, StringComparison.OrdinalIgnoreCase)
                        ENDIF
                        IF sameTable
                            plan := SqlExpressionPlan{}
                            plan:Kind := SqlExpressionPlanKind.GroupKey
                            plan:GroupScope := groupScope
                            plan:SlotIndex := i + 1
                            RETURN TRUE
                        ENDIF
                    ENDIF
                ENDIF
            NEXT

            IF IsSourceTableColumn(nameExpr, selectCtx, context)
                THROW Error{"Column '" + nameExpr:Name + "' must appear in GROUP BY or be used in an aggregate"}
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

    PRIVATE STATIC METHOD TryResolveDirectField(nameExpr AS SqlNameExpressionContext, ;
        context AS SqlExpressionEvaluationContext, tableName OUT STRING, fieldRdd OUT IRdd, fieldPos OUT DWORD) AS LOGIC
        tableName := NULL
        fieldRdd := NULL
        fieldPos := 0
        IF context:CheckTarget != NULL .AND. nameExpr != NULL .AND. !nameExpr:IsMemoryVariable(context:TableAliases)
            VAR target := context:CheckTarget
            IF String.IsNullOrEmpty(nameExpr:Table) .OR. String.Equals(nameExpr:Table, target:Alias, StringComparison.OrdinalIgnoreCase)
                fieldPos := (DWORD)target:FieldIndex(nameExpr:Name)
                IF fieldPos > 0
                    fieldRdd := target
                    tableName := target:Alias
                    RETURN TRUE
                ENDIF
            ENDIF
        ENDIF
        IF nameExpr == NULL .OR. context:NullExtendedTables == NULL .OR. ;
           context:NullExtendedTables:Count == 0 .OR. nameExpr:IsMemoryVariable(context:TableAliases)
            RETURN FALSE
        ENDIF
        IF context:TableAliases IS SqlAliasScope VAR aliasScope
            IF aliasScope:TryResolveField(nameExpr, OUT VAR scopedTable, OUT VAR _, FALSE) .AND. ;
               context:NullExtendedTables:ContainsKey(scopedTable)
                VAR scopedRdd := SqlWorkarea.TryGetRdd(scopedTable)
                IF scopedRdd != NULL
                    VAR scopedPos := scopedRdd:FieldIndex(nameExpr:Name)
                    IF scopedPos > 0
                        tableName := scopedTable
                        fieldRdd := scopedRdd
                        fieldPos := (DWORD)scopedPos
                        RETURN TRUE
                    ENDIF
                ENDIF
            ENDIF
            RETURN FALSE
        ENDIF
        IF !String.IsNullOrEmpty(nameExpr:Table)
            VAR resolved := SqlEngine.ResolveSourceTable(nameExpr:Table, context:TableAliases)
            IF !String.IsNullOrEmpty(resolved) .AND. context:NullExtendedTables:ContainsKey(resolved)
                VAR rdd := SqlWorkarea.TryGetRdd(resolved)
                IF rdd != NULL
                    VAR pos := rdd:FieldIndex(nameExpr:Name)
                    IF pos > 0
                        tableName := resolved
                        fieldRdd := rdd
                        fieldPos := (DWORD)pos
                        RETURN TRUE
                    ENDIF
                ENDIF
            ENDIF
            RETURN FALSE
        ENDIF
        // For unqualified names, only bind to a nullable table if no non-nullable source owns the column.
        IF context:TableAliases != NULL
            FOREACH VAR candidate IN context:TableAliases:Values
                IF !context:NullExtendedTables:ContainsKey(candidate)
                    VAR candidateRdd := SqlWorkarea.TryGetRdd(candidate)
                    IF candidateRdd != NULL .AND. candidateRdd:FieldIndex(nameExpr:Name) > 0
                        RETURN FALSE
                    ENDIF
                ENDIF
            NEXT
        ENDIF
        FOREACH VAR nullableTable IN context:NullExtendedTables:Keys
            VAR rdd := SqlWorkarea.TryGetRdd(nullableTable)
            IF rdd != NULL
                VAR pos := rdd:FieldIndex(nameExpr:Name)
                IF pos > 0
                    tableName := nullableTable
                    fieldRdd := rdd
                    fieldPos := (DWORD)pos
                    RETURN TRUE
                ENDIF
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD ExpressionReferencesNullExtendedTable(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS LOGIC
        IF expression == NULL .OR. context:NullExtendedTables == NULL .OR. context:NullExtendedTables:Count == 0 .OR. ;
           expression IS SqlSimpleExpressionContext .OR. expression IS SqlSubqueryExpressionContext
            RETURN FALSE
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpr
            RETURN TryResolveDirectField(nameExpr, context, OUT VAR _, OUT VAR _, OUT VAR _)
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. ExpressionReferencesNullExtendedTable(child, context) })
        RETURN found

    PRIVATE STATIC METHOD CompileOperand(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS SqlExpressionPlan
        IF expression IS SqlLiteralExpressionContext VAR literal .AND. literal:Token:Type == XTokenType.NULL
            RETURN SqlExpressionPlan{} { Kind := SqlExpressionPlanKind.NullLiteral }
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
            VAR fieldPlan := SqlEngine.BindSelectField(expression, context:DirectFieldScope)
            IF fieldPlan != NULL
                RETURN fieldPlan
            ENDIF
        ELSEIF !context:UseSqlComparison .OR. (context:NullExtendedTables != NULL .AND. context:NullExtendedTables:Count > 0)
            IF expression IS SqlNameExpressionContext VAR nameExpr
                IF TryResolveDirectField(nameExpr, context, OUT VAR fieldTable, OUT VAR fieldRdd, OUT VAR fieldPos)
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
        VAR facts := SqlExpressionAnalysis.Analyze(expression)
        IF facts:ContainsNullSensitiveOperation .OR. facts:ContainsSubquery
            RETURN CompilePredicateNode(expression, context)
        ENDIF
        LOCAL source := context:ResolveExpressionSource(expression) AS STRING
        VAR operand := SqlExpressionPlan{}
        operand:Kind := SqlExpressionPlanKind.Value
        operand:IsLiteral := context:ReuseValues .AND. QueryOptimizer.IsIndexLiteral(expression)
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
               (prefix:Op:Type == XTokenType.NOT .OR. prefix:Op:Type == XTokenType.EXCLAMATIONMARK)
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
            ELSE
                node:Kind := SqlExpressionPlanKind.Compare
                node:Op := IIF(comparison:Op:Type == XTokenType.POUND, XTokenType.NEQ, comparison:Op:Type)
            ENDIF
            node:Left := CompileOperand(comparison:Left, context)
            node:Right := CompileOperand(comparison:Right, context)
        ELSEIF expression IS SqlIsNullExpressionContext VAR isNullExpr
            node:Kind := SqlExpressionPlanKind.IsNull
            node:Negated := isNullExpr:IsNegated
            node:Left := CompileOperand(isNullExpr:Expr, context)
        ELSEIF expression IS SqlLikeExpressionContext VAR likeExpr
            node:Kind := SqlExpressionPlanKind.LikeOp
            node:Negated := likeExpr:IsNegated
            node:Left := CompileOperand(likeExpr:ValueExpression, context)
            node:Right := CompileOperand(likeExpr:PatternExpression, context)
        ELSEIF expression IS SqlBetweenExpressionContext VAR betweenExpr
            node:Kind := SqlExpressionPlanKind.BetweenOp
            node:Negated := betweenExpr:IsNegated
            node:Left := CompileOperand(betweenExpr:ValueExpression, context)
            node:Items := List<SqlExpressionPlan>{2}
            node:Items:Add(CompileOperand(betweenExpr:LowerExpression, context))
            node:Items:Add(CompileOperand(betweenExpr:UpperExpression, context))
        ELSEIF expression IS SqlCastExpressionContext VAR castExpr
            node:Kind := SqlExpressionPlanKind.CastOp
            node:CastSpec := castExpr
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
            node:Op := IIF(quantifiedExpression:Op:Type == XTokenType.POUND, XTokenType.NEQ, quantifiedExpression:Op:Type)
            node:Left := CompileOperand(quantifiedExpression:ValueExpression, context)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            node:Kind := SqlExpressionPlanKind.Bool
            node:Subquery := scalarExpression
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
                IF !SqlFunctionMetadata.IsSqlScalar(functionCall)
                    node:ValueEvaluator := CompileFunctionEvaluator(functionCall:FunctionToken, node:Items:Count)
                ENDIF
            ENDIF
        ELSEIF expression IS SqlBinaryExpressionContext VAR arithmeticExpression
            node:Kind := SqlExpressionPlanKind.Arithmetic
            node:OperatorToken := arithmeticExpression:Op
            node:Left := CompileOperand(arithmeticExpression:Left, context)
            node:Right := CompileOperand(arithmeticExpression:Right, context)
            node:ValueEvaluator := CompileOperationEvaluator(arithmeticExpression:Op, FALSE)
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
        RETURN node
END CLASS

END NAMESPACE
