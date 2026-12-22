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
    MEMBER LikeOp := 13
    MEMBER BetweenOp := 14
    MEMBER CastOp := 15
    MEMBER ContainsOp := 16
    MEMBER GroupKey := 17
    MEMBER AggregateRef := 18
    MEMBER FieldRef := 19
    MEMBER NullLiteral := 20
END ENUM

/// Holds the active aggregate group during single-compile grouped expression evaluation.
INTERNAL CLASS SqlGroupEvaluationScope
    INTERNAL SelectContext AS FoxSelectContext
    INTERNAL AggregationContext AS SqlSelectAggregationContext
    INTERNAL CurrentGroup AS SqlAggregateGroup

    INTERNAL CONSTRUCTOR(selectContext AS FoxSelectContext, aggregationContext AS SqlSelectAggregationContext)
        SELF:SelectContext := selectContext
        SELF:AggregationContext := aggregationContext
        RETURN
END CLASS

INTERNAL ENUM SqlInMemorySubqueryKind
    MEMBER Exists := 0
    MEMBER Scalar := 1
    MEMBER ValueList := 2
END ENUM

/// Cached compiled plan for evaluating a simple single-table subquery in memory
/// without creating a temporary DBF cursor on each outer row.
INTERNAL CLASS SqlInMemorySubqueryPlan
    INTERNAL InnerTable AS STRING
    INTERNAL BoundSource AS IRdd
    INTERNAL WherePlan AS SqlExpressionPlan
    INTERNAL ValuePlan AS SqlExpressionPlan
    INTERNAL AggregationContext AS SqlSelectAggregationContext
    INTERNAL GroupScope AS SqlGroupEvaluationScope
    INTERNAL InferredFieldDefinition AS SqlFieldDefinition
    INTERNAL IsDistinct AS LOGIC
    INTERNAL CanStopEarly AS LOGIC
    INTERNAL InnerBitmap AS RecordBitmap
END CLASS

/// Runtime result values for one subquery expression node during a single query execution.
INTERNAL CLASS SqlSubqueryResult
    INTERNAL HasRows AS LOGIC
    INTERNAL Value AS USUAL
    INTERNAL ResultFieldDefinition AS SqlFieldDefinition
    INTERNAL Values AS IList<USUAL>
    INTERNAL StaticValues AS LOGIC
    INTERNAL IsPrepared AS LOGIC
    INTERNAL ExistsEvaluator AS SqlCorrelatedExistsEvaluator
    INTERNAL InEvaluator AS SqlCorrelatedInEvaluator
    INTERNAL ScalarEvaluator AS SqlCorrelatedScalarEvaluator
    INTERNAL ScalarMemo AS SqlCorrelatedScalarMemo
    INTERNAL InMemoryPlan AS SqlInMemorySubqueryPlan
    INTERNAL InMemoryPlanUnavailable AS LOGIC

    INTERNAL PROPERTY HasDecorrelatedEvaluator AS LOGIC GET SELF:ExistsEvaluator != NULL .OR. SELF:InEvaluator != NULL .OR. SELF:ScalarEvaluator != NULL
END CLASS

/// Per-execution storage mapping parsed subquery AST nodes to their prepared runtime results,
/// keeping parsed AST nodes free of mutable execution state.
INTERNAL CLASS SqlSubqueryResultStore
    INTERNAL StableSelect AS LOGIC
    PRIVATE _results AS Dictionary<SqlSubqueryExpressionContext, SqlSubqueryResult>

    INTERNAL CONSTRUCTOR()
        SELF:_results := Dictionary<SqlSubqueryExpressionContext, SqlSubqueryResult>{}
        RETURN

    INTERNAL METHOD GetOrCreate(expression AS SqlSubqueryExpressionContext) AS SqlSubqueryResult
        IF !SELF:_results:TryGetValue(expression, OUT VAR result)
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
        IF expression != NULL .AND. SELF:_results:TryGetValue(expression, OUT VAR result) .AND. result:IsPrepared
            RETURN result
        ENDIF
        THROW InvalidOperationException{kind + " subquery has not been prepared for execution"}
END CLASS

/// Facts gathered from one structured expression tree. Subquery SELECT bodies
/// are separate scopes; only the subquery's value expression is visited here.
INTERNAL CLASS SqlExpressionFacts
    INTERNAL SubqueryCount AS INT
    INTERNAL ContainsSubquery AS LOGIC
    INTERNAL RequiresSqlValuePlan AS LOGIC
    INTERNAL ContainsNullSensitiveOperation AS LOGIC
    INTERNAL ContainsNegatedMembership AS LOGIC
    INTERNAL ContainsPotentiallyVolatileOperation AS LOGIC
END CLASS

INTERNAL STATIC CLASS SqlExpressionAnalysis
    PRIVATE STATIC INITONLY Empty := SqlExpressionFacts{} AS SqlExpressionFacts

    INTERNAL STATIC METHOD Analyze(expression AS SqlExpressionContext) AS SqlExpressionFacts
        IF expression == NULL .OR. expression IS SqlNameExpressionContext .OR. ;
           (expression IS SqlLiteralExpressionContext VAR literal .AND. literal:Token:Type != XTokenType.NULL)
            RETURN Empty
        ENDIF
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
            IF subquery:IsIn()
                facts:ContainsNullSensitiveOperation := TRUE
                IF negated
                    facts:ContainsNegatedMembership := TRUE
                ENDIF
            ENDIF
            childNegated := FALSE
        ELSEIF expression IS SqlLiteralExpressionContext VAR literal .AND. literal:Token:Type == XTokenType.NULL
            // The SQL parser accepts .NULL. even when the host macro compiler does not.
            facts:ContainsNullSensitiveOperation := TRUE
            facts:RequiresSqlValuePlan := TRUE
        ELSEIF expression IS SqlBetweenExpressionContext VAR rangeExpression
            facts:ContainsNullSensitiveOperation := TRUE
            facts:RequiresSqlValuePlan := facts:RequiresSqlValuePlan .OR. rangeExpression:IsFunctionCall
            childNegated := FALSE
        ELSEIF expression IS SqlCompareExpressionContext .OR. expression IS SqlLogicExpressionContext .OR. ;
               expression IS SqlIsNullExpressionContext .OR. expression IS SqlLikeExpressionContext .OR. ;
               expression IS SqlCastExpressionContext
            facts:ContainsNullSensitiveOperation := TRUE
            facts:RequiresSqlValuePlan := facts:RequiresSqlValuePlan .OR. expression IS SqlCastExpressionContext
            childNegated := FALSE
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            IF prefix:Op != NULL .AND. (prefix:Op:Type == XTokenType.NOT .OR. prefix:Op:Type == XTokenType.EXCLAMATIONMARK)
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
            IF !SqlFunctionClassification.IsPureFunction(functionCall)
                facts:ContainsPotentiallyVolatileOperation := TRUE
            ENDIF
            IF SqlFunctionClassification.IsSqlScalar(functionCall)
                facts:ContainsNullSensitiveOperation := TRUE
                facts:RequiresSqlValuePlan := TRUE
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
    INTERNAL CheckTarget AS IRdd
    INTERNAL UseSqlComparison := TRUE AS LOGIC
    INTERNAL ReuseValues AS LOGIC
    INTERNAL TableAliases AS IDictionary<STRING,STRING>
    INTERNAL DirectFieldScope AS SqlAliasScope
    INTERNAL GroupExpressionSourceResolver AS Func<SqlExpressionContext,STRING>
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL GroupScope AS SqlGroupEvaluationScope
    INTERNAL NullExtendedTables AS Dictionary<STRING,LOGIC>

    INTERNAL CONSTRUCTOR(tableAliases AS IDictionary<STRING,STRING>, ;
        groupExpressionSourceResolver := NULL AS Func<SqlExpressionContext,STRING>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore, ;
        groupScope := NULL AS SqlGroupEvaluationScope, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>, selectPlan := FALSE AS LOGIC)
        SELF:TableAliases := tableAliases
        SELF:ReuseValues := selectPlan .AND. RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
        SELF:GroupExpressionSourceResolver := groupExpressionSourceResolver
        SELF:SubqueryResults := subqueryResults
        SELF:GroupScope := groupScope
        SELF:NullExtendedTables := nullExtendedTables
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
                IF !SqlFunctionClassification.IsSqlScalar(functionCall)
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
    INTERNAL UseExactMembership AS LOGIC
    INTERNAL CastSpec AS SqlCastExpressionContext
    INTERNAL GroupScope AS SqlGroupEvaluationScope
    INTERNAL SlotIndex AS INT
    INTERNAL FieldTable AS STRING
    INTERNAL FieldRdd AS IRdd
    INTERNAL FieldPosition AS DWORD
    INTERNAL NullExtendedTables AS Dictionary<STRING,LOGIC>
    INTERNAL IsLiteral AS LOGIC
    INTERNAL ReuseList AS LOGIC
    INTERNAL LiteralList AS LOGIC
    PRIVATE _literalValue AS USUAL
    PRIVATE _listValues AS USUAL[]
    PRIVATE _membership AS SqlMembershipBucket
    PRIVATE _membershipProbes AS INT

    INTERNAL STATIC METHOD ForField(rdd AS IRdd, position AS DWORD) AS SqlExpressionPlan
        RETURN SqlExpressionPlan{}{Kind := SqlExpressionPlanKind.FieldRef, FieldRdd := rdd, FieldPosition := position}

    INTERNAL UseSqlComparison := TRUE AS LOGIC

    INTERNAL METHOD Value() AS USUAL
        IF SELF:Kind == SqlExpressionPlanKind.FieldRef
            IF SELF:NullExtendedTables != NULL .AND. ;
               SELF:NullExtendedTables:TryGetValue(SELF:FieldTable, OUT VAR isNullExtended) .AND. isNullExtended
                RETURN SqlValue.NullValue
            ENDIF
            RETURN SqlValue.FromField(SELF:FieldRdd:GetValue((INT)SELF:FieldPosition))
        ELSEIF SELF:Kind == SqlExpressionPlanKind.GroupKey
            RETURN SELF:GroupScope:CurrentGroup:KeyValues[SELF:SlotIndex]
        ELSEIF SELF:Kind == SqlExpressionPlanKind.AggregateRef
            RETURN SqlEngine.GetAggregateValueBySlot(SELF:SlotIndex, SELF:GroupScope:CurrentGroup, SELF:Op)
        ENDIF
        IF SELF:Subquery != NULL .AND. SELF:Subquery:IsScalar()
            VAR scalarValue := SELF:GetScalarValue()
            IF IsNil(scalarValue)
                RETURN SqlValue.NullValue
            ENDIF
            RETURN scalarValue
        ENDIF
        IF SELF:IsLiteral .AND. SELF:ValueBlock == NULL
            RETURN SELF:_literalValue
        ENDIF
        IF SELF:ValueBlock != NULL
            VAR result := SELF:ValueBlock:Eval()
            // Outside FoxPro the macro compiler returns NIL for database NULLs.
            IF IsNil(result) .AND. RuntimeState.Dialect != XSharpDialect.FoxPro
                result := SqlValue.NullValue
            ENDIF
            IF SELF:IsLiteral
                SELF:_literalValue := result
                SELF:ValueBlock := NULL
            ENDIF
            RETURN result
        ENDIF
        SWITCH SELF:Kind
        CASE SqlExpressionPlanKind.NullLiteral
            RETURN SqlValue.NullValue
        CASE SqlExpressionPlanKind.Compare
        CASE SqlExpressionPlanKind.InOp
        CASE SqlExpressionPlanKind.NotOp
        CASE SqlExpressionPlanKind.AndOp
        CASE SqlExpressionPlanKind.OrOp
        CASE SqlExpressionPlanKind.Exists
        CASE SqlExpressionPlanKind.Quantified
        CASE SqlExpressionPlanKind.LikeOp
        CASE SqlExpressionPlanKind.BetweenOp
        CASE SqlExpressionPlanKind.ContainsOp
            RETURN StateValue(SELF:Evaluate())
        CASE SqlExpressionPlanKind.IsNull
            LOCAL isNullVal := IsUnknown(SELF:Left:Value()) AS LOGIC
            RETURN IIF(SELF:Negated, !isNullVal, isNullVal)
        CASE SqlExpressionPlanKind.CastOp
            RETURN SELF:EvaluateCast()
        CASE SqlExpressionPlanKind.FunctionCall
            RETURN SELF:EvaluateFunction()
        CASE SqlExpressionPlanKind.Arithmetic
        CASE SqlExpressionPlanKind.Prefix
            RETURN SELF:EvaluateMacroOperation()
        END SWITCH
        RETURN NIL

    PRIVATE METHOD GetScalarValue() AS USUAL
        IF SELF:SubqueryResults != NULL
            VAR result := SELF:SubqueryResults:GetRequired(SELF:Subquery, "Scalar")
            IF result:ScalarEvaluator != NULL
                RETURN result:ScalarEvaluator:Evaluate()
            ENDIF
            RETURN result:Value
        ENDIF
        RETURN SELF:Subquery:Value

    PRIVATE METHOD GetExistsHasRows() AS LOGIC
        IF SELF:SubqueryResults != NULL
            VAR result := SELF:SubqueryResults:GetRequired(SELF:Subquery, "EXISTS")
            IF result:ExistsEvaluator != NULL
                RETURN result:ExistsEvaluator:HasRows()
            ENDIF
            RETURN result:HasRows
        ENDIF
        RETURN SELF:Subquery:HasRows

    // Delay allocation until the second probe. One-row and highly selective
    // queries often consume a prepared list only once.
    PRIVATE METHOD MembershipLookup(candidate AS USUAL, values AS IList<USUAL>, ;
        order := XTokenType.EQ AS XTokenType) AS SqlMembershipBucket
        IF values:Count < 16 .OR. IsUnknown(candidate)
            RETURN NULL
        ENDIF
        IF SELF:_membershipProbes < 2
            SELF:_membershipProbes++
            IF SELF:_membershipProbes == 2
                SELF:_membership := SqlMembershipBucket.TryBuild(values, order)
            ENDIF
        ENDIF
        RETURN IIF(SELF:_membership != NULL .AND. SELF:_membership:Compatible(candidate), SELF:_membership, NULL)

    INTERNAL STATIC METHOD IsUnknown(value AS USUAL) AS LOGIC
        RETURN IsNil(value) .OR. value:IsNull

    INTERNAL STATIC METHOD StateValue(state AS SqlTriState) AS USUAL
        IF state == SqlTriState.Unknown
            RETURN SqlValue.NullValue
        ENDIF
        RETURN state == SqlTriState.True

    PRIVATE STATIC METHOD CompareStringsSql(leftStr AS STRING, rightStr AS STRING, op AS XTokenType) AS LOGIC
        IF op == XTokenType.EEQ
            RETURN SqlEqualityValueComparer.Instance:EqualText(leftStr, rightStr)
        ENDIF
        VAR comparison := IIF(SqlEqualityValueComparer.General, StringComparison.OrdinalIgnoreCase, StringComparison.Ordinal)
        LOCAL ansiOn := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) AS LOGIC
        LOCAL cmp AS INT
        IF ansiOn
            LOCAL maxLen := Math.Max(leftStr:Length, rightStr:Length) AS INT
            IF leftStr:Length < maxLen
                leftStr := leftStr:PadRight(maxLen)
            ENDIF
            IF rightStr:Length < maxLen
                rightStr := rightStr:PadRight(maxLen)
            ENDIF
            cmp := String.Compare(leftStr, rightStr, comparison)
        ELSE
            // VFP 9 SET ANSI OFF: compare up to the shorter string's length.
            LOCAL minLen := Math.Min(leftStr:Length, rightStr:Length) AS INT
            cmp := String.Compare(leftStr, 0, rightStr, 0, minLen, comparison)
        ENDIF
        SWITCH op
        CASE XTokenType.EQ;  RETURN cmp == 0
        CASE XTokenType.NEQ; RETURN cmp != 0
        CASE XTokenType.LT;  RETURN cmp < 0
        CASE XTokenType.LTE; RETURN cmp <= 0
        CASE XTokenType.GT;  RETURN cmp > 0
        CASE XTokenType.GTE; RETURN cmp >= 0
        END SWITCH
        RETURN FALSE

    PRIVATE STATIC METHOD CompareRangeBound(value AS USUAL, bound AS USUAL, op AS XTokenType) AS SqlTriState
        IF IsUnknown(value) .OR. IsUnknown(bound)
            RETURN SqlTriState.Unknown
        ENDIF
        VAR valueType := UsualType(value)
        VAR boundType := UsualType(bound)
        VAR valueIsText := valueType == __UsualType.String .OR. valueType == __UsualType.Memo
        VAR boundIsText := boundType == __UsualType.String .OR. boundType == __UsualType.Memo
        IF valueIsText != boundIsText
            THROW Error{"Incompatible operand types in BETWEEN"}
        ENDIF
        IF valueIsText .AND. !RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
            VAR text := value:ToString()
            VAR boundText := bound:ToString()
            VAR comparison := String.Compare(text, 0, boundText, 0, boundText:Length, StringComparison.Ordinal)
            VAR matches := IIF(op == XTokenType.GTE, comparison >= 0, comparison <= 0)
            RETURN IIF(matches, SqlTriState.True, SqlTriState.False)
        ENDIF
        RETURN CompareValues(value, bound, op)

    PRIVATE STATIC METHOD ToComparisonDateTime(value AS USUAL, valueType AS DWORD) AS DateTime
        IF valueType == __UsualType.Date
            VAR d := (DATE)value
            RETURN IIF(d:IsEmpty, DateTime.MinValue, DateTime{d:Year, d:Month, d:Day})
        ENDIF
        RETURN (DateTime)value

    INTERNAL STATIC METHOD CompareValues(leftValue AS USUAL, rightValue AS USUAL, op AS XTokenType, useSqlComparison := TRUE AS LOGIC) AS SqlTriState
        IF IsUnknown(leftValue) .OR. IsUnknown(rightValue)
            RETURN SqlTriState.Unknown
        ENDIF
        VAR leftType := UsualType(leftValue)
        VAR rightType := UsualType(rightValue)
        IF useSqlComparison .AND. (leftType == __UsualType.String .OR. leftType == __UsualType.Memo) .AND. ;
           (rightType == __UsualType.String .OR. rightType == __UsualType.Memo)
            RETURN IIF(CompareStringsSql(leftValue:ToString(), rightValue:ToString(), op), ;
                SqlTriState.True, SqlTriState.False)
        ENDIF
        IF (leftType == __UsualType.Date .OR. leftType == __UsualType.DateTime) .AND. ;
           (rightType == __UsualType.Date .OR. rightType == __UsualType.DateTime)
            LOCAL cmp := ToComparisonDateTime(leftValue, leftType):CompareTo( ;
                ToComparisonDateTime(rightValue, rightType)) AS INT
            LOCAL dateMatches := FALSE AS LOGIC
            SWITCH op
            CASE XTokenType.EQ
            CASE XTokenType.EEQ
                dateMatches := cmp == 0
            CASE XTokenType.NEQ
            CASE XTokenType.POUND
                dateMatches := cmp != 0
            CASE XTokenType.LT
                dateMatches := cmp < 0
            CASE XTokenType.LTE
                dateMatches := cmp <= 0
            CASE XTokenType.GT
                dateMatches := cmp > 0
            CASE XTokenType.GTE
                dateMatches := cmp >= 0
            END SWITCH
            RETURN IIF(dateMatches, SqlTriState.True, SqlTriState.False)
        ENDIF
        LOCAL matches := FALSE AS LOGIC
        SWITCH op
        CASE XTokenType.EQ
            matches := leftValue = rightValue
        CASE XTokenType.EEQ
            matches := leftValue == rightValue
        CASE XTokenType.NEQ
        CASE XTokenType.POUND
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

    PRIVATE METHOD MembershipState(candidate AS USUAL, values AS IList<USUAL>, reusable AS LOGIC) AS SqlTriState
        VAR count := values:Count
        IF count == 0
            RETURN IIF(SELF:Negated, SqlTriState.True, SqlTriState.False)
        ENDIF
        IF IsUnknown(candidate)
            RETURN SqlTriState.Unknown
        ENDIF
        IF reusable .AND. !SELF:UseExactMembership
            VAR bucket := SELF:MembershipLookup(candidate, values)
            IF bucket != NULL
                RETURN bucket:Evaluate(candidate, SELF:Negated)
            ENDIF
        ENDIF
        LOCAL hasNull := FALSE AS LOGIC
        LOCAL found := FALSE AS LOGIC
        FOR VAR i := 0 TO count - 1
            VAR value := values[i]
            IF IsUnknown(value)
                hasNull := TRUE
            ELSE
                LOCAL matched AS LOGIC
                IF !SELF:UseExactMembership
                    matched := CompareValues(candidate, value, XTokenType.EQ) == SqlTriState.True
                ELSE
                    matched := candidate = value
                ENDIF
                IF matched
                    found := TRUE
                ENDIF
            ENDIF
        NEXT
        RETURN MembershipResult(found, hasNull, SELF:Negated)

    INTERNAL STATIC METHOD MembershipResult(found AS LOGIC, hasNull AS LOGIC, negated AS LOGIC) AS SqlTriState
        IF found
            RETURN IIF(negated, SqlTriState.False, SqlTriState.True)
        ENDIF
        IF hasNull
            RETURN SqlTriState.Unknown
        ENDIF
        RETURN IIF(negated, SqlTriState.True, SqlTriState.False)

    /// Iterative two-pointer SQL LIKE matcher (% = any 0..N chars, _ = any 1 char).
    INTERNAL STATIC METHOD SqlLikeMatch(text AS STRING, pattern AS STRING) AS LOGIC
        LOCAL tIdx := 0 AS INT
        LOCAL pIdx := 0 AS INT
        LOCAL starIdx := -1 AS INT
        LOCAL matchIdx := 0 AS INT
        LOCAL tLen := text:Length AS INT
        LOCAL pLen := pattern:Length AS INT
        DO WHILE tIdx < tLen
            IF pIdx < pLen .AND. (pattern[pIdx] == c'_' .OR. pattern[pIdx] == text[tIdx])
                tIdx++
                pIdx++
            ELSEIF pIdx < pLen .AND. pattern[pIdx] == c'%'
                starIdx := pIdx
                matchIdx := tIdx
                pIdx++
            ELSEIF starIdx >= 0
                pIdx := starIdx + 1
                matchIdx++
                tIdx := matchIdx
            ELSE
                RETURN FALSE
            ENDIF
        ENDDO
        DO WHILE pIdx < pLen .AND. pattern[pIdx] == c'%'
            pIdx++
        ENDDO
        RETURN pIdx == pLen

    PRIVATE METHOD EvaluateCast() AS USUAL
        VAR rawValue := SELF:Left:Value()
        VAR spec := SELF:CastSpec
        IF IsUnknown(rawValue)
            IF spec:Nullable:HasValue .AND. !spec:Nullable:Value
                VAR failure := Error{"CAST expression does not accept NULL values"}
                failure:SubCode := 2159u
                THROW failure
            ENDIF
            RETURN SqlValue.NullValue
        ENDIF
        SWITCH spec:TargetTypeToken
        CASE XTokenType.TYPE_CHAR
            VAR strC := rawValue:ToString()
            LOCAL targetWidth := IIF(spec:HasWidth, Math.Max(0, spec:Width), strC:Length) AS INT
            IF strC:Length > targetWidth
                RETURN strC:Substring(0, targetWidth)
            ELSEIF strC:Length < targetWidth
                RETURN strC:PadRight(targetWidth)
            ENDIF
            RETURN strC
        CASE XTokenType.TYPE_VARCHAR
            VAR strV := rawValue:ToString()
            IF spec:HasWidth .AND. strV:Length > spec:Width
                RETURN strV:Substring(0, Math.Max(0, spec:Width))
            ENDIF
            RETURN strV
        CASE XTokenType.TYPE_MEMO
            RETURN rawValue:ToString()
        CASE XTokenType.TYPE_INTEGER
            RETURN Convert.ToInt32(Math.Truncate(Convert.ToDouble(rawValue:Value, System.Globalization.CultureInfo.InvariantCulture)))
        CASE XTokenType.TYPE_NUMERIC
        CASE XTokenType.TYPE_FLOAT
        CASE XTokenType.TYPE_DOUBLE
            LOCAL numVal := Convert.ToDouble(rawValue:Value, System.Globalization.CultureInfo.InvariantCulture) AS REAL8
            IF spec:HasPrecision
                numVal := Math.Round(numVal, spec:Precision, MidpointRounding.AwayFromZero)
            ENDIF
            RETURN numVal
        CASE XTokenType.TYPE_CURRENCY
            RETURN (CURRENCY)Convert.ToDecimal(rawValue:Value, System.Globalization.CultureInfo.InvariantCulture)
        CASE XTokenType.TYPE_LOGICAL
            IF UsualType(rawValue) == __UsualType.Logic
                RETURN (LOGIC)rawValue
            ELSEIF rawValue:IsNumeric
                RETURN Convert.ToDouble(rawValue:Value) != 0.0
            ENDIF
            RETURN !String.IsNullOrEmpty(rawValue:ToString():Trim())
        CASE XTokenType.TYPE_DATE
            IF UsualType(rawValue) == __UsualType.Date
                RETURN (DATE)rawValue
            ELSEIF UsualType(rawValue) == __UsualType.DateTime
                RETURN DATE{(System.DateTime)rawValue}
            ENDIF
            RETURN CToD(rawValue:ToString())
        CASE XTokenType.TYPE_DATETIME
            IF UsualType(rawValue) == __UsualType.DateTime
                RETURN (System.DateTime)rawValue
            ELSEIF UsualType(rawValue) == __UsualType.Date
                VAR d := (DATE)rawValue
                RETURN IIF(d:IsEmpty, System.DateTime.MinValue, (System.DateTime)d)
            ENDIF
            RETURN SqlDateTime.Parse(rawValue:ToString())
        OTHERWISE
            RETURN rawValue
        END SWITCH

    PRIVATE METHOD EvaluateFunction() AS USUAL
        IF SELF:FunctionToken == NULL
            THROW Error{"SQL function expression has no function token"}
        ENDIF
        SWITCH SELF:FunctionToken:Type
        CASE XTokenType.FN_DTOT
        CASE XTokenType.FN_TTOD
            VAR argument := SELF:Items[0]:Value()
            IF IsUnknown(argument)
                RETURN SqlValue.NullValue
            ENDIF
            IF SELF:FunctionToken:Type == XTokenType.FN_DTOT
                RETURN (System.DateTime)((DATE)argument)
            ENDIF
            RETURN (DATE)((System.DateTime)argument)
        CASE XTokenType.FN_ROUND
            VAR number := SELF:Items[0]:Value()
            VAR places := SELF:Items[1]:Value()
            IF IsUnknown(number) .OR. IsUnknown(places)
                RETURN SqlValue.NullValue
            ENDIF
            RETURN Round(number, (INT)places)
        END SWITCH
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
            VAR arguments := USUAL[]{IIF(SELF:Kind == SqlExpressionPlanKind.Prefix, 1, 2)}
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
            RETURN CompareValues(SELF:Left:Value(), SELF:Right:Value(), SELF:Op, SELF:UseSqlComparison)
        CASE SqlExpressionPlanKind.InOp
            VAR candidate := SELF:Left:Value()
            IF SELF:Subquery != NULL
                VAR inResult := SELF:SubqueryResults?:GetRequired(SELF:Subquery, "IN")
                IF inResult == NULL
                    RETURN SELF:MembershipState(candidate, SELF:Subquery:Values, FALSE)
                ENDIF
                IF inResult:InEvaluator != NULL
                    RETURN inResult:InEvaluator:Evaluate(candidate, SELF:Negated)
                ENDIF
                RETURN SELF:MembershipState(candidate, inResult:Values, inResult:StaticValues)
            ENDIF
            VAR reusable := SELF:LiteralList .AND. SELF:SubqueryResults?:StableSelect == TRUE
            IF SELF:LiteralList .AND. SELF:_listValues != NULL
                RETURN SELF:MembershipState(candidate, SELF:_listValues, reusable)
            ENDIF
            // Keep the buffer private until all arguments and comparisons finish, even on reentry.
            VAR values := SELF:_listValues ?? USUAL[]{SELF:Items:Count}
            SELF:_listValues := NULL
            FOR LOCAL i := 0 AS INT TO SELF:Items:Count - 1
                values[i + 1] := SELF:Items[i]:Value()
            NEXT
            VAR membership := SELF:MembershipState(candidate, values, reusable)
            IF SELF:ReuseList
                SELF:_listValues := values
            ENDIF
            RETURN membership
        CASE SqlExpressionPlanKind.LikeOp
            VAR likeValue := SELF:Left:Value()
            VAR likePattern := SELF:Right:Value()
            IF IsUnknown(likeValue) .OR. IsUnknown(likePattern)
                RETURN SqlTriState.Unknown
            ENDIF
            VAR likeMatched := SqlLikeMatch(likeValue:ToString(), likePattern:ToString())
            IF SELF:Negated
                likeMatched := !likeMatched
            ENDIF
            RETURN IIF(likeMatched, SqlTriState.True, SqlTriState.False)
        CASE SqlExpressionPlanKind.BetweenOp
            VAR betweenVal := SELF:Left:Value()
            VAR lowerVal := SELF:Items[0]:Value()
            VAR upperVal := SELF:Items[1]:Value()
            VAR geState := CompareRangeBound(betweenVal, lowerVal, XTokenType.GTE)
            VAR leState := CompareRangeBound(betweenVal, upperVal, XTokenType.LTE)
            LOCAL inRange AS SqlTriState
            IF geState == SqlTriState.False .OR. leState == SqlTriState.False
                inRange := SqlTriState.False
            ELSEIF geState == SqlTriState.Unknown .OR. leState == SqlTriState.Unknown
                inRange := SqlTriState.Unknown
            ELSE
                inRange := SqlTriState.True
            ENDIF
            IF !SELF:Negated .OR. inRange == SqlTriState.Unknown
                RETURN inRange
            ENDIF
            RETURN IIF(inRange == SqlTriState.True, SqlTriState.False, SqlTriState.True)
        CASE SqlExpressionPlanKind.ContainsOp
            VAR needle := SELF:Left:Value()
            VAR haystack := SELF:Right:Value()
            IF IsUnknown(needle) .OR. IsUnknown(haystack)
                RETURN SqlTriState.Unknown
            ENDIF
            RETURN IIF(haystack:ToString():Contains(needle:ToString()), SqlTriState.True, SqlTriState.False)
        CASE SqlExpressionPlanKind.CastOp
            VAR castBool := SELF:EvaluateCast()
            IF IsUnknown(castBool)
                RETURN SqlTriState.Unknown
            ENDIF
            RETURN IIF((LOGIC)castBool, SqlTriState.True, SqlTriState.False)
        CASE SqlExpressionPlanKind.Quantified
            VAR leftValue := SELF:Left:Value()
            LOCAL hasUnknown := FALSE AS LOGIC
            LOCAL isAll := SELF:Subquery:LeadingToken:Type == XTokenType.ALL AS LOGIC
            VAR result := SELF:SubqueryResults?:GetRequired(SELF:Subquery, "Quantified")
            VAR membershipOp := SELF:Op == IIF(isAll, XTokenType.NEQ, XTokenType.EQ)
            LOCAL remaining := 0 AS INT
            VAR order := XTokenType.EQ
            LOCAL operands := IIF(result != NULL, result:Values, SELF:Subquery:Values) AS IEnumerable<USUAL>
            IF result?:InEvaluator != NULL
                IF !result:InEvaluator:TryGetBucket(OUT VAR bucket)
                    RETURN IIF(isAll, SqlTriState.True, SqlTriState.False)
                ENDIF
                IF membershipOp
                    RETURN bucket:Evaluate(leftValue, isAll)
                ENDIF
                operands := bucket:MultipleValues
                IF operands == NULL
                    RETURN bucket:Compare(leftValue, SELF:Op, isAll)
                ENDIF
                hasUnknown := bucket:HasNull
            ELSEIF result != NULL .AND. result:StaticValues .AND. membershipOp
                VAR lookup := SELF:MembershipLookup(leftValue, result:Values)
                IF lookup != NULL
                    RETURN lookup:Evaluate(leftValue, isAll)
                ENDIF
            ELSEIF result != NULL .AND. result:StaticValues .AND. result:Values:Count >= 16
                IF SELF:_membership != NULL .AND. SELF:_membership:Compatible(leftValue)
                    RETURN SELF:_membership:Compare(leftValue, SELF:Op, isAll)
                ENDIF
                // Early matches can be cheaper than inspecting the entire prepared list.
                order := SqlMembershipBucket.ExtremumOperator(SELF:Op, isAll)
                IF SELF:_membershipProbes < 2 .AND. order != XTokenType.EQ
                    remaining := Math.Max(16, result:Values:Count >> 1)
                ENDIF
            ENDIF
            FOREACH VAR rightValue IN operands
                remaining--
                IF remaining == 0
                    VAR summary := SELF:MembershipLookup(leftValue, result:Values, order)
                    IF summary != NULL
                        RETURN summary:Compare(leftValue, SELF:Op, isAll)
                    ENDIF
                ENDIF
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
        CASE SqlExpressionPlanKind.NullLiteral
        CASE SqlExpressionPlanKind.Bool
        CASE SqlExpressionPlanKind.Value
        CASE SqlExpressionPlanKind.FunctionCall
        CASE SqlExpressionPlanKind.Arithmetic
        CASE SqlExpressionPlanKind.Prefix
        CASE SqlExpressionPlanKind.GroupKey
        CASE SqlExpressionPlanKind.AggregateRef
        CASE SqlExpressionPlanKind.FieldRef
            VAR boolValue := SELF:Value()
            IF IsUnknown(boolValue)
                RETURN SqlTriState.Unknown
            ENDIF
            RETURN IIF((LOGIC)boolValue, SqlTriState.True, SqlTriState.False)
        CASE SqlExpressionPlanKind.IsNull
            LOCAL isNullResult := IsUnknown(SELF:Left:Value()) AS LOGIC
            IF SELF:Negated
                isNullResult := !isNullResult
            ENDIF
            RETURN IIF(isNullResult, SqlTriState.True, SqlTriState.False)
        END SWITCH
        THROW Error{"Unsupported SQL predicate"}
END CLASS

END NAMESPACE
