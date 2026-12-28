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

INTERNAL PARTIAL STATIC CLASS SqlExpressionExecutor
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
            IF aggCtx:Plan:AggregateIndexMap:TryGetValue(aggExpr, OUT VAR aggSlot)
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
            IF aggCtx:Grouping:TryMatchExpression(expression, context:TableAliases, OUT VAR matchedGroupIndex)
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

    PRIVATE STATIC METHOD CompileScalar(scalar AS SqlSubqueryExpressionContext, context AS SqlExpressionEvaluationContext, ;
        kind AS SqlExpressionPlanKind) AS SqlExpressionPlan
        VAR plan := SqlExpressionPlan{}{Kind := kind, Subquery := scalar, SubqueryResults := context:SubqueryResults}
        IF kind == SqlExpressionPlanKind.Bool
            plan:Source := scalar
            plan:UseSqlComparison := context:UseSqlComparison
        ENDIF
        RETURN plan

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
            RETURN CompileScalar(scalar, context, SqlExpressionPlanKind.Value)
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
                    RETURN SqlExpressionPlan.ForField(fieldRdd, fieldPos, fieldTable, context:NullExtendedTables)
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
END CLASS

END NAMESPACE
