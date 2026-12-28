//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlInMemoryPlanner
    PRIVATE STATIC METHOD HasUngroupedInnerColumnOutsideAggregate(expression AS SqlExpressionContext, ;
        innerAliases AS IDictionary<STRING,STRING>, innerTable AS STRING, innerRdd AS IRdd, ;
        insideAggregate := FALSE AS LOGIC) AS LOGIC
        IF expression == NULL .OR. insideAggregate
            RETURN FALSE
        ENDIF
        IF expression IS SqlAggregateExpressionContext
            RETURN FALSE
        ENDIF
        IF expression IS SqlNameExpressionContext VAR field .AND. !field:IsMemoryVariable(innerAliases)
            IF !String.IsNullOrEmpty(field:Table)
                IF innerAliases != NULL .AND. innerAliases:TryGetValue(field:Table, OUT VAR resolved) .AND. ;
                   String.Equals(resolved, innerTable, StringComparison.OrdinalIgnoreCase)
                    RETURN TRUE
                ENDIF
                RETURN FALSE
            ENDIF
            RETURN innerRdd != NULL .AND. innerRdd:FieldIndex(field:Name) > 0
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => ;
            found := found .OR. HasUngroupedInnerColumnOutsideAggregate(child, innerAliases, innerTable, innerRdd, FALSE) })
        RETURN found

    INTERNAL STATIC METHOD IsSimple(query AS FoxSelectContext, kind AS SqlInMemorySubqueryKind, ;
        ignoreUnionBranches := FALSE AS LOGIC) AS LOGIC
        IF !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .OR. query == NULL .OR. ;
           query:TableList:Count != 1 .OR. query:Joins:Count != 0 .OR. !SqlQueryFacts.HasSimpleSubqueryOutput(query, ignoreUnionBranches)
            RETURN FALSE
        ENDIF
        VAR rawInnerTable := (STRING)query:TableList[0]
        IF !Used(rawInnerTable)
            RETURN FALSE
        ENDIF
        IF SqlExpressionAnalysis.Analyze(query:WhereClause):ContainsSubquery
            RETURN FALSE
        ENDIF
        IF kind == SqlInMemorySubqueryKind.Exists
            RETURN !SqlQueryFacts.HasNestedProjection(query)
        ENDIF
        IF query:SelectList:Count != 1
            RETURN FALSE
        ENDIF
        VAR projExpr := query:SelectList[0]
        RETURN projExpr != NULL .AND. !(projExpr IS SqlWildcardExpressionContext) .AND. ;
               !SqlExpressionAnalysis.Analyze(projExpr):ContainsSubquery

    INTERNAL STATIC METHOD TryBuild(query AS FoxSelectContext, kind AS SqlInMemorySubqueryKind, ;
        aliasScope AS SqlAliasScope, innerTable AS STRING, innerRdd AS IRdd, ;
        inheritedNulls AS Dictionary<STRING,LOGIC>, ;
        plan OUT SqlInMemorySubqueryPlan, owner AS SqlCorrelationScope, volatileOwner := FALSE AS LOGIC) AS LOGIC
        plan := NULL
        IF kind == SqlInMemorySubqueryKind.Exists
            IF query:IsDistinct .AND. !SqlSubqueryEligibility.CanSkipMaterializedExistsProjection(query)
                RETURN FALSE
            ENDIF
            SqlSubqueryEligibility.ValidateExistsProjection(query, aliasScope)
            IF aliasScope:Parent == NULL
                FOREACH VAR item IN query:SelectList
                    SqlProjectionValidation.ValidateProjectionType(item, aliasScope, query)
                NEXT
            ENDIF
        ENDIF

        // A projection can change which records qualify on the next scan.
        VAR stable := !volatileOwner .AND. SqlExpressionSafety.HasStableQueryExpressions(query, SqlReuseScope.Correlated, ;
            kind == SqlInMemorySubqueryKind.Exists)
        VAR evalContext := SqlExpressionEvaluationContext{aliasScope, NULL, NULL, inheritedNulls, TRUE}
        IF stable .AND. SqlSubqueryEligibility.CanBindSubqueryFields(owner, query)
            evalContext:DirectFieldScope := aliasScope
        ENDIF
        LOCAL valuePlan := NULL AS SqlExpressionPlan
        LOCAL aggContext := NULL AS SqlAggregateExecution
        LOCAL groupScope := NULL AS SqlGroupEvaluationScope
        VAR binding := SqlProjectionBinding{}

        IF kind != SqlInMemorySubqueryKind.Exists
            VAR projExpr := query:SelectList[0]
            // Only execute callbacks after committing to a result path.
            VAR membership := kind == SqlInMemorySubqueryKind.ValueList
            VAR inference := SqlFunctionInference{aliasScope, query:DerivedTables, NULL, NULL, !membership .AND. aliasScope:Parent != NULL}
            IF SqlDialectEvaluator.Current:ProjectionSamples(projExpr, inference) != NULL
                RETURN FALSE
            ENDIF
            VAR projectionContext := evalContext
            VAR aggregates := List<SqlAggregateExpressionContext>{}
            SqlAggregateAnalysis.CollectAggregates(projExpr, aggregates)
            IF aggregates:Count > 0 .AND. (membership .OR. ;
               HasUngroupedInnerColumnOutsideAggregate(projExpr, aliasScope, innerTable, innerRdd))
                RETURN FALSE
            ENDIF
            // A scalar UNION collects projected values before deciding cardinality.
            // A result field cached by the outer query cannot replace the binding.
            binding := SqlProjectionBinder.BindProjection(projExpr, NULL, inference, kind != SqlInMemorySubqueryKind.ScalarBranch, membership)
            IF !membership
                IF binding:Column == NULL
                    RETURN FALSE
                ENDIF
                IF aggregates:Count > 0
                    aggContext := SqlAggregatePlanner.PrepareSelectAggregation(query, evalContext, FALSE)
                    groupScope := SqlGroupEvaluationScope{query, aggContext}
                    projectionContext := SqlExpressionEvaluationContext{aliasScope, NULL, groupScope, inheritedNulls, TRUE}
                ENDIF
            ENDIF
            IF !SqlSubqueryEligibility.CanBypassSubqueryStorage(projExpr, binding:Column, aliasScope) .OR. ;
               !SqlExpressionExecutor.TryCompileValue(projExpr, projectionContext, OUT valuePlan)
                RETURN FALSE
            ENDIF
            valuePlan:ValidateProjection()
        ENDIF

        LOCAL wherePlan := NULL AS SqlExpressionPlan
        LOCAL probeAliases := NULL AS SqlAliasScope
        LOCAL innerBitmap := NULL AS RecordBitmap
        IF query:WhereClause != NULL
            TRY
                wherePlan := SqlExpressionExecutor.CompilePredicate(query:WhereClause, evalContext)
            CATCH failure AS Exception
                IF kind == SqlInMemorySubqueryKind.Exists .OR. SqlErrors.IsFatalOrStorageException(failure)
                    THROW
                ENDIF
                RETURN FALSE
            END TRY
            IF stable .AND. aggContext?:Direct:MinMaxField != NULL .AND. !aggContext:Direct:HasCount
                aggContext:DirectAccess:IndexRange := SqlOrderedAccess.TrySelectRange(query, aliasScope, wherePlan, innerRdd, ;
                    aggContext:Direct:MinMaxField, TRUE, OUT aggContext:OrderedProbe)
                IF aggContext:OrderedProbe?:IsTrial == TRUE
                    probeAliases := aliasScope
                ENDIF
            ENDIF
            LOCAL recordCount := (LONG)innerRdd:RecCount AS LONG
            IF stable .AND. recordCount > 0 .AND. RuntimeState.Optimize .AND. ;
               aggContext?:DirectAccess:IndexRange == NULL .AND. probeAliases == NULL
                VAR candidate := SqlExpressionSafety.CandidatePredicate(query:WhereClause, aliasScope, NULL, TRUE)
                VAR selection := SqlSelectBitmap.Prepare(query, candidate, aliasScope, innerTable, innerRdd, wherePlan, ;
                    IIF(aggContext == NULL, SqlDirectAggregatePlan{}, aggContext:Direct), aggContext?:OrderedProbe)
                IF selection:Kind == SqlSelectBitmapKind.DirectCount
                    aggContext:DirectAccess := selection:Aggregate
                ENDIF
                wherePlan := selection:Residual
                IF selection:IsExact .AND. aggContext != NULL
                    aggContext:DirectAccess:ExactBitmap := selection:Bitmap
                ENDIF
                IF selection:Bitmap != NULL .AND. !selection:Bitmap:IsAllMatch()
                    innerBitmap := selection:Bitmap
                ENDIF
            ENDIF
        ENDIF

        plan := SqlInMemorySubqueryPlan{} { ;
            ProbeAliases := probeAliases, ;
            InnerTable := innerTable, ;
            BoundSource := IIF(evalContext:DirectFieldScope != NULL, innerRdd, NULL), ;
            WherePlan := wherePlan, ;
            ValuePlan := valuePlan, ;
            AggregationContext := aggContext, ;
            GroupScope := groupScope, ;
            Binding := binding, ;
            IsDistinct := query:IsDistinct, ;
            CanStopEarly := (kind == SqlInMemorySubqueryKind.Exists .OR. ;
                (kind == SqlInMemorySubqueryKind.Scalar .AND. aggContext == NULL .AND. ;
                 SqlExpressionSafety.SafeOperandType(query:SelectList[0], aliasScope) != NULL)) .AND. ;
                SqlExpressionSafety.IsSafeEarlyExitPredicate(query:WhereClause, aliasScope), ;
            InnerBitmap := innerBitmap }
        RETURN TRUE
END CLASS

END NAMESPACE
