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

INTERNAL STATIC CLASS SqlCorrelationScalar
    PRIVATE STATIC METHOD TryEvaluateUncorrelatedScalarBranch(branch AS FoxSelectContext, ;
        deduplicateValues AS LOGIC, evaluator OUT SqlCorrelatedScalarEvaluator) AS LOGIC
        evaluator := NULL
        IF branch == NULL .OR. branch:SelectList:Count != 1
            RETURN FALSE
        ENDIF
        VAR aggregates := List<SqlAggregateExpressionContext>{}
        SqlAggregateAnalysis.CollectAggregates(branch:SelectList[0], aggregates)
        VAR tempResult := SqlSubqueryResult{}
        IF aggregates:Count > 0
            IF !SqlInMemorySubquery.TryExecute(branch, SqlInMemorySubqueryKind.Scalar, NULL, FALSE, tempResult, TRUE)
                RETURN FALSE
            ENDIF
            evaluator := SqlCorrelatedScalarEvaluator{TRUE, tempResult:Value, FALSE}
            RETURN TRUE
        ENDIF

        // Collect every projected row so the UNION can decide cardinality after duplicate removal.
        IF !SqlInMemorySubquery.TryExecute(branch, SqlInMemorySubqueryKind.ScalarBranch, NULL, FALSE, tempResult, TRUE)
            RETURN FALSE
        ENDIF
        VAR values := tempResult:Values
        USING VAR captured := values ASTYPE SqlScalarRows
        IF values == NULL .OR. values:Count == 0
            evaluator := SqlCorrelatedScalarEvaluator{FALSE, SqlValue.NullValue, FALSE}
            RETURN TRUE
        ENDIF
        LOCAL effectiveDedupe := deduplicateValues .OR. branch:IsDistinct AS LOGIC
        LOCAL firstVal := values[0] AS USUAL
        LOCAL multiRow := FALSE AS LOGIC
        IF values:Count > 1
            IF !effectiveDedupe
                multiRow := TRUE
            ELSE
                FOR LOCAL i := 1 AS INT TO values:Count - 1
                    IF !SqlEqualityValueComparer.Instance:Equals(firstVal, values[i])
                        multiRow := TRUE
                        EXIT
                    ENDIF
                NEXT
            ENDIF
        ENDIF
        evaluator := SqlCorrelatedScalarEvaluator{TRUE, firstVal, multiRow}
        RETURN TRUE

    INTERNAL STATIC METHOD TryCreateScalar(subquery AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope) AS SqlCorrelatedScalarEvaluator
        IF outerScope == NULL
            RETURN NULL
        ENDIF
        IF subquery:UnionBranches:Count == 0
            RETURN TryCreateScalarBranch(subquery, outerScope, subquery:IsDistinct, ;
                outerScope:CanProbeCorrelation)
        ENDIF

        IF subquery:OrderByClause:Count != 0 .OR. subquery:TopExpression != NULL .OR. ;
           !String.IsNullOrEmpty(subquery:TopCount)
            RETURN NULL
        ENDIF

        // Pure UNION (all FALSE) deduplicates equal values; pure UNION ALL (all TRUE)
        // preserves duplicates. Mixed UNION / UNION ALL falls through to memoization.
        LOCAL firstUnionAll := subquery:UnionAll[0] AS LOGIC
        FOR LOCAL i := 1 AS INT TO subquery:UnionAll:Count - 1
            IF subquery:UnionAll[i] != firstUnionAll
                RETURN NULL
            ENDIF
        NEXT
        LOCAL deduplicateValues := !firstUnionAll AS LOGIC

        IF !SqlUnionSchema.AreUnionBranchSchemasCompatible(subquery, outerScope, TRUE, OUT VAR mergedField)
            RETURN NULL
        ENDIF

        VAR evaluators := List<SqlCorrelatedScalarEvaluator>{subquery:UnionBranches:Count + 1}
        FOR VAR branchIndex := 0 TO subquery:UnionBranches:Count
            VAR branch := SqlUnionPlan.UnionBranchAt(subquery, branchIndex)
            IF SqlCorrelationBinding.HasSingleBranchExternalReference(branch, outerScope, branch:WhereClause)
                VAR branchEval := TryCreateScalarBranch( ;
                    branch, outerScope, deduplicateValues .OR. branch:IsDistinct)
                IF branchEval == NULL
                    RETURN NULL
                ENDIF
                evaluators:Add(branchEval)
            ELSE
                IF !TryEvaluateUncorrelatedScalarBranch(branch, deduplicateValues, OUT VAR staticEval)
                    RETURN NULL
                ENDIF
                evaluators:Add(staticEval)
            ENDIF
        NEXT

        RETURN SqlCorrelatedScalarEvaluator{evaluators:ToArray(), deduplicateValues, mergedField}

    INTERNAL STATIC METHOD ScalarBranchSource(subquery AS FoxSelectContext) AS IRdd
        IF subquery:SelectList:Count != 1 .OR. subquery:GroupByItems:Count != 0 .OR. !SqlCorrelationBinding.SupportsBranch(subquery)
            RETURN NULL
        ENDIF

        RETURN SqlWorkarea.TryGetRdd(subquery:TableList[0])

    PRIVATE STATIC METHOD TryCreateScalarBranch(subquery AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, deduplicateValues AS LOGIC, allowProbe := FALSE AS LOGIC) AS SqlCorrelatedScalarEvaluator
        VAR innerRdd := ScalarBranchSource(subquery)
        IF outerScope == NULL .OR. innerRdd == NULL
            RETURN NULL
        ENDIF
        VAR innerTable := (STRING)subquery:TableList[0]
        VAR projExpr := SqlExpressionContext.Unwrap(subquery:SelectList[0])
        IF projExpr == NULL .OR. ;
           SqlSubqueryAnalysis.HasExternalSubqueryDependency(projExpr, subquery:TableAliases, outerScope, NULL, FALSE, subquery)
            RETURN NULL
        ENDIF

        LOCAL isAggregate := FALSE AS LOGIC
        LOCAL aggFunction := XTokenType.COUNT AS XTokenType
        LOCAL countRows := FALSE AS LOGIC
        LOCAL aggIsDistinct := FALSE AS LOGIC
        LOCAL valueExpr := projExpr AS SqlExpressionContext
        IF projExpr IS SqlAggregateExpressionContext VAR aggExpr
            aggFunction := aggExpr:FunctionToken:Type
            IF !SqlAggregateState.IsSupported(aggFunction) .OR. (aggExpr:IsStar .AND. !SqlAggregateState.IsCount(aggFunction))
                RETURN NULL
            ENDIF
            isAggregate := TRUE
            // Without a tag, updating a count in the lookup costs a second key comparison per match.
            countRows := aggExpr:IsStar .OR. (allowProbe .AND. SqlAggregateAnalysis.IsLiteralCount(aggExpr) .AND. ;
                SqlSubqueryEligibility.CanBindSubqueryFields(outerScope, subquery) .AND. SqlIndexHelper.GetOrderIntDirect(innerRdd, DBOI_ORDERCOUNT) > 0)
            aggIsDistinct := aggExpr:IsDistinct
            valueExpr := IIF(countRows, NULL, aggExpr:Argument)
        ELSE
            VAR nestedAggregates := List<SqlAggregateExpressionContext>{}
            SqlAggregateAnalysis.CollectAggregates(projExpr, nestedAggregates)
            IF nestedAggregates:Count > 0
                // Compound expressions like COUNT(*) + 1 stay on memoization / in-memory.
                RETURN NULL
            ENDIF
        ENDIF

        IF valueExpr != NULL .AND. !SqlCorrelationBinding.AreInnerScalarExpressionFieldsValid(valueExpr, subquery:TableAliases, innerTable, innerRdd)
            RETURN NULL
        ENDIF

        VAR countField := FALSE
        IF allowProbe .AND. valueExpr != NULL
            VAR field := SqlFieldBinding.EarlyExitField(valueExpr, SqlAliasScope{subquery:TableAliases}, TRUE)
            allowProbe := field != NULL
            countField := allowProbe .AND. isAggregate .AND. SqlAggregateState.IsCount(aggFunction) .AND. SqlDirectAggregatePlanner.CanCountField(field)
        ENDIF
        IF !SqlCorrelationBinding.TryBind(subquery, outerScope, allowProbe, OUT VAR scan)
            RETURN NULL
        ENDIF

        // WHERE checks scalar cardinality before evaluating even a leading false conjunct.
        VAR directCount := (countRows .OR. countField) .AND. !aggIsDistinct .AND. scan:Remainder == NULL
        scan:UseOuterFilter := outerScope:OutputQuery != NULL .OR. countRows .OR. directCount

        LOCAL valuePlan := NULL AS SqlExpressionPlan
        IF valueExpr != NULL .AND. !SqlExpressionExecutor.TryCompileValue(valueExpr, ;
            SqlExpressionEvaluationContext{subquery:TableAliases}{DirectFieldScope := scan:DirectScope}, OUT valuePlan)
            RETURN NULL
        ENDIF

        IF !isAggregate
            valuePlan:ValidateProjection()
        ENDIF
        VAR values := SqlHashMap<USUAL>{SqlScalarRows{}}
        LOCAL multiRowKeys := NULL AS SqlKeySet
        LOCAL defaultValue := SqlValue.NullValue AS USUAL

        IF isAggregate .AND. SqlAggregateState.IsCount(aggFunction)
            defaultValue := 0
        ENDIF
        VAR binding := SqlProjectionBinding{}
        IF !isAggregate .OR. !SqlAggregateState.IsCount(aggFunction)
            VAR inference := SqlFunctionInference{subquery:TableAliases, subquery:DerivedTables, NULL, NULL, TRUE}
            binding := SqlProjectionBinder.BindProjection(projExpr, NULL, inference, TRUE)
            IF !SqlSubqueryEligibility.CanBypassSubqueryStorage(projExpr, binding:Column, subquery:TableAliases)
                RETURN NULL
            ENDIF
        ENDIF
        IF directCount
            // A successful CDX count fills this same map and bypasses the row callback.
            scan:Counts := values
            SqlCorrelationScan.Run(scan, { row => AccumulateCorrelationCount(row, values, valuePlan) })
        ELSEIF isAggregate
            VAR aggregates := List<SqlAggregateExpressionContext>{1}
            aggregates:Add((SqlAggregateExpressionContext)projExpr)
            VAR context := SqlAggregateExecution{aggregates}
            context:Plan:CurrencyAggregates[1] := SqlFieldInference.IsCurrencyAggregate(aggFunction, valueExpr, subquery:TableAliases, subquery:DerivedTables)
            IF !countRows
                context:Plan:SetInput(1, valuePlan)
            ENDIF
            SqlCorrelationScan.Run(scan, { key => context:Accumulate(key) })
            FOREACH VAR group IN context:Store:Rows
                values:Add(group:KeyValues, binding:Project(group:Value(1, aggFunction)))
            NEXT
        ELSE
            SqlCorrelationScan.Run(scan, ;
                { rowValues => AccumulateCorrelatedScalarValue(rowValues, valuePlan, binding, deduplicateValues, values, REF multiRowKeys) })
        ENDIF

        LOCAL isCardinalitySafe := isAggregate .OR. multiRowKeys == NULL AS LOGIC
        RETURN SqlCorrelatedScalarEvaluator{scan:Keys:CreateProbe(), values, multiRowKeys, defaultValue, isCardinalitySafe, isAggregate}

    PRIVATE STATIC METHOD AccumulateCorrelationCount(key AS USUAL[], counts AS SqlHashMap<USUAL>, ;
        field AS SqlExpressionPlan) AS VOID
        IF field != NULL
            VAR value := field:Value()
            IF IsNil(value) .OR. value:IsNull
                RETURN
            ENDIF
        ENDIF
        IF counts:TryGetValue(key, OUT VAR count)
            counts[key] := (LONG)count + 1
        ELSE
            counts:Add((USUAL[])key:Clone(), 1)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD AccumulateCorrelatedScalarValue(rowValues AS USUAL[], ;
        valuePlan AS SqlExpressionPlan, binding AS SqlProjectionBinding, deduplicateValues AS LOGIC, ;
        values AS SqlHashMap<USUAL>, ;
        multiRowKeys REF SqlKeySet) AS VOID
        // The ordinary scan evaluates all projections before reporting cardinality.
        VAR nextVal := SqlSubqueryCollector.Normalize(binding:Project(valuePlan:Value()))
        IF multiRowKeys != NULL .AND. multiRowKeys:Contains(rowValues)
            RETURN
        ENDIF
        IF values:TryGetValue(rowValues, OUT VAR existingValue)
            IF deduplicateValues .AND. SqlEqualityValueComparer.Instance:Equals(existingValue, nextVal)
                RETURN
            ENDIF
            IF multiRowKeys == NULL
                multiRowKeys := SqlKeySet{SqlEqualityKeyComparer{}}
            ENDIF
            multiRowKeys:Add((USUAL[])rowValues:Clone())
            RETURN
        ENDIF
        values:Add((USUAL[])rowValues:Clone(), nextVal)
        RETURN

END CLASS
END NAMESPACE
