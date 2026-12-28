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

INTERNAL SEALED CLASS SqlCorrelationAggregate
    INTERNAL Expression AS SqlSubqueryExpressionContext
    INTERNAL Aggregate AS SqlAggregateExpressionContext
    INTERNAL Input AS SqlExpressionPlan
    INTERNAL Definition AS SqlFieldDefinition
    INTERNAL Evaluator AS SqlCorrelatedScalarEvaluator
END CLASS

INTERNAL STATIC CLASS SqlSharedCorrelationAggregates
    // Only adjacent, independently valid scalar aggregates over the same physical
    // sources can share a scan. Keep indexed probes and their candidate cache intact.
    INTERNAL STATIC METHOD TryPrepareSharedAggregates(query AS FoxSelectContext, start AS INT, scope AS SqlCorrelationScope, ;
        results AS SqlSubqueryResultStore, nextStart OUT INT) AS LOGIC
        nextStart := start + 1
        IF query:UnionBranches:Count != 0
            RETURN FALSE
        ENDIF
        VAR outer := SqlWorkarea.TryGetRdd(query:TableList[0])
        LOCAL inner := NULL AS IRdd
        VAR scan := SqlCorrelationPlan{}
        VAR items := List<SqlCorrelationAggregate>{}
        VAR aggregates := List<SqlAggregateExpressionContext>{}
        FOR VAR i := start TO query:SelectList:Count - 1
            IF !(SqlExpressionContext.Unwrap(query:SelectList[i]) IS SqlSubqueryExpressionContext VAR expression) .OR. ;
               !expression:IsScalar() .OR. results:TryGet(expression, OUT VAR _)
                EXIT
            ENDIF
            VAR branch := expression:Subquery
            VAR source := SqlCorrelationScalar.ScalarBranchSource(branch)
            IF source == NULL .OR. branch:IsDistinct .OR. branch:UnionBranches:Count > 0 .OR. ;
               !(SqlExpressionContext.Unwrap(branch:SelectList[0]) IS SqlAggregateExpressionContext VAR aggregate) .OR. ;
               aggregate:IsDistinct .OR. !SqlAggregateState.IsSupported(aggregate:FunctionToken:Type) .OR. ;
               (aggregate:IsStar .AND. !SqlAggregateState.IsCount(aggregate:FunctionToken:Type))
                EXIT
            ENDIF
            IF inner == NULL
                IF !SqlSourceStability.HasStableFields(source) .OR. !SqlSourceStability.HasStableFields(outer) .OR. !SqlCorrelationBinding.StableCorrelationSources(outer, source) .OR. ;
                   SqlIndexHelper.GetOrderIntDirect(source, DBOI_ORDERCOUNT) != 0 .OR. SqlSubqueryAnalysis.IsAggregateSelect(query)
                    RETURN FALSE
                ENDIF
                inner := source
            ELSEIF !Object.ReferenceEquals(source, inner)
                EXIT
            ENDIF
            IF !SqlExpressionSafety.HasStableQueryExpressions(branch) .OR. !SqlSubqueryAnalysis.HasExternalSubqueryReference(branch, scope) .OR. ;
               SqlSubqueryAnalysis.HasExternalSubqueryDependency(aggregate, branch:TableAliases, scope, NULL, FALSE, branch) .OR. ;
               !SqlCorrelationBinding.TryBind(branch, scope, FALSE, OUT VAR bound) .OR. bound:Remainder != NULL .OR. ;
               bound:DirectScope == NULL .OR. !SqlCorrelationKeys.SameCorrelationKeys(scan:Keys, bound:Keys, outer)
                EXIT
            ENDIF
            VAR item := SqlCorrelationAggregate{}{Aggregate := aggregate}
            IF !aggregate:IsStar .AND. !SqlAggregateAnalysis.IsLiteralCount(aggregate)
                item:Input := SqlFieldBinding.BindSelectField(aggregate:Argument, bound:DirectScope)
                IF item:Input == NULL .OR. !Object.ReferenceEquals(item:Input:Column:Source:Rdd, inner) .OR. ;
                   (SqlAggregateState.IsTotal(aggregate:FunctionToken:Type) .AND. ;
                    !SqlKeySemantics.IsNumeric(item:Input:Column:Field:FieldTypeStr))
                    EXIT
                ENDIF
            ENDIF
            // A later invalid projection belongs to normal preparation, in source order.
            TRY
                SqlColumnValidation.ValidateSubqueryReferences(branch, scope)
                item:Definition := SqlScalarInference.InferCorrelatedScalarResultFieldDefinition(branch, scope)
                IF !SqlSubqueryEligibility.CanBypassSubqueryStorage(aggregate, item:Definition, branch:TableAliases)
                    EXIT
                ENDIF
            CATCH failure AS Exception WHEN !SqlErrors.IsFatalOrStorageException(failure)
                EXIT
            END TRY
            IF items:Count == 0
                scan := bound
            ENDIF
            item:Expression := expression
            items:Add(item)
            aggregates:Add(aggregate)
        NEXT
        IF items:Count < 2
            RETURN FALSE
        ENDIF
        // Do not retry overlapping suffixes of a failed scan.
        nextStart := start + items:Count
        RETURN BuildSharedAggregates(items, scan, inner, SqlAggregateExecution{aggregates}, results)

    PRIVATE STATIC METHOD BuildSharedAggregates(items AS List<SqlCorrelationAggregate>, scan AS SqlCorrelationPlan, inner AS IRdd, ;
        context AS SqlAggregateExecution, results AS SqlSubqueryResultStore) AS LOGIC
        FOR VAR i := 1 TO items:Count
            VAR item := items[i - 1]
            VAR branch := item:Expression:Subquery
            IF item:Input != NULL
                context:Plan:SetInput(i, item:Input)
            ENDIF
            context:Plan:CurrencyAggregates[i] := SqlFieldInference.IsCurrencyAggregate(item:Aggregate:FunctionToken:Type, ;
                item:Aggregate:Argument, branch:TableAliases, branch:DerivedTables)
        NEXT
        context:InputValues := context:Plan:ShareFieldInputs()
        SqlAggregatePlanner.PrepareGroupedCounts(context, inner)
        TRY
            SqlCorrelationScan.Run(scan, ;
                { key => context:Accumulate(key) })
            FOREACH VAR item IN items
                VAR slot := context:Plan:AggregateIndexMap[item:Aggregate]
                VAR kind := item:Aggregate:FunctionToken:Type
                VAR binding := SqlProjectionBinding{item:Aggregate, item:Definition}
                VAR values := SqlHashMap<USUAL>{SqlScalarRows{}}
                FOREACH VAR group IN context:Store:Rows
                    values:Add(group:KeyValues, binding:Project(group:Value(slot, kind)))
                NEXT
                LOCAL missing := IIF(SqlAggregateState.IsCount(kind), (USUAL)0, SqlValue.NullValue) AS USUAL
                item:Evaluator := SqlCorrelatedScalarEvaluator{scan:Keys:CreateProbe(), values, NULL, missing, TRUE, TRUE}
            NEXT
        CATCH failure AS Exception WHEN SqlSubqueryPreparation.IsSubqueryCalculationError(failure)
            // Individual preparation delays errors for keys the outer query never visits.
            RETURN FALSE
        END TRY

        FOREACH VAR item IN items
            VAR result := results:GetOrCreate(item:Expression)
            result:ResultFieldDefinition := item:Definition
            result:Strategy:ScalarEvaluator := item:Evaluator
            result:Execution:IsPrepared := TRUE
        NEXT
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.SharedCorrelationScans)
        System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.CorrelatedScalarPlans, items:Count)
        RETURN TRUE
END CLASS

END NAMESPACE
