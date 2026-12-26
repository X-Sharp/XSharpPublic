//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL ENUM SqlSubqueryPreparationMode
    MEMBER ExecuteImmediately := 0
    MEMBER DeferCorrelated := 1
    MEMBER RefreshCorrelated := 2
END ENUM

INTERNAL PARTIAL STATIC CLASS SqlEngine

    INTERNAL STATIC METHOD PrepareSubqueryExpression(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope, mode AS SqlSubqueryPreparationMode, ;
        subqueryResults AS SqlSubqueryResultStore) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            LOCAL valueNeedsRefresh := PrepareSubqueryExpression(subqueryExpression:ValueExpression, ;
                outerScope, mode, subqueryResults) AS LOGIC
            VAR subqueryNeedsRefresh := PrepareSubquery(subqueryExpression, outerScope, mode, subqueryResults)
            RETURN valueNeedsRefresh .OR. subqueryNeedsRefresh
        ENDIF

        LOCAL needsRefresh := FALSE AS LOGIC
        expression:ForEachChild({ child => ;
            needsRefresh := PrepareSubqueryExpression(child, outerScope, mode, subqueryResults) .OR. needsRefresh })
        RETURN needsRefresh

    PRIVATE STATIC METHOD PrepareSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope, mode AS SqlSubqueryPreparationMode, ;
        subqueryResults AS SqlSubqueryResultStore) AS LOGIC
        IF expression:IsScalar()
            RETURN PrepareScalarSubquery(expression, outerScope, mode, subqueryResults)
        ELSEIF expression:IsExists()
            RETURN PrepareExistsSubquery(expression, outerScope, mode, subqueryResults)
        ELSEIF expression:IsIn() .OR. expression:IsQuantified()
            RETURN PrepareValueListSubquery(expression, outerScope, mode, subqueryResults, IIF(expression:IsIn(), "IN", "Quantified"))
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD ShouldSkipSubqueryPreparation(query AS FoxSelectContext, isPrepared AS LOGIC, ;
        outerScope AS SqlCorrelationScope, mode AS SqlSubqueryPreparationMode, ;
        isCorrelated OUT LOGIC, shouldDefer OUT LOGIC) AS LOGIC
        isCorrelated := HasExternalSubqueryReference(query, outerScope)
        shouldDefer := FALSE
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. !isCorrelated .AND. isPrepared
            RETURN TRUE
        ENDIF
        IF isCorrelated
            ValidateSubqueryReferences(query, outerScope)
        ENDIF
        shouldDefer := isCorrelated .AND. mode == SqlSubqueryPreparationMode.DeferCorrelated
        RETURN FALSE

    PRIVATE STATIC METHOD DeferCorrelatedSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope, result AS SqlSubqueryResult) AS LOGIC
        PrepareCorrelatedEvaluator(expression, outerScope, result)
        result:IsPrepared := TRUE
        RETURN !result:HasDecorrelatedEvaluator .OR. ;
            (result:ScalarEvaluator != NULL .AND. !result:ScalarEvaluator:IsCardinalitySafe)

    PRIVATE STATIC METHOD PrepareCorrelatedEvaluator(expression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope, result AS SqlSubqueryResult) AS VOID
        VAR query := expression:Subquery
        IF result:HasDecorrelatedEvaluator .OR. result:ScalarMemo != NULL .OR. !CanOptimizeSubqueries(outerScope) .OR. ;
           !HasStableQueryExpressions(query, SqlReuseScope.Correlated, expression:IsExists())
            RETURN
        ENDIF
        // Building all keys (including independent UNION branches) can evaluate
        // expressions no outer row reaches. Publish only a complete evaluator.
        TRY
            IF expression:IsScalar()
                result:ScalarEvaluator := TryCreateCorrelatedScalarEvaluator(query, outerScope)
                IF result:ScalarEvaluator != NULL
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarPlans)
                ELSE
                    result:ScalarMemo := TryCreateCorrelatedScalarMemo(query, outerScope)
                    IF result:ScalarMemo != NULL
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCachePlans)
                    ENDIF
                ENDIF
            ELSEIF expression:IsExists()
                result:ExistsEvaluator := TryCreateCorrelatedExistsEvaluator(query, outerScope)
                IF result:ExistsEvaluator != NULL
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedExistsPlans)
                ENDIF
            ELSEIF expression:IsIn() .OR. expression:IsQuantified()
                result:InEvaluator := TryCreateCorrelatedInEvaluator(expression, outerScope)
                IF result:InEvaluator != NULL
                    IF expression:IsQuantified()
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedQuantifiedPlans)
                    ELSE
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedInPlans)
                    ENDIF
                ENDIF
            ENDIF
        CATCH failure AS Exception WHEN IsSubqueryCalculationError(failure)
            // Ordinary per-row execution reports the error if and when it is reached.
            RETURN
        END TRY
        RETURN

    PRIVATE STATIC METHOD IsSubqueryCalculationError(failure AS Exception) AS LOGIC
        IF failure IS Error VAR err .AND. !SqlErrors.IsFatalOrStorageException(err)
            VAR code := (SqlErrorCode)err:SubCode
            RETURN code == SqlErrorCode.UnsupportedConversion .OR. code == SqlErrorCode.OperatorOperandMismatch .OR. ;
                   code == SqlErrorCode.DataTypeMismatch .OR. code == SqlErrorCode.InvalidFunctionArgument .OR. ;
                   code == SqlErrorCode.InvalidWhereClause .OR. code == SqlErrorCode.CastDoesNotAcceptNull .OR. ;
                   code == SqlErrorCode.DivisionByZero .OR. code == SqlErrorCode.PowerDomain .OR. ;
                   code == SqlErrorCode.CurrencyOutOfRange .OR. code == SqlErrorCode.NumericOverflow .OR. ;
                   err:Gencode == Gencode.EG_NUMOVERFLOW .OR. err:Gencode == Gencode.EG_ZERODIV
        ENDIF
        RETURN failure IS ArithmeticException .OR. failure IS FormatException .OR. failure IS InvalidCastException

    PRIVATE STATIC METHOD PrepareScalarSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope, mode AS SqlSubqueryPreparationMode, ;
        subqueryResults AS SqlSubqueryResultStore) AS LOGIC
        VAR scalarQuery := expression:Subquery
        VAR result := subqueryResults:GetOrCreate(expression)
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. result:ScalarEvaluator != NULL
            IF !result:ScalarEvaluator:IsCardinalitySafe
                result:ScalarEvaluator:CheckCardinality()
            ENDIF
            RETURN FALSE
        ENDIF
        VAR scalarMemo := result:ScalarMemo
        LOCAL memoKeyBuffer := NULL AS USUAL[]
        VAR probeFirst := scalarMemo != NULL .AND. mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. ;
            result:IsPrepared .AND. outerScope != NULL .AND. scalarMemo:ValidatedScope == outerScope
        IF probeFirst .AND. scalarMemo:TryGetValue(OUT memoKeyBuffer, OUT VAR cachedValue)
            result:Value := cachedValue
            RETURN TRUE
        ENDIF
        IF ShouldSkipSubqueryPreparation(scalarQuery, result:IsPrepared, outerScope, mode, ;
            OUT VAR scalarCorrelated, OUT VAR shouldDefer)
            RETURN FALSE
        ENDIF
        IF scalarQuery:SelectList:Count != 1
            THROW SqlErrors.SingleColumnRequired("Scalar")
        ENDIF
        IF shouldDefer
            result:Value := NULL
            IF result:ResultFieldDefinition == NULL
                result:ResultFieldDefinition := InferCorrelatedScalarResultFieldDefinition(scalarQuery, outerScope)
            ENDIF
            RETURN DeferCorrelatedSubquery(expression, outerScope, result)
        ENDIF

        // A miss already captured the key to store after successful execution.
        IF scalarMemo != NULL .AND. !probeFirst .AND. scalarMemo:TryGetValue(OUT memoKeyBuffer, OUT VAR memoValue)
            result:Value := memoValue
            result:IsPrepared := TRUE
            RETURN TRUE
        ENDIF

        result:IsPrepared := FALSE
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ScalarExecutions)
        ExecuteSubquery(scalarQuery, SqlInMemorySubqueryKind.Scalar, outerScope, scalarCorrelated, result, memoKeyBuffer)
        RETURN scalarCorrelated

    PRIVATE STATIC METHOD ValidateNoAggregatesInExistsQuery(existsQuery AS FoxSelectContext) AS VOID
        VAR existsAggregates := List<SqlAggregateExpressionContext>{}
        FOR VAR i := 0 TO existsQuery:UnionBranches:Count
            VAR branch := UnionBranchAt(existsQuery, i)
            FOREACH VAR selectedExpression IN branch:SelectList
                CollectAggregates(selectedExpression, existsAggregates)
            NEXT
        NEXT
        IF existsAggregates:Count > 0
            THROW SqlErrors.Create(SqlErrorCode.InvalidSubquery, "Aggregate expressions in EXISTS subqueries are not supported")
        ENDIF
        RETURN

    PRIVATE STATIC METHOD PrepareExistsSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope, mode AS SqlSubqueryPreparationMode, ;
        subqueryResults AS SqlSubqueryResultStore) AS LOGIC
        VAR existsQuery := expression:Subquery

        VAR result := subqueryResults:GetOrCreate(expression)
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. result:ExistsEvaluator != NULL
            RETURN FALSE
        ENDIF
        IF ShouldSkipSubqueryPreparation(existsQuery, result:IsPrepared, outerScope, mode, ;
            OUT VAR existsCorrelated, OUT VAR shouldDefer)
            RETURN FALSE
        ENDIF
        IF shouldDefer
            result:HasRows := FALSE
            RETURN DeferCorrelatedSubquery(expression, outerScope, result)
        ENDIF

        result:IsPrepared := FALSE
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ExistsExecutions)
        ExecuteSubquery(existsQuery, SqlInMemorySubqueryKind.Exists, outerScope, existsCorrelated, result)
        RETURN existsCorrelated

    PRIVATE STATIC METHOD PrepareValueListSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope, mode AS SqlSubqueryPreparationMode, ;
        subqueryResults AS SqlSubqueryResultStore, shortKind AS STRING) AS LOGIC
        VAR subquery := expression:Subquery
        VAR result := subqueryResults:GetOrCreate(expression)
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. result:InEvaluator != NULL
            RETURN FALSE
        ENDIF
        IF ShouldSkipSubqueryPreparation(subquery, result:IsPrepared, outerScope, mode, ;
            OUT VAR isCorrelated, OUT VAR shouldDefer)
            RETURN FALSE
        ENDIF
        IF subquery:SelectList:Count != 1
            THROW SqlErrors.SingleColumnRequired(shortKind)
        ENDIF
        IF shouldDefer
            result:Values := List<USUAL>{}
            RETURN DeferCorrelatedSubquery(expression, outerScope, result)
        ENDIF

        result:IsPrepared := FALSE
        result:StaticValues := !isCorrelated .AND. subqueryResults:StableSelect
        ExecuteSubquery(subquery, SqlInMemorySubqueryKind.ValueList, outerScope, isCorrelated, result, NULL, shortKind)
        RETURN isCorrelated
END CLASS
END NAMESPACE
