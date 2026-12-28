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

INTERNAL STATIC CLASS SqlSubqueryPreparation

    INTERNAL STATIC METHOD PrepareExpression(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope, mode AS SqlSubqueryPreparationMode, ;
        subqueryResults AS SqlSubqueryResultStore) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            LOCAL valueNeedsRefresh := PrepareExpression(subqueryExpression:ValueExpression, ;
                outerScope, mode, subqueryResults) AS LOGIC
            VAR subqueryNeedsRefresh := PrepareSubquery(subqueryExpression, outerScope, mode, subqueryResults)
            RETURN valueNeedsRefresh .OR. subqueryNeedsRefresh
        ENDIF

        LOCAL needsRefresh := FALSE AS LOGIC
        expression:ForEachChild({ child => ;
            needsRefresh := PrepareExpression(child, outerScope, mode, subqueryResults) .OR. needsRefresh })
        RETURN needsRefresh

    INTERNAL STATIC METHOD PrepareSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope, mode AS SqlSubqueryPreparationMode, ;
        subqueryResults AS SqlSubqueryResultStore) AS LOGIC
        LOCAL kind AS SqlInMemorySubqueryKind
        LOCAL shortKind := NULL AS STRING
        IF expression:IsScalar()
            kind := SqlInMemorySubqueryKind.Scalar
            shortKind := "Scalar"
        ELSEIF expression:IsExists()
            kind := SqlInMemorySubqueryKind.Exists
        ELSEIF expression:IsIn() .OR. expression:IsQuantified()
            kind := SqlInMemorySubqueryKind.ValueList
            shortKind := IIF(expression:IsIn(), "IN", "Quantified")
        ELSE
            RETURN FALSE
        ENDIF

        VAR query := expression:Subquery
        VAR result := subqueryResults:GetOrCreate(expression)
        IF result:Strategy:HandlesRefresh(mode)
            RETURN FALSE
        ENDIF
        // A memo already validated in this scope can answer before rebinding.
        VAR memo := result:Strategy:ScalarMemo
        LOCAL key := NULL AS USUAL[]
        VAR probeFirst := memo != NULL .AND. mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. ;
            result:Execution:IsPrepared .AND. outerScope != NULL .AND. memo:ValidatedScope == outerScope
        IF probeFirst .AND. memo:TryGetValue(OUT key, OUT VAR cachedValue)
            result:Value := cachedValue
            RETURN TRUE
        ENDIF
        VAR correlated := SqlSubqueryAnalysis.HasExternalSubqueryReference(query, outerScope)
        IF !correlated .AND. mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. result:Execution:IsPrepared
            RETURN FALSE
        ENDIF
        IF correlated
            SqlColumnValidation.ValidateSubqueryReferences(query, outerScope)
        ENDIF
        IF shortKind != NULL .AND. query:SelectList:Count != 1
            THROW SqlErrors.SingleColumnRequired(shortKind)
        ENDIF
        IF correlated .AND. mode == SqlSubqueryPreparationMode.DeferCorrelated
            RETURN DeferCorrelatedSubquery(expression, outerScope, result, kind)
        ENDIF

        // A miss already captured the key to store after successful execution.
        IF memo != NULL .AND. !probeFirst .AND. memo:TryGetValue(OUT key, OUT VAR memoValue)
            result:Value := memoValue
            result:Execution:IsPrepared := TRUE
            RETURN TRUE
        ENDIF
        result:Execution:IsPrepared := FALSE
        SWITCH kind
        CASE SqlInMemorySubqueryKind.Scalar
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ScalarExecutions)
        CASE SqlInMemorySubqueryKind.Exists
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ExistsExecutions)
        CASE SqlInMemorySubqueryKind.ValueList
            result:StaticValues := !correlated .AND. subqueryResults:StableSelect
        END SWITCH
        SqlSubqueryCursorExecution.ExecuteSubquery(query, kind, outerScope, correlated, result, key, shortKind)
        RETURN correlated

    PRIVATE STATIC METHOD DeferCorrelatedSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope, result AS SqlSubqueryResult, kind AS SqlInMemorySubqueryKind) AS LOGIC
        SWITCH kind
        CASE SqlInMemorySubqueryKind.Scalar
            result:Value := NULL
            IF result:ResultFieldDefinition == NULL
                result:ResultFieldDefinition := SqlScalarInference.InferCorrelatedScalarResultFieldDefinition(expression:Subquery, outerScope)
            ENDIF
        CASE SqlInMemorySubqueryKind.Exists
            result:HasRows := FALSE
        CASE SqlInMemorySubqueryKind.ValueList
            result:Values := List<USUAL>{}
        END SWITCH
        SqlCorrelationPlanner.Prepare(expression, outerScope, result)
        result:Execution:IsPrepared := TRUE
        RETURN !result:Strategy:HasDecorrelatedEvaluator .OR. ;
            (result:Strategy:ScalarEvaluator != NULL .AND. !result:Strategy:ScalarEvaluator:IsCardinalitySafe)

    INTERNAL STATIC METHOD IsSubqueryCalculationError(failure AS Exception) AS LOGIC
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

    INTERNAL STATIC METHOD ValidateNoAggregatesInExistsQuery(existsQuery AS FoxSelectContext) AS VOID
        VAR existsAggregates := List<SqlAggregateExpressionContext>{}
        FOR VAR i := 0 TO existsQuery:UnionBranches:Count
            VAR branch := SqlUnionPlan.UnionBranchAt(existsQuery, i)
            FOREACH VAR selectedExpression IN branch:SelectList
                SqlAggregateAnalysis.CollectAggregates(selectedExpression, existsAggregates)
            NEXT
        NEXT
        IF existsAggregates:Count > 0
            THROW SqlErrors.Create(SqlErrorCode.InvalidSubquery, "Aggregate expressions in EXISTS subqueries are not supported")
        ENDIF
        RETURN

END CLASS
END NAMESPACE
