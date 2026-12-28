//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Parsers
USING XSharp.Data
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

PUBLIC PARTIAL CLASS QueryOptimizer

    /// <summary>
    /// Builds a candidate bitmap that includes every record that can satisfy the query.
    /// The caller must evaluate the complete predicate on the candidates.
    /// </summary>
    PUBLIC STATIC METHOD OptimizeQuery(query AS SqlExpressionContext, recordCount AS LONG, ;
        tableAliases AS IDictionary<STRING, STRING>, indexOnly := FALSE AS LOGIC, ;
        targetTable := NULL AS STRING) AS RecordBitmap
        VAR candidates := TryEvaluateExpression(query, recordCount, tableAliases, indexOnly, targetTable, OUT VAR _, OUT VAR _)
        IF candidates != NULL
            RETURN candidates
        ENDIF

        VAR allRecords := RecordBitmap{}
        allRecords:Length := recordCount
        allRecords:Fill()
        RETURN allRecords

    PUBLIC STATIC METHOD OptimizeQuery(query AS SqlExpressionContext, recordCount AS LONG) AS RecordBitmap
        LOCAL emptyTableAliases AS Dictionary<STRING, STRING>
        emptyTableAliases := Dictionary<STRING, STRING>{}
        RETURN OptimizeQuery(query, recordCount, emptyTableAliases, FALSE)

    PRIVATE STATIC METHOD MatchesTargetTable(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, targetTable AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(targetTable)
            RETURN TRUE
        ENDIF
        RETURN TryResolveConjunctTable(expression, tableAliases, OUT VAR resolvedTable) .AND. ;
               String.Equals(resolvedTable, targetTable, StringComparison.OrdinalIgnoreCase)

    // A non-null exact bitmap covers the complete predicate for this table.
    // The caller must still account for work-area visibility.
    INTERNAL STATIC METHOD TryEvaluateExpression(expression AS SqlExpressionContext, recordCount AS LONG, ;
        tableAliases AS IDictionary<STRING, STRING>, indexOnly AS LOGIC, ;
        targetTable AS STRING, isExact OUT LOGIC, partialTerms OUT SqlPredicateCoverage, ;
        comparison := NULL AS SimpleComparisonInfo) AS RecordBitmap
        partialTerms := SqlPredicateCoverage{}
        isExact := FALSE
        IF expression == NULL
            RETURN NULL
        ENDIF
        TRY
            IF expression IS SqlParenExpressionContext VAR parenExpr
                RETURN TryEvaluateExpression(parenExpr:Expr, recordCount, tableAliases, indexOnly, targetTable, OUT isExact, OUT partialTerms)
            ENDIF

            IF expression IS SqlLogicExpressionContext VAR logicExpr
                IF logicExpr:Op:Type == XTokenType.AND
                    VAR conjuncts := List<SqlExpressionContext>{}
                    FlattenLogicalTerms(logicExpr, XTokenType.AND, conjuncts)
                    partialTerms:Conjuncts := conjuncts
                    RETURN TryEvaluateConjunction(conjuncts, recordCount, tableAliases, indexOnly, targetTable, OUT isExact, OUT partialTerms:Terms)
                ELSEIF logicExpr:Op:Type == XTokenType.OR
                    IF SqlAliasScope.GetEffectiveTableDependencies(logicExpr, tableAliases):Count != 1 .OR. ;
                       !MatchesTargetTable(logicExpr, tableAliases, targetTable)
                        RETURN NULL
                    ENDIF
                    VAR leftOr := TryEvaluateExpression(logicExpr:Left, recordCount, tableAliases, indexOnly, targetTable, OUT VAR leftExact, OUT VAR _)
                    IF leftOr == NULL
                        RETURN NULL
                    ENDIF
                    VAR rightOr := TryEvaluateExpression(logicExpr:Right, recordCount, tableAliases, indexOnly, targetTable, OUT VAR rightExact, OUT VAR _)
                    IF rightOr == NULL
                        RETURN NULL
                    ENDIF
                    leftOr:Or(rightOr)
                    isExact := leftExact .AND. rightExact
                    RETURN leftOr
                ENDIF
                RETURN NULL
            ENDIF

            IF expression IS SqlCompareExpressionContext VAR compExpr
                IF (comparison == NULL .AND. !TryExtractSimpleComparison(compExpr, tableAliases, OUT comparison)) .OR. ;
                   (!String.IsNullOrEmpty(targetTable) .AND. !String.Equals(comparison:TableName, targetTable, StringComparison.OrdinalIgnoreCase)) .OR. ;
                   !CanOptimizeComparison(comparison, tableAliases)
                    RETURN NULL
                ENDIF
                RETURN EvaluateCompareExpression(comparison, recordCount, tableAliases, indexOnly, OUT isExact)
            ENDIF

            IF !MatchesTargetTable(expression, tableAliases, targetTable)
                RETURN NULL
            ENDIF

            IF expression IS SqlIsNullExpressionContext VAR isNullExpr
                RETURN EvaluateIsNullExpression(isNullExpr, recordCount, tableAliases, OUT isExact)
            ENDIF

            IF expression IS SqlFunctionCallExpressionContext VAR fnCall
                IF TryExtractDeletedTarget(fnCall, tableAliases, OUT VAR deletedTarget)
                    RETURN EvaluateDeletedExpression(deletedTarget, TRUE, recordCount)
                ENDIF
                RETURN NULL
            ENDIF

            IF expression IS SqlPrefixExpressionContext VAR prefixExpr
                IF prefixExpr:Op != NULL .AND. ;
                   (prefixExpr:Op:Type == XTokenType.NOT .OR. ;
                    prefixExpr:Op:Type == XTokenType.EXCLAMATIONMARK .OR. ;
                    prefixExpr:Op:Type == XTokenType.LOGIC_NOT)
                    IF TryExtractDeletedTarget(prefixExpr:Expr, tableAliases, OUT VAR deletedTarget)
                        RETURN EvaluateDeletedExpression(deletedTarget, FALSE, recordCount)
                    ENDIF
                ENDIF
                // Leave general NOT to the SQL evaluator. Complementing a candidate bitmap
                // can exclude valid rows when the inner predicate was only partially evaluated.
                RETURN NULL
            ENDIF

            IF expression IS SqlBetweenExpressionContext VAR betweenExpr
                RETURN EvaluateBetweenExpression(betweenExpr, recordCount, tableAliases, OUT isExact)
            ENDIF

            IF expression IS SqlInListExpressionContext VAR inExpr
                RETURN EvaluateInListExpression(inExpr, recordCount, tableAliases, OUT isExact)
            ENDIF

            IF expression IS SqlLikeExpressionContext VAR likeExpr
                RETURN EvaluateLikeExpression(likeExpr, recordCount, tableAliases)
            ENDIF

            RETURN NULL
        CATCH ex AS Exception
            IF SqlErrors.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN NULL
        END TRY

END CLASS

END NAMESPACE
