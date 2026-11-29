//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using XSharp.Data
using XSharp.Data.Query
using XSharp.Parsers
using XSharp.Internal
using XSharp.RDD
using XSharp.RDD.Support
using XSharp.RDD.Enums
using System.Collections.Generic

BEGIN NAMESPACE XSharp.VFP

INTERNAL ENUM SqlSubqueryPreparationMode
    MEMBER ExecuteImmediately := 0
    MEMBER DeferCorrelated := 1
    MEMBER RefreshCorrelated := 2
END ENUM

/// Owns the temporary cursor and work-area changes for one subquery execution.
INTERNAL CLASS SqlSubqueryCursorExecution
    INTERNAL Query AS FoxSelectContext
    INTERNAL Alias AS STRING
    PRIVATE _previousTarget AS STRING
    PRIVATE _savedArea AS DWORD
    PRIVATE _addedAliases AS List<STRING>

    INTERNAL CONSTRUCTOR(query AS FoxSelectContext, outerAliases AS Dictionary<STRING,STRING>, correlated AS LOGIC)
        SELF:Query := query
        SELF:Alias := SqlTemporaryNames.NewAlias("SQ")
        SELF:_previousTarget := query:TargetCursor
        SELF:_savedArea := VoDbGetSelect()
        SELF:_addedAliases := List<STRING>{}
        query:TargetCursor := SELF:Alias
        IF correlated
            FOREACH VAR outerAlias IN outerAliases
                IF !query:TableAliases:ContainsKey(outerAlias:Key)
                    query:TableAliases[outerAlias:Key] := outerAlias:Value
                    SELF:_addedAliases:Add(outerAlias:Key)
                ENDIF
            NEXT
        ENDIF

    INTERNAL METHOD Execute() AS VOID
        FoxEmbeddedSQL.ExecuteSelect(SELF:Query)

    INTERNAL METHOD Dispose() AS VOID
        SELF:Query:TargetCursor := SELF:_previousTarget
        FOREACH VAR aliasName IN SELF:_addedAliases
            SELF:Query:TableAliases:Remove(aliasName)
        NEXT
        IF Used(SELF:Alias)
            (SELF:Alias)->DbCloseArea()
        ENDIF
        IF SELF:_savedArea > 0
            DbSelectArea(SELF:_savedArea)
        ENDIF
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL
    INTERNAL STATIC METHOD PrepareDeleteInPredicate(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, tableName AS STRING, candidateRows OUT List<LONG>) AS SqlExpressionPlan
        candidateRows := NULL
        IF ! (expression IS SqlSubqueryExpressionContext VAR inExpression) .OR. ;
           !inExpression:IsIn() .OR. inExpression:IsNegated
            THROW Error{"DELETE currently supports only a positive IN (SELECT ...) predicate"}
        ENDIF
        IF HasExternalSubqueryReference(inExpression:Subquery)
            THROW Error{"Correlated DELETE IN subqueries are not supported yet"}
        ENDIF

        PrepareSubqueryExpression(expression, aliases)
        VAR evaluationContext := SqlExpressionEvaluationContext{aliases}
        VAR predicate := SqlExpressionExecutor.CompilePredicate(expression, evaluationContext)
        IF SqlOptimizationsEnabled() .AND. IsSafeMembershipRemainder(expression, aliases, FALSE)
            VAR candidate := FindMembershipCandidate(expression, aliases, tableName)
            IF candidate != NULL
                candidateRows := BuildMembershipCandidates(candidate, aliases, tableName)
            ENDIF
        ENDIF
        RETURN predicate

    PRIVATE STATIC METHOD IsCountOnlyProjection(expression AS SqlExpressionContext) AS LOGIC
        IF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN aggregateExpression:FunctionToken:Type == XTokenType.COUNT .OR. ;
                   aggregateExpression:FunctionToken:Type == XTokenType.CNT
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN IsCountOnlyProjection(parenExpression:Expr)
        ENDIF
        RETURN FALSE

    INTERNAL STATIC METHOD PrepareSubqueryExpression(expression AS SqlExpressionContext, ;
        outerTableAliases := NULL AS Dictionary<STRING,STRING>, ;
        mode := SqlSubqueryPreparationMode.ExecuteImmediately AS SqlSubqueryPreparationMode, ;
        scalarMemos := NULL AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            PrepareScalarSubquery(scalarExpression, outerTableAliases, mode, scalarMemos)
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR existsExpression .AND. existsExpression:IsExists()
            PrepareExistsSubquery(existsExpression, outerTableAliases, mode)
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            PrepareInSubquery(inExpression, outerTableAliases, mode)
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR quantifiedExpression .AND. quantifiedExpression:IsQuantified()
            PrepareQuantifiedSubquery(quantifiedExpression, outerTableAliases, mode)
            RETURN
        ENDIF

        PrepareSubqueryChildren(expression, outerTableAliases, mode, scalarMemos)
        RETURN

    PRIVATE STATIC METHOD PrepareScalarSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>, mode AS SqlSubqueryPreparationMode, ;
        scalarMemos AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>) AS VOID
        VAR scalarQuery := expression:Subquery
        LOCAL scalarCorrelated := HasExternalSubqueryReference(scalarQuery) AS LOGIC
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. ;
           !scalarCorrelated .AND. expression:IsPrepared
            RETURN
        ENDIF
        IF scalarCorrelated .AND. (outerTableAliases == NULL .OR. ;
           HasUnsupportedSubqueryCorrelation(scalarQuery, outerTableAliases))
            THROW Error{"Only references to the immediate outer query in a scalar subquery WHERE clause are supported"}
        ENDIF
        IF scalarQuery:SelectList:Count != 1
            THROW Error{"Scalar subquery must return exactly one column"}
        ENDIF
        IF scalarCorrelated .AND. mode == SqlSubqueryPreparationMode.DeferCorrelated
            expression:Value := NULL
            IF expression:ResultFieldDefinition == NULL
                expression:ResultFieldDefinition := InferCorrelatedScalarResultFieldDefinition(scalarQuery)
            ENDIF
            IF SqlOptimizationsEnabled() .AND. scalarMemos != NULL .AND. ;
               !scalarMemos:ContainsKey(expression)
                VAR deferredMemo := TryCreateCorrelatedScalarMemo(scalarQuery, outerTableAliases)
                IF deferredMemo != NULL
                    scalarMemos[expression] := deferredMemo
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCachePlans)
                ENDIF
            ENDIF
            expression:IsPrepared := TRUE
            RETURN
        ENDIF

        LOCAL scalarMemo := NULL AS SqlCorrelatedScalarMemo
        LOCAL scalarMemoKey := USUAL[]{1} AS USUAL[]
        LOCAL useScalarMemo := FALSE AS LOGIC
        IF scalarMemos != NULL
            useScalarMemo := scalarMemos:TryGetValue(expression, OUT scalarMemo)
        ENDIF
        IF useScalarMemo
            scalarMemoKey := USUAL[]{scalarMemo:OuterValueCodeBlocks:Count}
            LOCAL hasNullScalarKey := FALSE AS LOGIC
            FOR LOCAL keyIndex := 1 AS INT TO scalarMemo:OuterValueCodeBlocks:Count
                scalarMemoKey[keyIndex] := (USUAL)scalarMemo:OuterValueCodeBlocks[keyIndex-1]:Eval()
                IF scalarMemoKey[keyIndex]:IsNull
                    hasNullScalarKey := TRUE
                    EXIT
                ENDIF
            NEXT
            IF hasNullScalarKey
                // A NULL equality key cannot match an inner row. An ungrouped
                // COUNT returns zero; other scalar queries with no match return NULL.
                IF IsCountOnlyProjection(scalarQuery:SelectList[0])
                    expression:Value := 0
                ELSE
                    expression:Value := NULL
                ENDIF
                expression:IsPrepared := TRUE
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarNullKeys)
                RETURN
            ENDIF
            LOCAL memoValue AS USUAL
            IF scalarMemo:Values:TryGetValue(scalarMemoKey, OUT memoValue)
                expression:Value := memoValue
                expression:IsPrepared := TRUE
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCacheHits)
                RETURN
            ENDIF
        ENDIF

        VAR scalarExecution := SqlSubqueryCursorExecution{scalarQuery, outerTableAliases, scalarCorrelated}
        expression:IsPrepared := FALSE
        TRY
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ScalarExecutions)
            scalarExecution:Execute()
            VAR scalarAlias := scalarExecution:Alias
            IF !Used(scalarAlias) .OR. (scalarAlias)->FCount() != 1
                THROW Error{"Scalar subquery must return exactly one column"}
            ENDIF
            expression:ResultFieldDefinition := (scalarAlias)->DbStruct()[1]
            (scalarAlias)->DbGoTop()
            expression:Value := NULL
            IF !(scalarAlias)->Eof()
                expression:Value := (USUAL)(scalarAlias)->FieldGet(1)
                (scalarAlias)->DbSkip(1)
                IF !(scalarAlias)->Eof()
                    THROW Error{"Scalar subquery returned more than one record"}
                ENDIF
            ENDIF
            expression:IsPrepared := TRUE
            IF useScalarMemo
                scalarMemo:Values[scalarMemoKey] := expression:Value
            ENDIF
        FINALLY
            scalarExecution:Dispose()
        END TRY
        RETURN

    PRIVATE STATIC METHOD PrepareExistsSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>, mode AS SqlSubqueryPreparationMode) AS VOID
        VAR existsQuery := expression:Subquery
        VAR existsAggregates := List<SqlAggregateExpressionContext>{}
        FOREACH VAR selectedExpression IN existsQuery:SelectList
            CollectAggregates(selectedExpression, existsAggregates)
        NEXT
        IF existsAggregates:Count > 0
            THROW Error{"Aggregate expressions in EXISTS subqueries are not supported"}
        ENDIF
        LOCAL existsCorrelated := HasExternalSubqueryReference(existsQuery) AS LOGIC
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. ;
           !existsCorrelated .AND. expression:IsPrepared
            RETURN
        ENDIF
        IF existsCorrelated .AND. (outerTableAliases == NULL .OR. ;
           HasUnsupportedSubqueryCorrelation(existsQuery, outerTableAliases))
            THROW Error{"Only references to the immediate outer query in an EXISTS subquery WHERE clause are supported"}
        ENDIF
        IF existsCorrelated .AND. mode == SqlSubqueryPreparationMode.DeferCorrelated
            expression:HasRows := FALSE
            expression:IsPrepared := TRUE
            RETURN
        ENDIF
        VAR existsExecution := SqlSubqueryCursorExecution{existsQuery, outerTableAliases, existsCorrelated}
        expression:IsPrepared := FALSE
        TRY
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ExistsExecutions)
            existsExecution:Execute()
            VAR existsAlias := existsExecution:Alias
            IF !Used(existsAlias)
                THROW Error{"EXISTS subquery did not produce a result cursor"}
            ENDIF
            (existsAlias)->DbGoTop()
            expression:HasRows := !(existsAlias)->Eof()
            expression:IsPrepared := TRUE
        FINALLY
            existsExecution:Dispose()
        END TRY
        RETURN

    PRIVATE STATIC METHOD PrepareInSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>, mode AS SqlSubqueryPreparationMode) AS VOID
        VAR subquery := expression:Subquery
        LOCAL isCorrelated := HasExternalSubqueryReference(subquery) AS LOGIC
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. ;
           !isCorrelated .AND. expression:IsPrepared
            RETURN
        ENDIF
        IF isCorrelated
            IF outerTableAliases == NULL .OR. HasUnsupportedSubqueryCorrelation(subquery, outerTableAliases)
                THROW Error{"Only references to the immediate outer query in an IN subquery WHERE clause are supported"}
            ENDIF
            IF mode == SqlSubqueryPreparationMode.DeferCorrelated
                expression:Values := List<USUAL>{}
                expression:IsPrepared := TRUE
                RETURN
            ENDIF
        ENDIF
        IF subquery:SelectList:Count != 1
            THROW Error{"IN subquery must return exactly one column"}
        ENDIF
        VAR inExecution := SqlSubqueryCursorExecution{subquery, outerTableAliases, isCorrelated}
        expression:IsPrepared := FALSE
        TRY
            // Correlated names are lexical references, not additional FROM
            // sources. Add their parent mappings only while executing this SELECT.
            inExecution:Execute()
            VAR alias := inExecution:Alias
            IF !Used(alias)
                THROW Error{"IN subquery did not produce a result cursor"}
            ENDIF
            IF (alias)->FCount() != 1
                THROW Error{"IN subquery must return exactly one column"}
            ENDIF
            VAR values := List<USUAL>{}
            (alias)->DbGoTop()
            DO WHILE !(alias)->Eof()
                values:Add((USUAL)(alias)->FieldGet(1))
                (alias)->DbSkip(1)
            ENDDO
            expression:Values := values
            expression:IsPrepared := TRUE
        FINALLY
            inExecution:Dispose()
        END TRY
        RETURN

    PRIVATE STATIC METHOD PrepareQuantifiedSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>, mode AS SqlSubqueryPreparationMode) AS VOID
        VAR quantifiedQuery := expression:Subquery
        LOCAL isCorrelated := HasExternalSubqueryReference(quantifiedQuery) AS LOGIC
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. ;
           !isCorrelated .AND. expression:IsPrepared
            RETURN
        ENDIF
        IF isCorrelated
            IF outerTableAliases == NULL .OR. HasUnsupportedSubqueryCorrelation(quantifiedQuery, outerTableAliases)
                THROW Error{"Only references to the immediate outer query in a quantified subquery WHERE clause are supported"}
            ENDIF
            IF mode == SqlSubqueryPreparationMode.DeferCorrelated
                expression:Values := List<USUAL>{}
                expression:IsPrepared := TRUE
                RETURN
            ENDIF
        ENDIF
        IF quantifiedQuery:SelectList:Count != 1
            THROW Error{"Quantified subquery must return exactly one column"}
        ENDIF
        VAR quantifiedExecution := SqlSubqueryCursorExecution{quantifiedQuery, outerTableAliases, isCorrelated}
        expression:IsPrepared := FALSE
        TRY
            quantifiedExecution:Execute()
            VAR quantifiedAlias := quantifiedExecution:Alias
            IF !Used(quantifiedAlias) .OR. (quantifiedAlias)->FCount() != 1
                THROW Error{"Quantified subquery must return exactly one column"}
            ENDIF
            VAR quantifiedValues := List<USUAL>{}
            (quantifiedAlias)->DbGoTop()
            DO WHILE !(quantifiedAlias)->Eof()
                quantifiedValues:Add((USUAL)(quantifiedAlias)->FieldGet(1))
                (quantifiedAlias)->DbSkip(1)
            ENDDO
            expression:Values := quantifiedValues
            expression:IsPrepared := TRUE
        FINALLY
            quantifiedExecution:Dispose()
        END TRY
        RETURN

    PRIVATE STATIC METHOD PrepareSubqueryChildren(expression AS SqlExpressionContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>, mode AS SqlSubqueryPreparationMode, ;
        scalarMemos AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>) AS VOID
        IF expression IS SqlParenExpressionContext VAR parenExpression
            PrepareSubqueryExpression(parenExpression:Expr, outerTableAliases, mode, scalarMemos)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            PrepareSubqueryExpression(prefixExpression:Expr, outerTableAliases, mode, scalarMemos)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            PrepareSubqueryExpression(binaryExpression:Left, outerTableAliases, mode, scalarMemos)
            PrepareSubqueryExpression(binaryExpression:Right, outerTableAliases, mode, scalarMemos)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                PrepareSubqueryExpression(child, outerTableAliases, mode, scalarMemos)
            NEXT
        ENDIF
        RETURN

    /// Determine whether a SELECT projection may produce NULL. LEFT JOIN's
    /// temporary source copies already mark NULL-extended fields nullable, so
    /// this uses the same metadata path for preserved and optional sides.
    PRIVATE STATIC METHOD InferCorrelatedScalarResultFieldDefinition(query AS FoxSelectContext) AS ARRAY
        IF query:SelectList:Count != 1
            RETURN NULL
        ENDIF
        LOCAL previousArea := VoDbGetSelect() AS DWORD
        LOCAL openedTables := List<STRING>{} AS List<STRING>
        TRY
            IF !OpenScalarInferenceTables(query, openedTables)
                RETURN NULL
            ENDIF
            RETURN InferScalarProjectionFieldDefinition(query:SelectList[0], ;
                query:TableAliases, query:DerivedTables)
        FINALLY
            FOREACH VAR tableName IN openedTables
                IF Used(tableName)
                    (tableName)->DbCloseArea()
                ENDIF
            NEXT
            IF previousArea > 0
                DbSelectArea(previousArea)
            ENDIF
        END TRY

    PRIVATE STATIC METHOD OpenScalarInferenceTables(query AS FoxSelectContext, ;
        openedTables AS IList<STRING>) AS LOGIC
        IF query == NULL
            RETURN TRUE
        ENDIF
        FOREACH VAR tableName IN query:TableList
            LOCAL derivedQuery AS FoxSelectContext
            IF query:DerivedTables != NULL .AND. query:DerivedTables:TryGetValue(tableName, OUT derivedQuery)
                IF !OpenScalarInferenceTables(derivedQuery, openedTables)
                    RETURN FALSE
                ENDIF
            ELSEIF !Used(tableName)
                IF !FoxEmbeddedSQL.OpenArea(tableName)
                    RETURN FALSE
                ENDIF
                openedTables:Add(tableName)
            ENDIF
        NEXT
        RETURN TRUE

END CLASS
END NAMESPACE
