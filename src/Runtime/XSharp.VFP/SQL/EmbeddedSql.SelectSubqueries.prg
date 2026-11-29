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

/// Owns the temporary cursor and work-area changes for one subquery execution.
INTERNAL CLASS SqlSubqueryCursorExecution
    INTERNAL Query AS FoxSelectContext
    INTERNAL Alias AS STRING
    PRIVATE _previousTarget AS STRING
    PRIVATE _savedArea AS DWORD
    PRIVATE _addedAliases AS List<STRING>

    INTERNAL CONSTRUCTOR(query AS FoxSelectContext, outerAliases AS Dictionary<STRING,STRING>, correlated AS LOGIC)
        SELF:Query := query
        SELF:Alias := "SQ" + Guid.NewGuid():ToString("N"):Substring(0, 8)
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
        outerTableAliases := NULL AS Dictionary<STRING,STRING>, deferCorrelated := FALSE AS LOGIC, ;
        refreshCorrelated := FALSE AS LOGIC, ;
        scalarMemos := NULL AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            VAR scalarQuery := scalarExpression:Subquery
            LOCAL scalarCorrelated := HasExternalSubqueryReference(scalarQuery) AS LOGIC
            IF refreshCorrelated .AND. !scalarCorrelated .AND. scalarExpression:IsPrepared
                RETURN
            ENDIF
            IF scalarCorrelated .AND. (outerTableAliases == NULL .OR. ;
               HasUnsupportedSubqueryCorrelation(scalarQuery, outerTableAliases))
                THROW Error{"Only references to the immediate outer query in a scalar subquery WHERE clause are supported"}
            ENDIF
            IF scalarQuery:SelectList:Count != 1
                THROW Error{"Scalar subquery must return exactly one column"}
            ENDIF
            IF scalarCorrelated .AND. deferCorrelated
                scalarExpression:Value := NULL
                IF scalarExpression:ResultFieldDefinition == NULL
                    scalarExpression:ResultFieldDefinition := InferCorrelatedScalarResultFieldDefinition(scalarQuery)
                ENDIF
                IF SqlOptimizationsEnabled() .AND. scalarMemos != NULL .AND. ;
                   !scalarMemos:ContainsKey(scalarExpression)
                    VAR deferredMemo := TryCreateCorrelatedScalarMemo(scalarQuery, outerTableAliases)
                    IF deferredMemo != NULL
                        scalarMemos[scalarExpression] := deferredMemo
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCachePlans)
                    ENDIF
                ENDIF
                scalarExpression:IsPrepared := TRUE
                RETURN
            ENDIF
            LOCAL scalarMemo := NULL AS SqlCorrelatedScalarMemo
            LOCAL scalarMemoKey := USUAL[]{1} AS USUAL[]
            LOCAL useScalarMemo := FALSE AS LOGIC
            IF scalarMemos != NULL
                useScalarMemo := scalarMemos:TryGetValue(scalarExpression, OUT scalarMemo)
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
                    // A NULL equality key cannot match an inner row. An
                    // ungrouped COUNT therefore returns zero; other scalar
                    // queries with no matching row return NULL.
                    IF IsCountOnlyProjection(scalarQuery:SelectList[0])
                        scalarExpression:Value := 0
                    ELSE
                        scalarExpression:Value := NULL
                    ENDIF
                    scalarExpression:IsPrepared := TRUE
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarNullKeys)
                    RETURN
                ENDIF
                LOCAL memoValue AS USUAL
                IF scalarMemo:Values:TryGetValue(scalarMemoKey, OUT memoValue)
                    scalarExpression:Value := memoValue
                    scalarExpression:IsPrepared := TRUE
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCacheHits)
                    RETURN
                ENDIF
            ENDIF
            VAR scalarExecution := SqlSubqueryCursorExecution{scalarQuery, outerTableAliases, scalarCorrelated}
            scalarExpression:IsPrepared := FALSE
            TRY
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ScalarExecutions)
                scalarExecution:Execute()
                VAR scalarAlias := scalarExecution:Alias
                IF !Used(scalarAlias) .OR. (scalarAlias)->FCount() != 1
                    THROW Error{"Scalar subquery must return exactly one column"}
                ENDIF
                scalarExpression:ResultFieldDefinition := (scalarAlias)->DbStruct()[1]
                (scalarAlias)->DbGoTop()
                scalarExpression:Value := NULL
                IF !(scalarAlias)->Eof()
                    scalarExpression:Value := (USUAL)(scalarAlias)->FieldGet(1)
                    (scalarAlias)->DbSkip(1)
                    IF !(scalarAlias)->Eof()
                        THROW Error{"Scalar subquery returned more than one record"}
                    ENDIF
                ENDIF
                scalarExpression:IsPrepared := TRUE
                IF useScalarMemo
                    scalarMemo:Values[scalarMemoKey] := scalarExpression:Value
                ENDIF
            FINALLY
                scalarExecution:Dispose()
            END TRY
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR existsExpression .AND. existsExpression:IsExists()
            VAR existsQuery := existsExpression:Subquery
            VAR existsAggregates := List<SqlAggregateExpressionContext>{}
            FOREACH VAR selectedExpression IN existsQuery:SelectList
                CollectAggregates(selectedExpression, existsAggregates)
            NEXT
            IF existsAggregates:Count > 0
                THROW Error{"Aggregate expressions in EXISTS subqueries are not supported"}
            ENDIF
            LOCAL existsCorrelated := HasExternalSubqueryReference(existsQuery) AS LOGIC
            IF refreshCorrelated .AND. !existsCorrelated .AND. existsExpression:IsPrepared
                RETURN
            ENDIF
            IF existsCorrelated .AND. (outerTableAliases == NULL .OR. ;
               HasUnsupportedSubqueryCorrelation(existsQuery, outerTableAliases))
                THROW Error{"Only references to the immediate outer query in an EXISTS subquery WHERE clause are supported"}
            ENDIF
            IF existsCorrelated .AND. deferCorrelated
                existsExpression:HasRows := FALSE
                existsExpression:IsPrepared := TRUE
                RETURN
            ENDIF
            VAR existsExecution := SqlSubqueryCursorExecution{existsQuery, outerTableAliases, existsCorrelated}
            existsExpression:IsPrepared := FALSE
            TRY
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ExistsExecutions)
                existsExecution:Execute()
                VAR existsAlias := existsExecution:Alias
                IF !Used(existsAlias)
                    THROW Error{"EXISTS subquery did not produce a result cursor"}
                ENDIF
                (existsAlias)->DbGoTop()
                existsExpression:HasRows := !(existsAlias)->Eof()
                existsExpression:IsPrepared := TRUE
            FINALLY
                existsExecution:Dispose()
            END TRY
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            VAR subquery := inExpression:Subquery
            LOCAL isCorrelated := HasExternalSubqueryReference(subquery) AS LOGIC
            IF refreshCorrelated .AND. !isCorrelated .AND. inExpression:IsPrepared
                RETURN
            ENDIF
            IF isCorrelated
                IF outerTableAliases == NULL .OR. HasUnsupportedSubqueryCorrelation(subquery, outerTableAliases)
                    THROW Error{"Only references to the immediate outer query in an IN subquery WHERE clause are supported"}
                ENDIF
                IF deferCorrelated
                    inExpression:Values := List<USUAL>{}
                    inExpression:IsPrepared := TRUE
                    RETURN
                ENDIF
            ENDIF
            IF subquery:SelectList:Count != 1
                THROW Error{"IN subquery must return exactly one column"}
            ENDIF
            VAR inExecution := SqlSubqueryCursorExecution{subquery, outerTableAliases, isCorrelated}
            inExpression:IsPrepared := FALSE
            TRY
                // Correlated names are lexical references, not additional FROM
                // sources. Add their parent alias mappings only while resolving
                // and executing this inner SELECT.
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
                inExpression:Values := values
                inExpression:IsPrepared := TRUE
            FINALLY
                inExecution:Dispose()
            END TRY
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR quantifiedExpression .AND. quantifiedExpression:IsQuantified()
            VAR quantifiedQuery := quantifiedExpression:Subquery
            LOCAL isQuantifiedCorrelated := HasExternalSubqueryReference(quantifiedQuery) AS LOGIC
            IF refreshCorrelated .AND. !isQuantifiedCorrelated .AND. quantifiedExpression:IsPrepared
                RETURN
            ENDIF
            IF isQuantifiedCorrelated
                IF outerTableAliases == NULL .OR. HasUnsupportedSubqueryCorrelation(quantifiedQuery, outerTableAliases)
                    THROW Error{"Only references to the immediate outer query in a quantified subquery WHERE clause are supported"}
                ENDIF
                IF deferCorrelated
                    quantifiedExpression:Values := List<USUAL>{}
                    quantifiedExpression:IsPrepared := TRUE
                    RETURN
                ENDIF
            ENDIF
            IF quantifiedQuery:SelectList:Count != 1
                THROW Error{"Quantified subquery must return exactly one column"}
            ENDIF
            VAR quantifiedExecution := SqlSubqueryCursorExecution{quantifiedQuery, outerTableAliases, isQuantifiedCorrelated}
            quantifiedExpression:IsPrepared := FALSE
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
                quantifiedExpression:Values := quantifiedValues
                quantifiedExpression:IsPrepared := TRUE
            FINALLY
                quantifiedExecution:Dispose()
            END TRY
            RETURN
        ENDIF
        IF expression IS SqlParenExpressionContext VAR parenExpression
            PrepareSubqueryExpression(parenExpression:Expr, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            PrepareSubqueryExpression(prefixExpression:Expr, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            PrepareSubqueryExpression(binaryExpression:Left, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
            PrepareSubqueryExpression(binaryExpression:Right, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                PrepareSubqueryExpression(child, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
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
