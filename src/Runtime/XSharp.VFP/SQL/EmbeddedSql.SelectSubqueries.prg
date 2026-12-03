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

BEGIN NAMESPACE XSharp.VFP

INTERNAL ENUM SqlSubqueryPreparationMode
    MEMBER ExecuteImmediately := 0
    MEMBER DeferCorrelated := 1
    MEMBER RefreshCorrelated := 2
END ENUM

/// Owns the temporary cursor, temp files, and work-area changes for one subquery execution.
INTERNAL CLASS SqlSubqueryCursorExecution
    INTERNAL Query AS FoxSelectContext
    INTERNAL Alias AS STRING
    PRIVATE _previousTarget AS STRING
    PRIVATE _areaScope AS SqlWorkAreaScope
    PRIVATE _addedAliases AS List<STRING>

    INTERNAL CONSTRUCTOR(query AS FoxSelectContext, outerAliases AS Dictionary<STRING,STRING>, correlated AS LOGIC)
        SELF:Query := query
        SELF:Alias := SqlTemporaryNames.NewAlias("SQ")
        SELF:_previousTarget := query:TargetCursor
        SELF:_areaScope := SqlWorkAreaScope.Capture()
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
        RETURN

    INTERNAL METHOD Execute() AS VOID
        FoxEmbeddedSQL.ExecuteSelect(SELF:Query)
        RETURN

    INTERNAL METHOD Dispose() AS VOID
        SELF:Query:TargetCursor := SELF:_previousTarget
        FOREACH VAR aliasName IN SELF:_addedAliases
            SELF:Query:TableAliases:Remove(aliasName)
        NEXT
        SqlTableFiles.CloseAndDeleteCursor(SELF:Alias)
        SELF:_areaScope:Restore()
        RETURN
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    INTERNAL STATIC METHOD PrepareDeleteInPredicate(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, tableName AS STRING, candidateRows OUT List<LONG>) AS SqlExpressionPlan
        candidateRows := NULL
        IF !(expression IS SqlSubqueryExpressionContext VAR inExpression) .OR. ;
           !inExpression:IsIn() .OR. inExpression:IsNegated
            THROW Error{"DELETE currently supports only a positive IN (SELECT ...) predicate"}
        ENDIF
        IF HasExternalSubqueryReference(inExpression:Subquery, aliases)
            THROW Error{"Correlated DELETE IN subqueries are not supported yet"}
        ENDIF

        VAR subqueryResults := SqlSubqueryResultStore{}
        PrepareSubqueryExpression(expression, aliases, SqlSubqueryPreparationMode.ExecuteImmediately, NULL, subqueryResults)
        VAR evaluationContext := SqlExpressionEvaluationContext{aliases, NULL, subqueryResults}
        VAR predicate := SqlExpressionExecutor.CompilePredicate(expression, evaluationContext)
        IF SqlOptimizationsEnabled() .AND. IsSafeMembershipRemainder(expression, aliases, FALSE, subqueryResults)
            VAR candidate := FindMembershipCandidate(expression, aliases, tableName, subqueryResults)
            IF candidate != NULL
                candidateRows := BuildMembershipCandidates(candidate, aliases, tableName, subqueryResults)
            ENDIF
        ENDIF
        RETURN predicate

    PRIVATE STATIC METHOD IsSimpleEmptyNullProjection(expression AS SqlExpressionContext) AS LOGIC
        VAR unwrapped := UnwrapParens(expression)
        VAR aggregates := List<SqlAggregateExpressionContext>{}
        CollectAggregates(unwrapped, aggregates)
        // A non-aggregate scalar subquery matching 0 rows always evaluates to NULL.
        IF aggregates:Count == 0
            RETURN TRUE
        ENDIF
        IF unwrapped IS SqlAggregateExpressionContext VAR agg
            VAR fn := agg:FunctionToken:Type
            RETURN fn == XTokenType.SUM .OR. fn == XTokenType.AVG .OR. ;
                   fn == XTokenType.MIN .OR. fn == XTokenType.MAX
        ENDIF
        RETURN FALSE

    INTERNAL STATIC METHOD PrepareSubqueryExpression(expression AS SqlExpressionContext, ;
        outerTableAliases := NULL AS Dictionary<STRING,STRING>, ;
        mode := SqlSubqueryPreparationMode.ExecuteImmediately AS SqlSubqueryPreparationMode, ;
        scalarMemos := NULL AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF subqueryExpression:IsScalar()
                PrepareScalarSubquery(subqueryExpression, outerTableAliases, mode, scalarMemos, subqueryResults)
                RETURN
            ELSEIF subqueryExpression:IsExists()
                PrepareExistsSubquery(subqueryExpression, outerTableAliases, mode, subqueryResults)
                RETURN
            ELSEIF subqueryExpression:IsIn()
                PrepareValueListSubquery(subqueryExpression, outerTableAliases, mode, subqueryResults, "an IN", "IN")
                RETURN
            ELSEIF subqueryExpression:IsQuantified()
                PrepareValueListSubquery(subqueryExpression, outerTableAliases, mode, subqueryResults, "a quantified", "Quantified")
                RETURN
            ENDIF
        ENDIF

        expression:ForEachChild({ child => ;
            PrepareSubqueryExpression(child, outerTableAliases, mode, scalarMemos, subqueryResults) })
        RETURN

    PRIVATE STATIC METHOD GetOrCreateSubqueryResult(expression AS SqlSubqueryExpressionContext, ;
        subqueryResults AS SqlSubqueryResultStore) AS SqlSubqueryResult
        IF subqueryResults != NULL
            RETURN subqueryResults:GetOrCreate(expression)
        ENDIF
        VAR legacy := SqlSubqueryResult{}
        legacy:HasRows := expression:HasRows
        legacy:Value := expression:Value
        legacy:ResultFieldDefinition := expression:ResultFieldDefinition
        legacy:Values := expression:Values
        legacy:IsPrepared := expression:IsPrepared
        RETURN legacy

    PRIVATE STATIC METHOD SyncLegacySubqueryNode(expression AS SqlSubqueryExpressionContext, ;
        result AS SqlSubqueryResult, subqueryResults AS SqlSubqueryResultStore) AS VOID
        IF subqueryResults != NULL
            RETURN
        ENDIF
        expression:HasRows := result:HasRows
        expression:Value := result:Value
        expression:ResultFieldDefinition := result:ResultFieldDefinition
        expression:Values := result:Values
        expression:IsPrepared := result:IsPrepared
        RETURN

    PRIVATE STATIC METHOD ShouldSkipSubqueryPreparation(query AS FoxSelectContext, isPrepared AS LOGIC, ;
        outerTableAliases AS Dictionary<STRING,STRING>, mode AS SqlSubqueryPreparationMode, ;
        articleAndKind AS STRING, isCorrelated OUT LOGIC, shouldDefer OUT LOGIC) AS LOGIC
        isCorrelated := HasExternalSubqueryReference(query, outerTableAliases)
        shouldDefer := FALSE
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. !isCorrelated .AND. isPrepared
            RETURN TRUE
        ENDIF
        IF isCorrelated .AND. (outerTableAliases == NULL .OR. ;
           HasUnsupportedSubqueryCorrelation(query, outerTableAliases))
            THROW Error{"Only references to the immediate outer query in " + articleAndKind + ;
                        " subquery WHERE clause are supported"}
        ENDIF
        shouldDefer := isCorrelated .AND. mode == SqlSubqueryPreparationMode.DeferCorrelated
        RETURN FALSE

    PRIVATE STATIC METHOD PrepareScalarSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>, mode AS SqlSubqueryPreparationMode, ;
        scalarMemos AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>, ;
        subqueryResults AS SqlSubqueryResultStore) AS VOID
        VAR scalarQuery := expression:Subquery
        VAR result := GetOrCreateSubqueryResult(expression, subqueryResults)
        LOCAL scalarCorrelated AS LOGIC
        LOCAL shouldDefer AS LOGIC
        IF ShouldSkipSubqueryPreparation(scalarQuery, result:IsPrepared, outerTableAliases, mode, ;
            "a scalar", OUT scalarCorrelated, OUT shouldDefer)
            RETURN
        ENDIF
        IF scalarQuery:SelectList:Count != 1
            THROW Error{"Scalar subquery must return exactly one column"}
        ENDIF
        IF shouldDefer
            result:Value := NULL
            IF result:ResultFieldDefinition == NULL
                result:ResultFieldDefinition := InferCorrelatedScalarResultFieldDefinition(scalarQuery)
            ENDIF
            IF SqlOptimizationsEnabled() .AND. scalarMemos != NULL .AND. ;
               !scalarMemos:ContainsKey(expression)
                VAR deferredMemo := TryCreateCorrelatedScalarMemo(scalarQuery, outerTableAliases)
                IF deferredMemo != NULL
                    scalarMemos[expression] := deferredMemo
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCachePlans)
                ENDIF
            ENDIF
            result:IsPrepared := TRUE
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            RETURN
        ENDIF

        LOCAL scalarMemo := NULL AS SqlCorrelatedScalarMemo
        LOCAL useScalarMemo := scalarMemos != NULL .AND. scalarMemos:TryGetValue(expression, OUT scalarMemo) AS LOGIC
        LOCAL memoKeyBuffer := NULL AS USUAL[]
        IF useScalarMemo
            LOCAL hasNullScalarKey AS LOGIC
            memoKeyBuffer := scalarMemo:EvaluateProbeKey(OUT hasNullScalarKey)
            IF hasNullScalarKey
                // A NULL equality key cannot match an inner row. Only shortcut
                // bare COUNT (returns 0) or bare column/SUM/AVG/MIN/MAX (returns NULL);
                // compound expressions like COUNT(*) + 1 or NVL(SUM(x), 0) must execute.
                VAR unwrappedProj := UnwrapParens(scalarQuery:SelectList[0])
                IF unwrappedProj IS SqlAggregateExpressionContext VAR aggProj .AND. ;
                   (aggProj:FunctionToken:Type == XTokenType.COUNT .OR. aggProj:FunctionToken:Type == XTokenType.CNT)
                    result:Value := 0
                    result:IsPrepared := TRUE
                    SyncLegacySubqueryNode(expression, result, subqueryResults)
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarNullKeys)
                    RETURN
                ELSEIF IsSimpleEmptyNullProjection(unwrappedProj)
                    result:Value := NULL
                    result:IsPrepared := TRUE
                    SyncLegacySubqueryNode(expression, result, subqueryResults)
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarNullKeys)
                    RETURN
                ENDIF
            ENDIF
            LOCAL memoValue AS USUAL
            IF scalarMemo:Values:TryGetValue(memoKeyBuffer, OUT memoValue)
                result:Value := memoValue
                result:IsPrepared := TRUE
                SyncLegacySubqueryNode(expression, result, subqueryResults)
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCacheHits)
                RETURN
            ENDIF
        ENDIF

        VAR scalarExecution := SqlSubqueryCursorExecution{scalarQuery, outerTableAliases, scalarCorrelated}
        result:IsPrepared := FALSE
        TRY
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ScalarExecutions)
            scalarExecution:Execute()
            VAR scalarAlias := scalarExecution:Alias
            IF !Used(scalarAlias) .OR. (scalarAlias)->FCount() != 1
                THROW Error{"Scalar subquery must return exactly one column"}
            ENDIF
            result:ResultFieldDefinition := (scalarAlias)->DbStruct()[1]
            (scalarAlias)->DbGoTop()
            result:Value := NULL
            IF !(scalarAlias)->Eof()
                result:Value := (USUAL)(scalarAlias)->FieldGet(1)
                (scalarAlias)->DbSkip(1)
                IF !(scalarAlias)->Eof()
                    THROW Error{"Scalar subquery returned more than one record"}
                ENDIF
            ENDIF
            result:IsPrepared := TRUE
            IF useScalarMemo
                scalarMemo:StoreValue(memoKeyBuffer, result:Value)
            ENDIF
        FINALLY
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            scalarExecution:Dispose()
        END TRY
        RETURN

    PRIVATE STATIC METHOD PrepareExistsSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>, mode AS SqlSubqueryPreparationMode, ;
        subqueryResults AS SqlSubqueryResultStore) AS VOID
        VAR existsQuery := expression:Subquery
        VAR existsAggregates := List<SqlAggregateExpressionContext>{}
        FOREACH VAR selectedExpression IN existsQuery:SelectList
            CollectAggregates(selectedExpression, existsAggregates)
        NEXT
        IF existsAggregates:Count > 0
            THROW Error{"Aggregate expressions in EXISTS subqueries are not supported"}
        ENDIF

        VAR result := GetOrCreateSubqueryResult(expression, subqueryResults)
        LOCAL existsCorrelated AS LOGIC
        LOCAL shouldDefer AS LOGIC
        IF ShouldSkipSubqueryPreparation(existsQuery, result:IsPrepared, outerTableAliases, mode, ;
            "an EXISTS", OUT existsCorrelated, OUT shouldDefer)
            RETURN
        ENDIF
        IF shouldDefer
            result:HasRows := FALSE
            result:IsPrepared := TRUE
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            RETURN
        ENDIF

        VAR existsExecution := SqlSubqueryCursorExecution{existsQuery, outerTableAliases, existsCorrelated}
        result:IsPrepared := FALSE
        TRY
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ExistsExecutions)
            existsExecution:Execute()
            VAR existsAlias := existsExecution:Alias
            IF !Used(existsAlias)
                THROW Error{"EXISTS subquery did not produce a result cursor"}
            ENDIF
            (existsAlias)->DbGoTop()
            result:HasRows := !(existsAlias)->Eof()
            result:IsPrepared := TRUE
        FINALLY
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            existsExecution:Dispose()
        END TRY
        RETURN

    PRIVATE STATIC METHOD PrepareValueListSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>, mode AS SqlSubqueryPreparationMode, ;
        subqueryResults AS SqlSubqueryResultStore, articleAndKind AS STRING, shortKind AS STRING) AS VOID
        VAR subquery := expression:Subquery
        VAR result := GetOrCreateSubqueryResult(expression, subqueryResults)
        LOCAL isCorrelated AS LOGIC
        LOCAL shouldDefer AS LOGIC
        IF ShouldSkipSubqueryPreparation(subquery, result:IsPrepared, outerTableAliases, mode, ;
            articleAndKind, OUT isCorrelated, OUT shouldDefer)
            RETURN
        ENDIF
        IF shouldDefer
            result:Values := List<USUAL>{}
            result:IsPrepared := TRUE
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            RETURN
        ENDIF
        IF subquery:SelectList:Count != 1
            THROW Error{shortKind + " subquery must return exactly one column"}
        ENDIF

        VAR execution := SqlSubqueryCursorExecution{subquery, outerTableAliases, isCorrelated}
        result:IsPrepared := FALSE
        TRY
            // Correlated names are lexical references, not additional FROM
            // sources. Add their parent mappings only while executing this SELECT.
            execution:Execute()
            VAR alias := execution:Alias
            IF !Used(alias)
                THROW Error{shortKind + " subquery did not produce a result cursor"}
            ENDIF
            IF (alias)->FCount() != 1
                THROW Error{shortKind + " subquery must return exactly one column"}
            ENDIF
            VAR values := List<USUAL>{}
            (alias)->DbGoTop()
            DO WHILE !(alias)->Eof()
                values:Add((USUAL)(alias)->FieldGet(1))
                (alias)->DbSkip(1)
            ENDDO
            result:Values := values
            result:IsPrepared := TRUE
        FINALLY
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            execution:Dispose()
        END TRY
        RETURN

    /// Determine whether a SELECT projection may produce NULL. LEFT JOIN's
    /// temporary source copies already mark NULL-extended fields nullable, so
    /// this uses the same metadata path for preserved and optional sides.
    PRIVATE STATIC METHOD InferCorrelatedScalarResultFieldDefinition(query AS FoxSelectContext) AS ARRAY
        IF query:SelectList:Count != 1
            RETURN NULL
        ENDIF
        VAR areaScope := SqlWorkAreaScope.Capture()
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
            areaScope:Restore()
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
