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

/// Owns the temporary cursor, temp files, and work-area changes for one subquery execution.
INTERNAL CLASS SqlSubqueryCursorExecution
    INTERNAL Query AS FoxSelectContext
    INTERNAL Result AS SqlSubqueryResult
    INTERNAL Kind AS SqlInMemorySubqueryKind
    INTERNAL Alias AS STRING
    PRIVATE _cursor AS SqlOwnedCursor
    PRIVATE _previousTarget AS STRING
    PRIVATE _areaScope AS SqlWorkAreaScope
    PRIVATE _outerScope AS SqlCorrelationScope

    INTERNAL CONSTRUCTOR(query AS FoxSelectContext, outerScope AS SqlCorrelationScope, correlated AS LOGIC)
        SELF:Query := query
        SELF:Alias := SqlTemporaryNames.NewAlias("SQ")
        SELF:_previousTarget := query:TargetCursor
        SELF:_areaScope := SqlWorkAreaScope.Capture()
        SELF:_outerScope := IIF(correlated, outerScope, NULL)
        query:TargetCursor := SELF:Alias
        RETURN

    INTERNAL METHOD Execute(output AS SqlSubqueryResult, kind AS SqlInMemorySubqueryKind) AS IRdd
        SELF:Result := output
        SELF:Kind := kind
        SqlEngine.ExecuteSelect(SELF:Query, NULL, SELF, SELF:_outerScope)
        IF output:IsPrepared
            RETURN NULL
        ENDIF
        VAR result := SqlWorkarea.TryGetRdd(SELF:Alias)
        IF result != NULL
            SELF:_cursor := SqlOwnedCursor{result}
        ENDIF
        RETURN result

    INTERNAL METHOD Dispose() AS VOID
        SELF:Query:TargetCursor := SELF:_previousTarget
        TRY
            SELF:_cursor:Close()
        FINALLY
            SELF:_areaScope:Restore()
        END TRY
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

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

    PRIVATE STATIC METHOD CanShortcutNullScalarKey(query AS FoxSelectContext) AS LOGIC
        RETURN query:GroupByItems:Count == 0 .AND. query:HavingClause == NULL .AND. ;
               query:TopExpression == NULL .AND. String.IsNullOrEmpty(query:TopCount) .AND. ;
               query:UnionBranches:Count == 0

    INTERNAL STATIC METHOD PrepareSubqueryExpression(expression AS SqlExpressionContext, ;
        outerScope := NULL AS SqlCorrelationScope, ;
        mode := SqlSubqueryPreparationMode.ExecuteImmediately AS SqlSubqueryPreparationMode, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            LOCAL valueNeedsRefresh := PrepareSubqueryExpression(subqueryExpression:ValueExpression, ;
                outerScope, mode, subqueryResults) AS LOGIC
            LOCAL subqueryNeedsRefresh := FALSE AS LOGIC
            IF subqueryExpression:IsScalar()
                subqueryNeedsRefresh := PrepareScalarSubquery(subqueryExpression, outerScope, mode, subqueryResults)
            ELSEIF subqueryExpression:IsExists()
                subqueryNeedsRefresh := PrepareExistsSubquery(subqueryExpression, outerScope, mode, subqueryResults)
            ELSEIF subqueryExpression:IsIn()
                subqueryNeedsRefresh := PrepareValueListSubquery(subqueryExpression, outerScope, mode, subqueryResults, "IN")
            ELSEIF subqueryExpression:IsQuantified()
                subqueryNeedsRefresh := PrepareValueListSubquery(subqueryExpression, outerScope, mode, subqueryResults, "Quantified")
            ENDIF
            RETURN valueNeedsRefresh .OR. subqueryNeedsRefresh
        ENDIF

        LOCAL needsRefresh := FALSE AS LOGIC
        expression:ForEachChild({ child => ;
            needsRefresh := PrepareSubqueryExpression(child, outerScope, mode, subqueryResults) .OR. needsRefresh })
        RETURN needsRefresh

    PRIVATE STATIC METHOD GetOrCreateSubqueryResult(expression AS SqlSubqueryExpressionContext, ;
        subqueryResults AS SqlSubqueryResultStore) AS SqlSubqueryResult
        IF subqueryResults != NULL
            RETURN subqueryResults:GetOrCreate(expression)
        ENDIF
        VAR legacy := SqlSubqueryResult{}
        legacy:HasRows := expression:HasRows
        legacy:Value := expression:Value
        legacy:ResultFieldDefinition := SqlFieldDefinition.FromLegacy(expression:ResultFieldDefinition)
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
        expression:ResultFieldDefinition := result:ResultFieldDefinition?:ToLegacy()
        expression:Values := result:Values
        expression:IsPrepared := result:IsPrepared
        RETURN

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

    PRIVATE STATIC METHOD PrepareScalarSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope, mode AS SqlSubqueryPreparationMode, ;
        subqueryResults AS SqlSubqueryResultStore) AS LOGIC
        VAR scalarQuery := expression:Subquery
        VAR result := GetOrCreateSubqueryResult(expression, subqueryResults)
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. result:ScalarEvaluator != NULL
            IF !result:ScalarEvaluator:IsCardinalitySafe
                result:ScalarEvaluator:CheckCardinality()
            ENDIF
            RETURN FALSE
        ENDIF
        IF ShouldSkipSubqueryPreparation(scalarQuery, result:IsPrepared, outerScope, mode, ;
            OUT VAR scalarCorrelated, OUT VAR shouldDefer)
            RETURN FALSE
        ENDIF
        IF scalarQuery:SelectList:Count != 1
            THROW Error{"Scalar subquery must return exactly one column"}
        ENDIF
        IF shouldDefer
            result:Value := NULL
            IF result:ResultFieldDefinition == NULL
                result:ResultFieldDefinition := InferCorrelatedScalarResultFieldDefinition(scalarQuery, outerScope)
            ENDIF
            IF CanOptimizeSubqueries(outerScope) .AND. subqueryResults != NULL .AND. HasStableQueryExpressions(scalarQuery)
                IF result:ScalarEvaluator == NULL
                    result:ScalarEvaluator := TryCreateCorrelatedScalarEvaluator(scalarQuery, outerScope)
                ENDIF
                IF result:ScalarEvaluator == NULL .AND. result:ScalarMemo == NULL
                    VAR deferredMemo := TryCreateCorrelatedScalarMemo(scalarQuery, outerScope)
                    IF deferredMemo != NULL
                        result:ScalarMemo := deferredMemo
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCachePlans)
                    ENDIF
                ENDIF
            ENDIF
            result:IsPrepared := TRUE
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            RETURN result:ScalarEvaluator == NULL .OR. !result:ScalarEvaluator:IsCardinalitySafe
        ENDIF

        LOCAL scalarMemo := result:ScalarMemo AS SqlCorrelatedScalarMemo
        LOCAL useScalarMemo := scalarMemo != NULL AS LOGIC
        LOCAL memoKeyBuffer := NULL AS USUAL[]
        LOCAL hasNullScalarKey := FALSE AS LOGIC
        LOCAL canCacheMemoKey := FALSE AS LOGIC
        IF useScalarMemo
            memoKeyBuffer := scalarMemo:EvaluateProbeKey(OUT hasNullScalarKey)
            canCacheMemoKey := !hasNullScalarKey .OR. scalarMemo:AllowNullKeyComponents
            IF hasNullScalarKey .AND. !scalarMemo:AllowNullKeyComponents
                // A NULL equality key cannot match an inner row. Only shortcut
                // ungrouped/unfiltered bare COUNT (returns 0) or bare column/SUM/AVG/MIN/MAX (returns NULL);
                // GROUP BY, HAVING, TOP, and compound expressions must execute.
                IF CanShortcutNullScalarKey(scalarQuery)
                    VAR unwrappedProj := UnwrapParens(scalarQuery:SelectList[0])
                    IF unwrappedProj IS SqlAggregateExpressionContext VAR aggProj .AND. ;
                       (aggProj:FunctionToken:Type == XTokenType.COUNT .OR. aggProj:FunctionToken:Type == XTokenType.CNT)
                        result:Value := 0
                        result:IsPrepared := TRUE
                        SyncLegacySubqueryNode(expression, result, subqueryResults)
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarNullKeys)
                        RETURN TRUE
                    ELSEIF IsSimpleEmptyNullProjection(unwrappedProj)
                        result:Value := NULL
                        result:IsPrepared := TRUE
                        SyncLegacySubqueryNode(expression, result, subqueryResults)
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarNullKeys)
                        RETURN TRUE
                    ENDIF
                ENDIF
            ELSEIF canCacheMemoKey
                IF scalarMemo:Values:TryGetValue(memoKeyBuffer, OUT VAR memoValue)
                    result:Value := memoValue
                    result:IsPrepared := TRUE
                    SyncLegacySubqueryNode(expression, result, subqueryResults)
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCacheHits)
                    RETURN TRUE
                ENDIF
            ENDIF
        ENDIF

        result:IsPrepared := FALSE
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ScalarExecutions)
        IF TryExecuteSimpleSubqueryInMemory(scalarQuery, SqlInMemorySubqueryKind.Scalar, outerScope, scalarCorrelated, result)
            IF canCacheMemoKey
                scalarMemo:StoreValue(memoKeyBuffer, result:Value)
            ENDIF
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            RETURN scalarCorrelated
        ENDIF

        VAR scalarExecution := SqlSubqueryCursorExecution{scalarQuery, outerScope, scalarCorrelated}
        TRY
            VAR scalarRdd := scalarExecution:Execute(result, SqlInMemorySubqueryKind.Scalar)
            IF !result:IsPrepared
                IF scalarRdd == NULL .OR. scalarRdd:FieldCount != 1
                    THROW Error{"Scalar subquery must return exactly one column"}
                ENDIF
                SqlWorkarea.SelectAreaFast(scalarRdd:Area)
                result:ResultFieldDefinition := ReadSqlField(scalarRdd, 1)
                SqlWorkarea.GoTopChecked(scalarRdd)
                result:Value := NULL
                IF !scalarRdd:EoF
                    result:Value := SqlValue.FromField(scalarRdd:GetValue(1))
                    SqlWorkarea.SkipChecked(scalarRdd, 1)
                    IF !scalarRdd:EoF
                        THROW Error{"Scalar subquery returned more than one record"}
                    ENDIF
                ENDIF
                result:IsPrepared := TRUE
            ENDIF
            IF canCacheMemoKey
                scalarMemo:StoreValue(memoKeyBuffer, result:Value)
            ENDIF
        FINALLY
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            scalarExecution:Dispose()
        END TRY
        RETURN scalarCorrelated

    PRIVATE STATIC METHOD ValidateNoAggregatesInExistsQuery(existsQuery AS FoxSelectContext) AS VOID
        VAR existsAggregates := List<SqlAggregateExpressionContext>{}
        FOREACH VAR selectedExpression IN existsQuery:SelectList
            CollectAggregates(selectedExpression, existsAggregates)
        NEXT
        FOREACH VAR branch IN existsQuery:UnionBranches
            FOREACH VAR selectedExpression IN branch:SelectList
                CollectAggregates(selectedExpression, existsAggregates)
            NEXT
        NEXT
        IF existsAggregates:Count > 0
            THROW Error{"Aggregate expressions in EXISTS subqueries are not supported"}
        ENDIF
        RETURN

    PRIVATE STATIC METHOD PrepareExistsSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope, mode AS SqlSubqueryPreparationMode, ;
        subqueryResults AS SqlSubqueryResultStore) AS LOGIC
        VAR existsQuery := expression:Subquery
        ValidateNoAggregatesInExistsQuery(existsQuery)

        VAR result := GetOrCreateSubqueryResult(expression, subqueryResults)
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. result:ExistsEvaluator != NULL
            RETURN FALSE
        ENDIF
        IF ShouldSkipSubqueryPreparation(existsQuery, result:IsPrepared, outerScope, mode, ;
            OUT VAR existsCorrelated, OUT VAR shouldDefer)
            RETURN FALSE
        ENDIF
        IF shouldDefer
            result:HasRows := FALSE
            IF CanOptimizeSubqueries(outerScope) .AND. subqueryResults != NULL .AND. result:ExistsEvaluator == NULL .AND. ;
               HasStableQueryExpressions(existsQuery, SqlReuseScope.Correlated, TRUE)
                result:ExistsEvaluator := TryCreateCorrelatedExistsEvaluator(existsQuery, outerScope)
            ENDIF
            result:IsPrepared := TRUE
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            RETURN result:ExistsEvaluator == NULL
        ENDIF

        result:IsPrepared := FALSE
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ExistsExecutions)
        IF TryExecuteSimpleSubqueryInMemory(existsQuery, SqlInMemorySubqueryKind.Exists, outerScope, existsCorrelated, result)
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            RETURN existsCorrelated
        ENDIF

        VAR existsExecution := SqlSubqueryCursorExecution{existsQuery, outerScope, existsCorrelated}
        TRY
            VAR existsRdd := existsExecution:Execute(result, SqlInMemorySubqueryKind.Exists)
            IF existsRdd != NULL
                SqlWorkarea.GoTopChecked(existsRdd)
                result:HasRows := !existsRdd:EoF
                result:IsPrepared := TRUE
            ELSEIF !result:IsPrepared
                THROW Error{"EXISTS subquery did not produce a result cursor"}
            ENDIF
        FINALLY
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            existsExecution:Dispose()
        END TRY
        RETURN existsCorrelated

    PRIVATE STATIC METHOD PrepareValueListSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope, mode AS SqlSubqueryPreparationMode, ;
        subqueryResults AS SqlSubqueryResultStore, shortKind AS STRING) AS LOGIC
        VAR subquery := expression:Subquery
        VAR result := GetOrCreateSubqueryResult(expression, subqueryResults)
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. result:InEvaluator != NULL
            RETURN FALSE
        ENDIF
        IF ShouldSkipSubqueryPreparation(subquery, result:IsPrepared, outerScope, mode, ;
            OUT VAR isCorrelated, OUT VAR shouldDefer)
            RETURN FALSE
        ENDIF
        IF subquery:SelectList:Count != 1
            THROW Error{shortKind + " subquery must return exactly one column"}
        ENDIF
        IF shouldDefer
            result:Values := List<USUAL>{}
            IF expression:IsIn() .AND. CanOptimizeSubqueries(outerScope) .AND. subqueryResults != NULL .AND. ;
               result:InEvaluator == NULL .AND. HasStableQueryExpressions(subquery)
                result:InEvaluator := TryCreateCorrelatedInEvaluator(expression, outerScope)
            ENDIF
            result:IsPrepared := TRUE
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            RETURN result:InEvaluator == NULL
        ENDIF

        result:IsPrepared := FALSE
        IF TryExecuteSimpleSubqueryInMemory(subquery, SqlInMemorySubqueryKind.ValueList, outerScope, isCorrelated, result)
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            RETURN isCorrelated
        ENDIF

        VAR execution := SqlSubqueryCursorExecution{subquery, outerScope, isCorrelated}
        TRY
            // Correlated names are lexical references resolved via SqlAliasScope
            // without mutating the parsed subquery AST.
            VAR cursorRdd := execution:Execute(result, SqlInMemorySubqueryKind.ValueList)
            IF result:IsPrepared
                RETURN isCorrelated
            ENDIF
            IF cursorRdd == NULL
                THROW Error{shortKind + " subquery did not produce a result cursor"}
            ENDIF
            IF cursorRdd:FieldCount != 1
                THROW Error{shortKind + " subquery must return exactly one column"}
            ENDIF
            VAR values := List<USUAL>{}
            SqlWorkarea.GoTopChecked(cursorRdd)
            DO WHILE !cursorRdd:EoF
                values:Add(SqlValue.FromField(cursorRdd:GetValue(1)))
                SqlWorkarea.SkipChecked(cursorRdd, 1)
            ENDDO
            result:Values := values
            result:IsPrepared := TRUE
        FINALLY
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            execution:Dispose()
        END TRY
        RETURN isCorrelated

    /// Determine whether a SELECT projection may produce NULL. LEFT JOIN's
    /// temporary source copies already mark NULL-extended fields nullable, so
    /// this uses the same metadata path for preserved and optional sides.
    PRIVATE STATIC METHOD InferCorrelatedScalarResultFieldDefinition(query AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope) AS SqlFieldDefinition
        IF query:SelectList:Count != 1
            RETURN NULL
        ENDIF
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL openedTables := List<IRdd>{} AS List<IRdd>
        TRY
            IF !OpenScalarInferenceTables(query, openedTables)
                RETURN NULL
            ENDIF
            VAR branchScope := SqlAliasScope{query:TableAliases, outerScope?:AliasScope}
            VAR merged := InferScalarProjectionFieldDefinition(query:SelectList[0], ;
                branchScope, query:DerivedTables)
            IF merged == NULL .OR. query:UnionBranches == NULL .OR. query:UnionBranches:Count == 0
                RETURN merged
            ENDIF
            FOREACH VAR branch IN query:UnionBranches
                IF branch:SelectList:Count != 1 .OR. !OpenScalarInferenceTables(branch, openedTables)
                    RETURN NULL
                ENDIF
                VAR nextScope := SqlAliasScope{branch:TableAliases, outerScope?:AliasScope}
                VAR nextDef := InferScalarProjectionFieldDefinition(branch:SelectList[0], ;
                    nextScope, branch:DerivedTables)
                IF nextDef == NULL .OR. !TryWidenFieldDefinitions(merged, nextDef, OUT merged)
                    RETURN NULL
                ENDIF
            NEXT
            RETURN merged
        FINALLY
            TRY
                SqlTableFiles.CloseSources(openedTables)
            FINALLY
                areaScope:Restore()
            END TRY
        END TRY

    PRIVATE STATIC METHOD OpenScalarInferenceTables(query AS FoxSelectContext, ;
        openedTables AS IList<IRdd>) AS LOGIC
        IF query == NULL
            RETURN TRUE
        ENDIF
        FOREACH VAR tableName IN query:TableList
            IF query:DerivedTables != NULL .AND. query:DerivedTables:TryGetValue(tableName, OUT VAR derivedQuery)
                IF !OpenScalarInferenceTables(derivedQuery, openedTables)
                    RETURN FALSE
                ENDIF
            ELSEIF !Used(tableName)
                IF !SqlDatabaseAdapter.OpenTable(tableName, TRUE, OUT VAR actual, OUT VAR owned)
                    RETURN FALSE
                ENDIF
                IF owned
                    openedTables:Add(SqlWorkarea.GetRddRequired(actual, "scalar inference"))
                ENDIF
            ENDIF
        NEXT
        RETURN TRUE

END CLASS
END NAMESPACE
