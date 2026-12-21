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

    PRIVATE STATIC METHOD DeferCorrelatedSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope, result AS SqlSubqueryResult, subqueryResults AS SqlSubqueryResultStore) AS LOGIC
        IF subqueryResults != NULL
            PrepareCorrelatedEvaluator(expression, outerScope, result)
        ENDIF
        result:IsPrepared := TRUE
        SyncLegacySubqueryNode(expression, result, subqueryResults)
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
        RETURN failure IS ArithmeticException .OR. failure IS FormatException .OR. failure IS InvalidCastException .OR. ;
            (failure IS Error VAR err .AND. !SqlIndexHelper.IsFatalOrStorageException(err) .AND. ;
             (err:SubCode == 2159u .OR. err:Gencode == Gencode.EG_NUMOVERFLOW .OR. err:Gencode == Gencode.EG_ZERODIV))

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
            THROW Error{"Scalar subquery must return exactly one column"}
        ENDIF
        IF shouldDefer
            result:Value := NULL
            IF result:ResultFieldDefinition == NULL
                result:ResultFieldDefinition := InferCorrelatedScalarResultFieldDefinition(scalarQuery, outerScope)
            ENDIF
            RETURN DeferCorrelatedSubquery(expression, outerScope, result, subqueryResults)
        ENDIF

        // A miss already captured the key to store after successful execution.
        IF scalarMemo != NULL .AND. !probeFirst .AND. scalarMemo:TryGetValue(OUT memoKeyBuffer, OUT VAR memoValue)
            result:Value := memoValue
            result:IsPrepared := TRUE
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            RETURN TRUE
        ENDIF

        result:IsPrepared := FALSE
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ScalarExecutions)
        IF TryExecuteSimpleSubqueryInMemory(scalarQuery, SqlInMemorySubqueryKind.Scalar, outerScope, scalarCorrelated, result)
            scalarMemo?:StoreValue(memoKeyBuffer, result:Value)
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
            scalarMemo?:StoreValue(memoKeyBuffer, result:Value)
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
            RETURN DeferCorrelatedSubquery(expression, outerScope, result, subqueryResults)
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
            RETURN DeferCorrelatedSubquery(expression, outerScope, result, subqueryResults)
        ENDIF

        result:IsPrepared := FALSE
        result:StaticValues := !isCorrelated .AND. subqueryResults?:StableSelect == TRUE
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
