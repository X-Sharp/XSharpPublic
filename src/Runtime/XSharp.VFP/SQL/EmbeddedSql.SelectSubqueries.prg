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
    PRIVATE _sourceWorkAreaScope AS SqlSourceWorkAreaScope
    PRIVATE _addedAliases AS List<STRING>
    PRIVATE _outerNullExtendedTables AS Dictionary<STRING,LOGIC>

    INTERNAL CONSTRUCTOR(query AS FoxSelectContext, outerAliases AS Dictionary<STRING,STRING>, correlated AS LOGIC, ;
        outerNullExtendedTables := NULL AS Dictionary<STRING,LOGIC>)
        SELF:Query := query
        SELF:Alias := SqlTemporaryNames.NewAlias("SQ")
        SELF:_previousTarget := query:TargetCursor
        SELF:_areaScope := SqlWorkAreaScope.Capture()
        SELF:_sourceWorkAreaScope := SqlSourceWorkAreaScope{query}
        SELF:_addedAliases := List<STRING>{}
        query:TargetCursor := SELF:Alias
        IF correlated
            SELF:_sourceWorkAreaScope:OpenDuplicateSources(outerAliases?:Values)
            FOREACH VAR outerAlias IN outerAliases
                IF !query:TableAliases:ContainsKey(outerAlias:Key)
                    query:TableAliases[outerAlias:Key] := outerAlias:Value
                    SELF:_addedAliases:Add(outerAlias:Key)
                ENDIF
            NEXT
            IF outerNullExtendedTables != NULL .AND. outerNullExtendedTables:Count > 0
                VAR inherited := Dictionary<STRING,LOGIC>{StringComparer.OrdinalIgnoreCase}
                FOREACH VAR entry IN outerNullExtendedTables
                    LOCAL shadowed := FALSE AS LOGIC
                    FOREACH VAR innerTable IN query:TableList
                        IF String.Equals((STRING)innerTable, entry:Key, StringComparison.OrdinalIgnoreCase)
                            shadowed := TRUE
                            EXIT
                        ENDIF
                    NEXT
                    IF !shadowed
                        inherited[entry:Key] := entry:Value
                    ENDIF
                NEXT
                IF inherited:Count > 0
                    SELF:_outerNullExtendedTables := inherited
                ENDIF
            ENDIF
        ENDIF
        RETURN

    INTERNAL METHOD Execute(existsOnly := FALSE AS LOGIC) AS VOID
        LOCAL inheritedState := NULL AS SqlOuterJoinRuntimeState
        IF SELF:_outerNullExtendedTables != NULL
            inheritedState := SqlOuterJoinRuntimeState{}
            inheritedState:NullExtendedTables := SELF:_outerNullExtendedTables
        ENDIF
        FoxEmbeddedSQL.ExecuteSelect(SELF:Query, inheritedState, existsOnly)
        RETURN

    INTERNAL METHOD Dispose() AS VOID
        SELF:Query:TargetCursor := SELF:_previousTarget
        FOREACH VAR aliasName IN SELF:_addedAliases
            SELF:Query:TableAliases:Remove(aliasName)
        NEXT
        SELF:_sourceWorkAreaScope?:Dispose()
        SqlTableFiles.CloseAndDeleteCursor(SELF:Alias)
        SELF:_areaScope:Restore()
        RETURN
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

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
               query:TopExpression == NULL .AND. String.IsNullOrEmpty(query:TopCount)

    INTERNAL STATIC METHOD PrepareSubqueryExpression(expression AS SqlExpressionContext, ;
        outerTableAliases := NULL AS Dictionary<STRING,STRING>, ;
        mode := SqlSubqueryPreparationMode.ExecuteImmediately AS SqlSubqueryPreparationMode, ;
        subqueryResults := NULL AS SqlSubqueryResultStore, ;
        outerNullExtendedTables := NULL AS Dictionary<STRING,LOGIC>) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            LOCAL valueNeedsRefresh := PrepareSubqueryExpression(subqueryExpression:ValueExpression, ;
                outerTableAliases, mode, subqueryResults, outerNullExtendedTables) AS LOGIC
            LOCAL subqueryNeedsRefresh := FALSE AS LOGIC
            IF subqueryExpression:IsScalar()
                subqueryNeedsRefresh := PrepareScalarSubquery(subqueryExpression, outerTableAliases, mode, subqueryResults, outerNullExtendedTables)
            ELSEIF subqueryExpression:IsExists()
                subqueryNeedsRefresh := PrepareExistsSubquery(subqueryExpression, outerTableAliases, mode, subqueryResults, outerNullExtendedTables)
            ELSEIF subqueryExpression:IsIn()
                subqueryNeedsRefresh := PrepareValueListSubquery(subqueryExpression, outerTableAliases, mode, subqueryResults, "an IN", "IN", outerNullExtendedTables)
            ELSEIF subqueryExpression:IsQuantified()
                subqueryNeedsRefresh := PrepareValueListSubquery(subqueryExpression, outerTableAliases, mode, subqueryResults, "a quantified", "Quantified", outerNullExtendedTables)
            ENDIF
            RETURN valueNeedsRefresh .OR. subqueryNeedsRefresh
        ENDIF

        LOCAL needsRefresh := FALSE AS LOGIC
        expression:ForEachChild({ child => ;
            needsRefresh := PrepareSubqueryExpression(child, outerTableAliases, mode, subqueryResults, outerNullExtendedTables) .OR. needsRefresh })
        RETURN needsRefresh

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
        subqueryResults AS SqlSubqueryResultStore, ;
        outerNullExtendedTables AS Dictionary<STRING,LOGIC>) AS LOGIC
        VAR scalarQuery := expression:Subquery
        VAR result := GetOrCreateSubqueryResult(expression, subqueryResults)
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. result:ScalarEvaluator != NULL
            IF !result:ScalarEvaluator:IsCardinalitySafe
                result:ScalarEvaluator:CheckCardinality()
            ENDIF
            RETURN FALSE
        ENDIF
        IF ShouldSkipSubqueryPreparation(scalarQuery, result:IsPrepared, outerTableAliases, mode, ;
            "a scalar", OUT VAR scalarCorrelated, OUT VAR shouldDefer)
            RETURN FALSE
        ENDIF
        IF scalarQuery:SelectList:Count != 1
            THROW Error{"Scalar subquery must return exactly one column"}
        ENDIF
        IF shouldDefer
            result:Value := NULL
            IF result:ResultFieldDefinition == NULL
                result:ResultFieldDefinition := InferCorrelatedScalarResultFieldDefinition(scalarQuery)
            ENDIF
            IF CanOptimizeSubqueries() .AND. subqueryResults != NULL
                IF result:ScalarEvaluator == NULL
                    result:ScalarEvaluator := TryCreateCorrelatedScalarEvaluator(scalarQuery, outerTableAliases, outerNullExtendedTables)
                ENDIF
                IF result:ScalarEvaluator == NULL .AND. result:ScalarMemo == NULL
                    VAR deferredMemo := TryCreateCorrelatedScalarMemo(scalarQuery, outerTableAliases, outerNullExtendedTables)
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
        IF useScalarMemo
            memoKeyBuffer := scalarMemo:EvaluateProbeKey(OUT hasNullScalarKey)
            IF hasNullScalarKey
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
            ELSE
                IF scalarMemo:Values:TryGetValue(memoKeyBuffer, OUT VAR memoValue)
                    result:Value := memoValue
                    result:IsPrepared := TRUE
                    SyncLegacySubqueryNode(expression, result, subqueryResults)
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCacheHits)
                    RETURN TRUE
                ENDIF
            ENDIF
        ENDIF

        VAR scalarExecution := SqlSubqueryCursorExecution{scalarQuery, outerTableAliases, scalarCorrelated, outerNullExtendedTables}
        result:IsPrepared := FALSE
        TRY
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ScalarExecutions)
            scalarExecution:Execute()
            VAR scalarAlias := scalarExecution:Alias
            VAR scalarRdd := SqlWorkarea.TryGetRdd(scalarAlias)
            IF scalarRdd == NULL .OR. scalarRdd:FieldCount != 1
                THROW Error{"Scalar subquery must return exactly one column"}
            ENDIF
            SqlWorkarea.SelectAreaFast(scalarRdd:Area)
            result:ResultFieldDefinition := DbStruct()[1]
            scalarRdd:GoTop()
            result:Value := NULL
            IF !scalarRdd:EoF
                result:Value := USUAL{scalarRdd:GetValue(1)}
                scalarRdd:Skip(1)
                IF !scalarRdd:EoF
                    THROW Error{"Scalar subquery returned more than one record"}
                ENDIF
            ENDIF
            result:IsPrepared := TRUE
            IF useScalarMemo .AND. !hasNullScalarKey
                scalarMemo:StoreValue(memoKeyBuffer, result:Value)
            ENDIF
        FINALLY
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            scalarExecution:Dispose()
        END TRY
        RETURN scalarCorrelated

    PRIVATE STATIC METHOD PrepareExistsSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>, mode AS SqlSubqueryPreparationMode, ;
        subqueryResults AS SqlSubqueryResultStore, ;
        outerNullExtendedTables AS Dictionary<STRING,LOGIC>) AS LOGIC
        VAR existsQuery := expression:Subquery
        VAR existsAggregates := List<SqlAggregateExpressionContext>{}
        FOREACH VAR selectedExpression IN existsQuery:SelectList
            CollectAggregates(selectedExpression, existsAggregates)
        NEXT
        IF existsAggregates:Count > 0
            THROW Error{"Aggregate expressions in EXISTS subqueries are not supported"}
        ENDIF

        VAR result := GetOrCreateSubqueryResult(expression, subqueryResults)
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. result:ExistsEvaluator != NULL
            RETURN FALSE
        ENDIF
        IF ShouldSkipSubqueryPreparation(existsQuery, result:IsPrepared, outerTableAliases, mode, ;
            "an EXISTS", OUT VAR existsCorrelated, OUT VAR shouldDefer)
            RETURN FALSE
        ENDIF
        IF shouldDefer
            result:HasRows := FALSE
            IF CanOptimizeSubqueries() .AND. subqueryResults != NULL .AND. result:ExistsEvaluator == NULL
                result:ExistsEvaluator := TryCreateCorrelatedExistsEvaluator(existsQuery, outerTableAliases, outerNullExtendedTables)
            ENDIF
            result:IsPrepared := TRUE
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            RETURN result:ExistsEvaluator == NULL
        ENDIF

        result:IsPrepared := FALSE
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ExistsExecutions)
        IF TryEvaluateSimpleExistsInMemory(existsQuery, outerTableAliases, existsCorrelated, ;
            outerNullExtendedTables, OUT VAR inMemoryHasRows)
            result:HasRows := inMemoryHasRows
            result:IsPrepared := TRUE
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            RETURN existsCorrelated
        ENDIF

        VAR existsExecution := SqlSubqueryCursorExecution{existsQuery, outerTableAliases, existsCorrelated, outerNullExtendedTables}
        TRY
            existsExecution:Execute(IsSimpleExistsQuery(existsQuery))
            VAR existsAlias := existsExecution:Alias
            VAR existsRdd := SqlWorkarea.TryGetRdd(existsAlias)
            IF existsRdd == NULL
                THROW Error{"EXISTS subquery did not produce a result cursor"}
            ENDIF
            existsRdd:GoTop()
            result:HasRows := !existsRdd:EoF
            result:IsPrepared := TRUE
        FINALLY
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            existsExecution:Dispose()
        END TRY
        RETURN existsCorrelated

    PRIVATE STATIC METHOD PrepareValueListSubquery(expression AS SqlSubqueryExpressionContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>, mode AS SqlSubqueryPreparationMode, ;
        subqueryResults AS SqlSubqueryResultStore, articleAndKind AS STRING, shortKind AS STRING, ;
        outerNullExtendedTables AS Dictionary<STRING,LOGIC>) AS LOGIC
        VAR subquery := expression:Subquery
        VAR result := GetOrCreateSubqueryResult(expression, subqueryResults)
        IF mode == SqlSubqueryPreparationMode.RefreshCorrelated .AND. result:InEvaluator != NULL
            RETURN FALSE
        ENDIF
        IF ShouldSkipSubqueryPreparation(subquery, result:IsPrepared, outerTableAliases, mode, ;
            articleAndKind, OUT VAR isCorrelated, OUT VAR shouldDefer)
            RETURN FALSE
        ENDIF
        IF subquery:SelectList:Count != 1
            THROW Error{shortKind + " subquery must return exactly one column"}
        ENDIF
        IF shouldDefer
            result:Values := List<USUAL>{}
            IF expression:IsIn() .AND. CanOptimizeSubqueries() .AND. subqueryResults != NULL .AND. result:InEvaluator == NULL
                result:InEvaluator := TryCreateCorrelatedInEvaluator(expression, outerTableAliases, outerNullExtendedTables)
            ENDIF
            result:IsPrepared := TRUE
            SyncLegacySubqueryNode(expression, result, subqueryResults)
            RETURN result:InEvaluator == NULL
        ENDIF

        VAR execution := SqlSubqueryCursorExecution{subquery, outerTableAliases, isCorrelated, outerNullExtendedTables}
        result:IsPrepared := FALSE
        TRY
            // Correlated names are lexical references, not additional FROM
            // sources. Add their parent mappings only while executing this SELECT.
            execution:Execute()
            VAR alias := execution:Alias
            VAR cursorRdd := SqlWorkarea.TryGetRdd(alias)
            IF cursorRdd == NULL
                THROW Error{shortKind + " subquery did not produce a result cursor"}
            ENDIF
            IF cursorRdd:FieldCount != 1
                THROW Error{shortKind + " subquery must return exactly one column"}
            ENDIF
            VAR values := List<USUAL>{}
            cursorRdd:GoTop()
            DO WHILE !cursorRdd:EoF
                values:Add(USUAL{cursorRdd:GetValue(1)})
                cursorRdd:Skip(1)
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
                VAR rdd := SqlWorkarea.TryGetRdd(tableName)
                IF rdd != NULL
                    RuntimeState.Workareas:CloseArea(rdd:Area)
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
            IF query:DerivedTables != NULL .AND. query:DerivedTables:TryGetValue(tableName, OUT VAR derivedQuery)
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
