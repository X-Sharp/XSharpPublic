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

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD HasUngroupedInnerColumnOutsideAggregate(expression AS SqlExpressionContext, ;
        innerAliases AS IDictionary<STRING,STRING>, innerTable AS STRING, innerRdd AS IRdd, ;
        insideAggregate := FALSE AS LOGIC) AS LOGIC
        IF expression == NULL .OR. insideAggregate
            RETURN FALSE
        ENDIF
        IF expression IS SqlAggregateExpressionContext
            RETURN FALSE
        ENDIF
        IF expression IS SqlNameExpressionContext VAR field .AND. !field:IsMemoryVariable(innerAliases)
            IF !String.IsNullOrEmpty(field:Table)
                IF innerAliases != NULL .AND. innerAliases:TryGetValue(field:Table, OUT VAR resolved) .AND. ;
                   String.Equals(resolved, innerTable, StringComparison.OrdinalIgnoreCase)
                    RETURN TRUE
                ENDIF
                RETURN FALSE
            ENDIF
            RETURN innerRdd != NULL .AND. innerRdd:FieldIndex(field:Name) > 0
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => ;
            found := found .OR. HasUngroupedInnerColumnOutsideAggregate(child, innerAliases, innerTable, innerRdd, FALSE) })
        RETURN found

    INTERNAL STATIC METHOD IsSimpleInMemorySubquery(query AS FoxSelectContext, kind AS SqlInMemorySubqueryKind, ;
        ignoreUnionBranches := FALSE AS LOGIC) AS LOGIC
        IF !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .OR. query == NULL .OR. ;
           query:TableList:Count != 1 .OR. query:Joins:Count != 0 .OR. !SqlQueryFacts.HasSimpleSubqueryOutput(query, ignoreUnionBranches)
            RETURN FALSE
        ENDIF
        VAR rawInnerTable := (STRING)query:TableList[0]
        IF !Used(rawInnerTable)
            RETURN FALSE
        ENDIF
        IF SqlExpressionAnalysis.Analyze(query:WhereClause):ContainsSubquery
            RETURN FALSE
        ENDIF
        IF kind == SqlInMemorySubqueryKind.Exists
            RETURN !SqlQueryFacts.HasNestedProjection(query)
        ENDIF
        IF query:SelectList:Count != 1
            RETURN FALSE
        ENDIF
        VAR projExpr := query:SelectList[0]
        RETURN projExpr != NULL .AND. !(projExpr IS SqlWildcardExpressionContext) .AND. ;
               !SqlExpressionAnalysis.Analyze(projExpr):ContainsSubquery

    PRIVATE STATIC METHOD TryBuildInMemorySubqueryPlan(query AS FoxSelectContext, kind AS SqlInMemorySubqueryKind, ;
        aliasScope AS SqlAliasScope, innerTable AS STRING, innerRdd AS IRdd, ;
        inheritedNulls AS Dictionary<STRING,LOGIC>, ;
        plan OUT SqlInMemorySubqueryPlan, owner AS SqlCorrelationScope, volatileOwner := FALSE AS LOGIC) AS LOGIC
        plan := NULL
        IF kind == SqlInMemorySubqueryKind.Exists
            IF query:IsDistinct .AND. !CanSkipMaterializedExistsProjection(query)
                RETURN FALSE
            ENDIF
            ValidateExistsProjection(query, aliasScope)
            IF aliasScope:Parent == NULL
                FOREACH VAR item IN query:SelectList
                    SqlProjectionValidation.ValidateProjectionType(item, aliasScope, query)
                NEXT
            ENDIF
        ENDIF

        // A projection can change which records qualify on the next scan.
        VAR stable := !volatileOwner .AND. SqlExpressionSafety.HasStableQueryExpressions(query, SqlReuseScope.Correlated, ;
            kind == SqlInMemorySubqueryKind.Exists)
        VAR evalContext := SqlExpressionEvaluationContext{aliasScope, NULL, NULL, inheritedNulls, TRUE}
        IF stable .AND. CanBindSubqueryFields(owner, query)
            evalContext:DirectFieldScope := aliasScope
        ENDIF
        LOCAL valuePlan := NULL AS SqlExpressionPlan
        LOCAL aggContext := NULL AS SqlAggregateExecution
        LOCAL groupScope := NULL AS SqlGroupEvaluationScope
        VAR binding := SqlProjectionBinding{}

        IF kind != SqlInMemorySubqueryKind.Exists
            VAR projExpr := query:SelectList[0]
            // Only execute callbacks after committing to a result path.
            VAR membership := kind == SqlInMemorySubqueryKind.ValueList
            VAR inference := SqlFunctionInference{aliasScope, query:DerivedTables, NULL, NULL, !membership .AND. aliasScope:Parent != NULL}
            IF SqlDialectEvaluator.Current:ProjectionSamples(projExpr, inference) != NULL
                RETURN FALSE
            ENDIF
            VAR projectionContext := evalContext
            VAR aggregates := List<SqlAggregateExpressionContext>{}
            CollectAggregates(projExpr, aggregates)
            IF aggregates:Count > 0 .AND. (membership .OR. ;
               HasUngroupedInnerColumnOutsideAggregate(projExpr, aliasScope, innerTable, innerRdd))
                RETURN FALSE
            ENDIF
            // A scalar UNION collects projected values before deciding cardinality.
            // A result field cached by the outer query cannot replace the binding.
            binding := BindProjection(projExpr, NULL, inference, kind != SqlInMemorySubqueryKind.ScalarBranch, membership)
            IF !membership
                IF binding:Column == NULL
                    RETURN FALSE
                ENDIF
                IF aggregates:Count > 0
                    aggContext := PrepareSelectAggregation(query, evalContext, FALSE)
                    groupScope := SqlGroupEvaluationScope{query, aggContext}
                    projectionContext := SqlExpressionEvaluationContext{aliasScope, NULL, groupScope, inheritedNulls, TRUE}
                ENDIF
            ENDIF
            IF !CanBypassSubqueryStorage(projExpr, binding:Column, aliasScope) .OR. ;
               !SqlExpressionExecutor.TryCompileValue(projExpr, projectionContext, OUT valuePlan)
                RETURN FALSE
            ENDIF
            valuePlan:ValidateProjection()
        ENDIF

        LOCAL wherePlan := NULL AS SqlExpressionPlan
        LOCAL innerBitmap := NULL AS RecordBitmap
        IF query:WhereClause != NULL
            TRY
                wherePlan := SqlExpressionExecutor.CompilePredicate(query:WhereClause, evalContext)
            CATCH failure AS Exception
                IF kind == SqlInMemorySubqueryKind.Exists .OR. SqlErrors.IsFatalOrStorageException(failure)
                    THROW
                ENDIF
                RETURN FALSE
            END TRY
            IF stable .AND. aggContext?:Direct:MinMaxField != NULL .AND. !aggContext:Direct:HasCount
                aggContext:DirectAccess:IndexRange := SqlOrderedAccess.TrySelectRange(query, aliasScope, wherePlan, innerRdd, ;
                    aggContext:Direct:MinMaxField, TRUE, OUT aggContext:OrderedProbe)
                IF aggContext:OrderedProbe?:IsTrial == TRUE
                    aggContext:ProbeAliases := aliasScope
                ENDIF
            ENDIF
            LOCAL recordCount := (LONG)innerRdd:RecCount AS LONG
            IF stable .AND. recordCount > 0 .AND. RuntimeState.Optimize .AND. ;
               aggContext?:DirectAccess:IndexRange == NULL .AND. aggContext?:ProbeAliases == NULL
                VAR candidate := SqlExpressionSafety.CandidatePredicate(query:WhereClause, aliasScope, NULL, TRUE)
                VAR selection := SqlSelectBitmap.Prepare(query, candidate, aliasScope, innerTable, innerRdd, wherePlan, ;
                    IIF(aggContext == NULL, SqlDirectAggregatePlan{}, aggContext:Direct), aggContext?:OrderedProbe)
                IF selection:Kind == SqlSelectBitmapKind.DirectCount
                    aggContext:DirectAccess := selection:Aggregate
                ENDIF
                wherePlan := selection:Residual
                IF selection:IsExact .AND. aggContext != NULL
                    aggContext:DirectAccess:ExactBitmap := selection:Bitmap
                ENDIF
                IF selection:Bitmap != NULL .AND. !selection:Bitmap:IsAllMatch()
                    innerBitmap := selection:Bitmap
                ENDIF
            ENDIF
        ENDIF

        plan := SqlInMemorySubqueryPlan{} { ;
            InnerTable := innerTable, ;
            BoundSource := IIF(evalContext:DirectFieldScope != NULL, innerRdd, NULL), ;
            WherePlan := wherePlan, ;
            ValuePlan := valuePlan, ;
            AggregationContext := aggContext, ;
            GroupScope := groupScope, ;
            Binding := binding, ;
            IsDistinct := query:IsDistinct, ;
            CanStopEarly := (kind == SqlInMemorySubqueryKind.Exists .OR. ;
                (kind == SqlInMemorySubqueryKind.Scalar .AND. aggContext == NULL .AND. ;
                 SqlExpressionSafety.SafeOperandType(query:SelectList[0], aliasScope) != NULL)) .AND. ;
                SqlExpressionSafety.IsSafeEarlyExitPredicate(query:WhereClause, aliasScope), ;
            InnerBitmap := innerBitmap }
        RETURN TRUE

    // Only the parent owns a reusable snapshot. Duplicate source cursors have a
    // different lifetime and cannot be retained across correlated executions.
    INTERNAL STATIC METHOD TemporaryCorrelation(query AS FoxSelectContext, owner AS SqlCorrelationScope, ;
        aliases AS SqlAliasScope) AS ISqlCandidateLookup
        IF !SqlTemporaryIndexStore.Enabled .OR. owner == NULL .OR. query:WhereClause == NULL .OR. ;
           query:TableList:Count != 1 .OR. query:DerivedTables:Count != 0 .OR. !CanBindSubqueryFields(owner, query)
            RETURN NULL
        ENDIF
        VAR outer := owner:CollectAllTableNames()
        IF outer:Count != 1 .OR. SqlSourceBinding.ContainsName(outer, query:TableList[0])
            RETURN NULL
        ENDIF
        VAR parent := SqlWorkarea.TryGetRdd(outer[0])
        IF !SqlCorrelationBinding.StableCorrelationSources(parent, SqlWorkarea.TryGetRdd(query:TableList[0]))
            RETURN NULL
        ENDIF
        RETURN SqlTemporaryBinding.Records(owner, query, query:WhereClause, outer, query:TableList, (LONG)parent:RecCount, ;
            NULL, NULL, aliases)

    INTERNAL STATIC METHOD TryExecuteSimpleSubqueryInMemory(query AS FoxSelectContext, kind AS SqlInMemorySubqueryKind, ;
        outerScope AS SqlCorrelationScope, correlated AS LOGIC, result AS SqlSubqueryResult, ;
        ignoreUnionBranches := FALSE AS LOGIC) AS LOGIC
        IF result:Strategy:InMemoryPlanUnavailable .OR. !IsSimpleInMemorySubquery(query, kind, ignoreUnionBranches)
            RETURN FALSE
        ENDIF

        VAR rawInnerTable := (STRING)query:TableList[0]
        VAR reserved := IIF(correlated .AND. outerScope != NULL, outerScope:CollectAllTableNames(), NULL)
        IF reserved == NULL .OR. !SqlSourceBinding.ContainsName(reserved, rawInnerTable)
            VAR cachedPlan := result:Strategy:InMemoryPlan
            IF cachedPlan == NULL
                IF !SqlWorkAreaScope.TryEnter(rawInnerTable, OUT VAR buildAreaScope, OUT VAR buildRdd)
                    RETURN FALSE
                ENDIF
                TRY
                    VAR aliasScope := SqlAliasScope{query:TableAliases, IIF(correlated, outerScope?:AliasScope, NULL)}
                    LOCAL liveNulls := IIF(correlated, outerScope?:NullExtendedTables, NULL) AS Dictionary<STRING,LOGIC>
                    IF !TryBuildInMemorySubqueryPlan(query, kind, aliasScope, rawInnerTable, buildRdd, ;
                        liveNulls, OUT cachedPlan, outerScope, ;
                        correlated .AND. outerScope?:HasVolatileExpressions == TRUE)
                        result:Strategy:InMemoryPlanUnavailable := TRUE
                        RETURN FALSE
                    ENDIF
                    IF correlated .AND. cachedPlan:BoundSource != NULL .AND. cachedPlan:InnerBitmap == NULL .AND. ;
                       cachedPlan:AggregationContext?:DirectAccess:IndexRange == NULL .AND. cachedPlan:AggregationContext?:ProbeAliases == NULL
                        cachedPlan:Lookup := TemporaryCorrelation(query, outerScope, aliasScope)
                    ENDIF
                    result:Strategy:InMemoryPlan := cachedPlan
                FINALLY
                    buildAreaScope:Restore()
                END TRY
            ENDIF
            RETURN RunInMemorySubqueryScan(cachedPlan, kind, result)
        ENDIF

        VAR sourceWorkAreaScope := SqlSourceWorkAreaScope{query}
        TRY
            sourceWorkAreaScope:OpenDuplicateSources(reserved, !outerScope:IsDml)
            VAR inheritedNulls := outerScope:BuildInheritedNullExtendedTables(query:TableList)
            VAR innerTable := (STRING)query:TableList[0]
            VAR aliasScope := SqlAliasScope{query:TableAliases, outerScope:AliasScope}
            IF !SqlSubqueryPosition.TryEnter(innerTable, OUT VAR position, OUT VAR innerRdd)
                RETURN FALSE
            ENDIF
            TRY
                IF !TryBuildInMemorySubqueryPlan(query, kind, aliasScope, innerTable, innerRdd, ;
                    inheritedNulls, OUT VAR ephemeralPlan, outerScope)
                    RETURN FALSE
                ENDIF
                RETURN RunInMemorySubqueryScanCore(ephemeralPlan, innerRdd, kind, result)
            FINALLY
                position:Restore()
            END TRY
        FINALLY
            sourceWorkAreaScope:Dispose()
        END TRY

    PRIVATE STATIC METHOD RunInMemorySubqueryScan(plan AS SqlInMemorySubqueryPlan, kind AS SqlInMemorySubqueryKind, ;
        result AS SqlSubqueryResult) AS LOGIC
        IF !SqlSubqueryPosition.TryEnter(plan:InnerTable, OUT VAR position, OUT VAR innerRdd)
            RETURN FALSE
        ENDIF
        TRY
            IF plan:BoundSource != NULL .AND. !Object.ReferenceEquals(plan:BoundSource, innerRdd)
                result:Strategy:InMemoryPlan := NULL
                RETURN FALSE
            ENDIF
            RETURN RunInMemorySubqueryScanCore(plan, innerRdd, kind, result)
        FINALLY
            position:Restore()
        END TRY

    PRIVATE STATIC METHOD RunInMemorySubqueryScanCore(plan AS SqlInMemorySubqueryPlan, innerRdd AS IRdd, ;
        kind AS SqlInMemorySubqueryKind, result AS SqlSubqueryResult) AS LOGIC
        LOCAL recordCount := (LONG)innerRdd:RecCount AS LONG

        LOCAL aggGroup := NULL AS SqlAggregateGroup
        IF kind == SqlInMemorySubqueryKind.Scalar .AND. plan:AggregationContext != NULL
            aggGroup := SqlAggregateGroup{USUAL[]{0}, plan:AggregationContext:Plan:Aggregates, ;
                plan:AggregationContext:Plan:CurrencyAggregates, 0}
        ENDIF

        LOCAL matches := 0 AS INT
        LOCAL scalarValue := SqlValue.NullValue AS USUAL
        LOCAL values := NULL AS SqlScalarRows
        LOCAL distinctValues := NULL AS SqlDistinctValues
        IF kind == SqlInMemorySubqueryKind.ValueList .OR. kind == SqlInMemorySubqueryKind.ScalarBranch
            values := SqlScalarRows{}
            IF plan:IsDistinct
                distinctValues := SqlDistinctValues{SqlEqualityValueComparer.Instance}
            ENDIF
        ENDIF

        USING VAR keys := distinctValues
        VAR direct := FALSE
        IF aggGroup != NULL
            VAR context := plan:AggregationContext
            VAR query := plan:GroupScope:SelectContext
            VAR aliases := context:ProbeAliases
            IF aliases == NULL
                direct := TryReadDirectAggregate(query, context, aggGroup)
            ELSE
                direct := TryReadIndexMinMax(context, aggGroup, context:OrderedProbe)
                IF !direct
                    VAR selection := SqlSelectBitmap.Prepare(query, query:WhereClause, aliases, plan:InnerTable, innerRdd, ;
                        plan:WherePlan, context:Direct, context:OrderedProbe)
                    IF selection:Kind == SqlSelectBitmapKind.DirectCount
                        context:DirectAccess := selection:Aggregate
                    ENDIF
                    plan:WherePlan := selection:Residual
                    plan:InnerBitmap := selection:Bitmap
                    IF selection:IsExact
                        context:DirectAccess:ExactBitmap := plan:InnerBitmap
                        direct := TryReadDirectAggregate(query, context, aggGroup)
                    ENDIF
                ENDIF
            ENDIF
        ENDIF
        VAR bitmap := plan:InnerBitmap
        VAR firstMatch := IIF(bitmap != NULL, bitmap:NextMatch(1), 0)
        IF !direct .AND. recordCount > 0 .AND. (bitmap == NULL .OR. firstMatch > 0)
            LOCAL respectDeleted := SetDeleted() AS LOGIC
            LOCAL useDirectBitmap := bitmap != NULL .AND. SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd) AS LOGIC
            VAR predicate := plan:WherePlan

            VAR candidates := SqlCandidates.Probe(plan:Lookup)
            IF useDirectBitmap .OR. candidates != NULL
                VAR pos := 0
                VAR nextRec := IIF(candidates == NULL, firstMatch, IIF(candidates:Count > 0, candidates[0], 0))
                DO WHILE nextRec > 0
                    IF SqlWorkarea.PositionVisibleRecord(innerRdd, nextRec, respectDeleted) .AND. ;
                       (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                        IF AccumulateInMemorySubqueryRow(plan, kind, aggGroup, REF matches, ;
                            REF scalarValue, values, distinctValues)
                            EXIT
                        ENDIF
                    ENDIF
                    IF candidates != NULL
                        pos++
                        nextRec := IIF(pos < candidates:Count, candidates[pos], 0)
                    ELSE
                        nextRec := bitmap:NextMatch(nextRec + 1)
                    ENDIF
                ENDDO
            ELSE
                SqlWorkarea.GoTopChecked(innerRdd)
                DO WHILE !innerRdd:EoF
                    LOCAL currentRec := (LONG)innerRdd:RecNo AS LONG
                    IF (bitmap == NULL .OR. bitmap:GetMatchState(currentRec) == RecordBitmap.RecordMatchState.Match) .AND. ;
                       (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                        IF AccumulateInMemorySubqueryRow(plan, kind, aggGroup, REF matches, ;
                            REF scalarValue, values, distinctValues)
                            EXIT
                        ENDIF
                    ENDIF
                    SqlWorkarea.SkipChecked(innerRdd, 1)
                ENDDO
            ENDIF
        ENDIF

        SWITCH kind
        CASE SqlInMemorySubqueryKind.Exists
            result:HasRows := matches != 0
        CASE SqlInMemorySubqueryKind.Scalar
            IF plan:AggregationContext != NULL
                plan:GroupScope:CurrentGroup := aggGroup
                result:Value := SqlSubqueryCollector.Normalize(plan:Binding:Project(plan:ValuePlan:Value()))
            ELSE
                // The ordinary cursor reports cardinality after all row expressions have run.
                IF matches > 1
                    THROW SqlErrors.MultipleScalarRows()
                ENDIF
                result:Value := scalarValue
            ENDIF
            IF result:ResultFieldDefinition == NULL
                result:ResultFieldDefinition := plan:Binding:Column
            ENDIF
        CASE SqlInMemorySubqueryKind.ValueList
        CASE SqlInMemorySubqueryKind.ScalarBranch
            result:MembershipType := plan:Binding:MembershipType
            result:Values := values
        END SWITCH
        SqlOptimizationDiagnostics.RecordSubquery(kind, FALSE)
        result:Execution:IsPrepared := TRUE
        RETURN TRUE

    PRIVATE STATIC METHOD AccumulateInMemorySubqueryRow(plan AS SqlInMemorySubqueryPlan, ;
        kind AS SqlInMemorySubqueryKind, aggGroup AS SqlAggregateGroup, matches REF INT, ;
        scalarValue REF USUAL, values AS SqlScalarRows, distinctValues AS SqlDistinctValues) AS LOGIC
        SWITCH kind
        CASE SqlInMemorySubqueryKind.Exists
            matches := 1
            RETURN plan:CanStopEarly
        CASE SqlInMemorySubqueryKind.Scalar
            IF aggGroup != NULL
                aggGroup:AddRow(plan:AggregationContext)
                RETURN FALSE
            ENDIF
            VAR val := SqlSubqueryCollector.Normalize(plan:Binding:Project(plan:ValuePlan:Value()))
            IF matches == 0
                matches := 1
                scalarValue := val
            ELSEIF !plan:IsDistinct .OR. !SqlEqualityValueComparer.Instance:Equals(scalarValue, val)
                matches := 2
                RETURN plan:CanStopEarly
            ENDIF
            RETURN FALSE
        CASE SqlInMemorySubqueryKind.ValueList
        CASE SqlInMemorySubqueryKind.ScalarBranch
            VAR val := SqlSubqueryCollector.Normalize(plan:Binding:Project(plan:ValuePlan:Value()))
            IF distinctValues == NULL .OR. distinctValues:Add(val)
                values:Add(val)
            ENDIF
            RETURN FALSE
        END SWITCH
        RETURN FALSE

END CLASS
END NAMESPACE
