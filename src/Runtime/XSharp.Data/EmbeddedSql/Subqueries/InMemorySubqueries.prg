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
    PRIVATE STATIC METHOD NormalizeInMemorySubqueryValue(value AS USUAL) AS USUAL
        RETURN IIF(IsNil(value) .OR. value:IsNull, SqlValue.NullValue, value)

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

    PRIVATE STATIC METHOD IsSimpleInMemorySubquery(query AS FoxSelectContext, kind AS SqlInMemorySubqueryKind, ;
        ignoreUnionBranches := FALSE AS LOGIC) AS LOGIC
        IF !SqlOptimizationsEnabled() .OR. query == NULL .OR. ;
           query:TableList:Count != 1 .OR. query:DerivedTables:Count != 0 .OR. ;
           query:Joins:Count != 0 .OR. query:GroupByItems:Count != 0 .OR. query:HavingClause != NULL .OR. ;
           query:OrderByClause:Count != 0 .OR. (!ignoreUnionBranches .AND. query:UnionBranches:Count != 0) .OR. ;
           query:TopExpression != NULL .OR. !String.IsNullOrEmpty(query:TopCount)
            RETURN FALSE
        ENDIF
        VAR rawInnerTable := (STRING)query:TableList[0]
        IF !Used(rawInnerTable)
            RETURN FALSE
        ENDIF
        IF query:WhereClause != NULL .AND. ContainsInSubqueryExpression(query:WhereClause)
            RETURN FALSE
        ENDIF
        IF kind == SqlInMemorySubqueryKind.Exists
            RETURN !query:SelectList:Any({ item => ContainsInSubqueryExpression(item) })
        ENDIF
        IF query:SelectList:Count != 1
            RETURN FALSE
        ENDIF
        VAR projExpr := query:SelectList[0]
        RETURN projExpr != NULL .AND. !(projExpr IS SqlWildcardExpressionContext) .AND. ;
               !ContainsInSubqueryExpression(projExpr)

    PRIVATE STATIC METHOD TryBuildInMemorySubqueryPlan(query AS FoxSelectContext, kind AS SqlInMemorySubqueryKind, ;
        aliasScope AS SqlAliasScope, innerTable AS STRING, innerRdd AS IRdd, ;
        inheritedNulls AS Dictionary<STRING,LOGIC>, existingFieldDef AS SqlFieldDefinition, ;
        plan OUT SqlInMemorySubqueryPlan, owner AS SqlCorrelationScope, volatileOwner := FALSE AS LOGIC) AS LOGIC
        plan := NULL
        IF kind == SqlInMemorySubqueryKind.Exists
            IF query:IsDistinct .AND. !CanSkipMaterializedExistsProjection(query)
                RETURN FALSE
            ENDIF
            ValidateExistsProjection(query, aliasScope)
        ENDIF

        // A projection can change which records qualify on the next scan.
        VAR stable := !volatileOwner .AND. HasStableQueryExpressions(query, SqlReuseScope.Correlated, ;
            kind == SqlInMemorySubqueryKind.Exists)
        VAR evalContext := SqlExpressionEvaluationContext{aliasScope, NULL, NULL, NULL, inheritedNulls, TRUE}
        IF stable .AND. CanBindSubqueryFields(owner, query)
            evalContext:DirectFieldScope := aliasScope
        ENDIF
        LOCAL valuePlan := NULL AS SqlExpressionPlan
        LOCAL aggContext := NULL AS SqlSelectAggregationContext
        LOCAL groupScope := NULL AS SqlGroupEvaluationScope
        LOCAL inferredFieldDef := existingFieldDef AS SqlFieldDefinition

        IF kind != SqlInMemorySubqueryKind.Exists
            VAR projExpr := query:SelectList[0]
            VAR aggregates := List<SqlAggregateExpressionContext>{}
            CollectAggregates(projExpr, aggregates)
            IF kind == SqlInMemorySubqueryKind.ValueList
                IF aggregates:Count > 0
                    RETURN FALSE
                ENDIF
                TRY
                    valuePlan := SqlExpressionExecutor.CompileValue(projExpr, evalContext)
                CATCH failure AS Exception
                    IF SqlIndexHelper.IsFatalOrStorageException(failure)
                        THROW
                    ENDIF
                    RETURN FALSE
                END TRY
            ELSE
                IF aggregates:Count > 0 .AND. ;
                   HasUngroupedInnerColumnOutsideAggregate(projExpr, query:TableAliases, innerTable, innerRdd)
                    RETURN FALSE
                ENDIF
                IF inferredFieldDef == NULL
                    inferredFieldDef := InferScalarProjectionFieldDefinition(projExpr, aliasScope, query:DerivedTables)
                ENDIF
                IF inferredFieldDef == NULL
                    RETURN FALSE
                ENDIF
                IF aggregates:Count > 0
                    aggContext := PrepareSelectAggregation(query, evalContext, FALSE)
                    groupScope := SqlGroupEvaluationScope{query, aggContext}
                    VAR groupEvalContext := SqlExpressionEvaluationContext{aliasScope, NULL, NULL, groupScope, inheritedNulls, TRUE}
                    TRY
                        valuePlan := SqlExpressionExecutor.CompileValue(projExpr, groupEvalContext)
                    CATCH failure AS Exception
                        IF SqlIndexHelper.IsFatalOrStorageException(failure)
                            THROW
                        ENDIF
                        RETURN FALSE
                    END TRY
                ELSE
                    TRY
                        valuePlan := SqlExpressionExecutor.CompileValue(projExpr, evalContext)
                    CATCH failure AS Exception
                        IF SqlIndexHelper.IsFatalOrStorageException(failure)
                            THROW
                        ENDIF
                        RETURN FALSE
                    END TRY
                ENDIF
            ENDIF
            IF valuePlan == NULL
                RETURN FALSE
            ENDIF
        ENDIF

        LOCAL wherePlan := NULL AS SqlExpressionPlan
        LOCAL innerBitmap := NULL AS RecordBitmap
        IF query:WhereClause != NULL
            TRY
                wherePlan := SqlExpressionExecutor.CompilePredicate(query:WhereClause, evalContext)
            CATCH failure AS Exception
                IF kind == SqlInMemorySubqueryKind.Exists .OR. SqlIndexHelper.IsFatalOrStorageException(failure)
                    THROW
                ENDIF
                RETURN FALSE
            END TRY
            IF stable .AND. aggContext?:MinMaxField != NULL .AND. !aggContext:HasCount
                aggContext:IndexRange := TrySelectRange(query, aliasScope, wherePlan, innerRdd, ;
                    aggContext:MinMaxField, TRUE, OUT aggContext:OrderedProbe)
                IF aggContext:OrderedProbe?:IsTrial == TRUE
                    aggContext:ProbeAliases := aliasScope
                ENDIF
            ENDIF
            LOCAL recordCount := (LONG)innerRdd:RecCount AS LONG
            IF stable .AND. recordCount > 0 .AND. RuntimeState.Optimize .AND. ;
               aggContext?:IndexRange == NULL .AND. aggContext?:ProbeAliases == NULL
                VAR candidate := CandidatePredicate(query:WhereClause, aliasScope, NULL, TRUE)
                VAR selection := SelectBitmap(query, candidate, aliasScope, innerTable, innerRdd, wherePlan, ;
                    aggContext, aggContext?:OrderedProbe)
                wherePlan := selection:Residual
                IF selection:IsExact .AND. aggContext != NULL
                    aggContext:ExactBitmap := selection:Bitmap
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
            InferredFieldDefinition := inferredFieldDef, ;
            IsDistinct := query:IsDistinct, ;
            CanStopEarly := (kind == SqlInMemorySubqueryKind.Exists .OR. ;
                (kind == SqlInMemorySubqueryKind.Scalar .AND. aggContext == NULL .AND. ;
                 SafeOperandType(query:SelectList[0], aliasScope) != NULL)) .AND. ;
                IsSafeEarlyExitPredicate(query:WhereClause, aliasScope), ;
            InnerBitmap := innerBitmap }
        RETURN TRUE

    PRIVATE STATIC METHOD TryExecuteSimpleSubqueryInMemory(query AS FoxSelectContext, kind AS SqlInMemorySubqueryKind, ;
        outerScope AS SqlCorrelationScope, correlated AS LOGIC, result AS SqlSubqueryResult, ;
        ignoreUnionBranches := FALSE AS LOGIC) AS LOGIC
        IF result:InMemoryPlanUnavailable .OR. !IsSimpleInMemorySubquery(query, kind, ignoreUnionBranches)
            RETURN FALSE
        ENDIF

        VAR rawInnerTable := (STRING)query:TableList[0]
        LOCAL collides := correlated .AND. outerScope != NULL .AND. ;
            outerScope:CollectAllTableNames():Contains(rawInnerTable) AS LOGIC

        IF !collides
            VAR cachedPlan := result:InMemoryPlan
            IF cachedPlan == NULL
                IF !SqlWorkAreaScope.TryEnter(rawInnerTable, OUT VAR buildAreaScope, OUT VAR buildRdd)
                    RETURN FALSE
                ENDIF
                TRY
                    VAR aliasScope := SqlAliasScope{query:TableAliases, IIF(correlated, outerScope?:AliasScope, NULL)}
                    LOCAL liveNulls := IIF(correlated, outerScope?:NullExtendedTables, NULL) AS Dictionary<STRING,LOGIC>
                    IF !TryBuildInMemorySubqueryPlan(query, kind, aliasScope, rawInnerTable, buildRdd, ;
                        liveNulls, result:ResultFieldDefinition, OUT cachedPlan, outerScope, ;
                        correlated .AND. outerScope?:HasVolatileExpressions == TRUE)
                        result:InMemoryPlanUnavailable := TRUE
                        RETURN FALSE
                    ENDIF
                    result:InMemoryPlan := cachedPlan
                FINALLY
                    buildAreaScope:Restore()
                END TRY
            ENDIF
            RETURN RunInMemorySubqueryScan(cachedPlan, kind, result)
        ENDIF

        VAR sourceWorkAreaScope := SqlSourceWorkAreaScope{query}
        TRY
            sourceWorkAreaScope:OpenDuplicateSources(outerScope:CollectAllTableNames(), !outerScope:IsDml)
            VAR inheritedNulls := outerScope:BuildInheritedNullExtendedTables(query:TableList)
            VAR innerTable := (STRING)query:TableList[0]
            VAR aliasScope := SqlAliasScope{query:TableAliases, outerScope:AliasScope}
            IF !SqlSubqueryPosition.TryEnter(innerTable, OUT VAR position, OUT VAR innerRdd)
                RETURN FALSE
            ENDIF
            TRY
                IF !TryBuildInMemorySubqueryPlan(query, kind, aliasScope, innerTable, innerRdd, ;
                    inheritedNulls, result:ResultFieldDefinition, OUT VAR ephemeralPlan, outerScope)
                    RETURN FALSE
                ENDIF
                RETURN RunInMemorySubqueryScanCore(ephemeralPlan, innerRdd, kind, result)
            FINALLY
                position:Restore(innerRdd)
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
                result:InMemoryPlan := NULL
                RETURN FALSE
            ENDIF
            RETURN RunInMemorySubqueryScanCore(plan, innerRdd, kind, result)
        FINALLY
            position:Restore(innerRdd)
        END TRY

    PRIVATE STATIC METHOD RunInMemorySubqueryScanCore(plan AS SqlInMemorySubqueryPlan, innerRdd AS IRdd, ;
        kind AS SqlInMemorySubqueryKind, result AS SqlSubqueryResult) AS LOGIC
        LOCAL recordCount := (LONG)innerRdd:RecCount AS LONG

        LOCAL aggGroup := NULL AS SqlAggregateGroup
        IF kind == SqlInMemorySubqueryKind.Scalar .AND. plan:AggregationContext != NULL
            aggGroup := SqlAggregateGroup{USUAL[]{0}, plan:AggregationContext:Aggregates, ;
                plan:AggregationContext:CurrencyAggregates, 0}
        ENDIF

        LOCAL matches := 0 AS INT
        LOCAL scalarValue := SqlValue.NullValue AS USUAL
        LOCAL values := NULL AS List<USUAL>
        LOCAL distinctValues := NULL AS HashSet<USUAL>
        IF kind == SqlInMemorySubqueryKind.ValueList
            values := List<USUAL>{}
            IF plan:IsDistinct
                distinctValues := HashSet<USUAL>{SqlEqualityValueComparer.Instance}
            ENDIF
        ENDIF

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
                    VAR selection := SelectBitmap(query, query:WhereClause, aliases, plan:InnerTable, innerRdd, ;
                        plan:WherePlan, context, context:OrderedProbe)
                    plan:WherePlan := selection:Residual
                    plan:InnerBitmap := selection:Bitmap
                    IF selection:IsExact
                        context:ExactBitmap := plan:InnerBitmap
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

            IF useDirectBitmap
                VAR nextRec := firstMatch
                DO WHILE nextRec > 0
                    IF PositionVisibleSqlRecord(innerRdd, nextRec, respectDeleted) .AND. ;
                       (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                        IF AccumulateInMemorySubqueryRow(plan, kind, aggGroup, REF matches, ;
                            REF scalarValue, values, distinctValues)
                            EXIT
                        ENDIF
                    ENDIF
                    nextRec := bitmap:NextMatch(nextRec + 1)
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
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.InMemoryExistsExecutions)
        CASE SqlInMemorySubqueryKind.Scalar
            IF plan:AggregationContext != NULL
                plan:GroupScope:CurrentGroup := aggGroup
                result:Value := NormalizeInMemorySubqueryValue(plan:ValuePlan:Value())
            ELSE
                // The ordinary cursor reports cardinality after all row expressions have run.
                IF matches > 1
                    THROW Error{"Scalar subquery returned more than one record"}
                ENDIF
                result:Value := scalarValue
            ENDIF
            IF result:ResultFieldDefinition == NULL
                result:ResultFieldDefinition := plan:InferredFieldDefinition
            ENDIF
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.InMemoryScalarExecutions)
        CASE SqlInMemorySubqueryKind.ValueList
            result:Values := values
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.InMemoryValueListExecutions)
        END SWITCH
        result:IsPrepared := TRUE
        RETURN TRUE

    PRIVATE STATIC METHOD AccumulateInMemorySubqueryRow(plan AS SqlInMemorySubqueryPlan, ;
        kind AS SqlInMemorySubqueryKind, aggGroup AS SqlAggregateGroup, matches REF INT, ;
        scalarValue REF USUAL, values AS List<USUAL>, distinctValues AS HashSet<USUAL>) AS LOGIC
        SWITCH kind
        CASE SqlInMemorySubqueryKind.Exists
            matches := 1
            RETURN plan:CanStopEarly
        CASE SqlInMemorySubqueryKind.Scalar
            IF aggGroup != NULL
                UpdateGroup(aggGroup, plan:AggregationContext)
                RETURN FALSE
            ENDIF
            VAR val := NormalizeInMemorySubqueryValue(plan:ValuePlan:Value())
            IF matches == 0
                matches := 1
                scalarValue := val
            ELSEIF !plan:IsDistinct .OR. !SqlEqualityValueComparer.Instance:Equals(scalarValue, val)
                matches := 2
                RETURN plan:CanStopEarly
            ENDIF
            RETURN FALSE
        CASE SqlInMemorySubqueryKind.ValueList
            VAR val := NormalizeInMemorySubqueryValue(plan:ValuePlan:Value())
            IF distinctValues == NULL .OR. distinctValues:Add(val)
                values:Add(val)
            ENDIF
            RETURN FALSE
        END SWITCH
        RETURN FALSE

END CLASS
END NAMESPACE
