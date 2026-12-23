//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlAggregateEndpoints
    INTERNAL Field AS RddFieldInfo
    INTERNAL FirstSlot AS INT
    INTERNAL SecondSlot AS INT
    INTERNAL TemporaryOrder AS LONG
    INTERNAL Descending AS LOGIC
    INTERNAL FirstValue AS USUAL
    INTERNAL SecondValue AS USUAL
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD PrepareDirectAggregate(query AS FoxSelectContext, context AS SqlSelectAggregationContext, ;
        aliases AS IDictionary<STRING,STRING>) AS VOID
        IF !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .OR. ;
           query:TableList:Count != 1 .OR. query:Joins:Count != 0 .OR. query:DerivedTables:Count != 0 .OR. ;
           query:HavingClause != NULL .OR. query:IsDistinct .OR. query:OrderByClause:Count != 0 .OR. ;
           query:TopExpression != NULL .OR. !String.IsNullOrEmpty(query:TopCount) .OR. ;
           !(aliases IS SqlAliasScope VAR scope) .OR. scope:Parent != NULL
            RETURN
        ENDIF
        FOREACH VAR expression IN query:SelectList
            IF !(SqlExpressionContext.Unwrap(expression) IS SqlAggregateExpressionContext)
                RETURN
            ENDIF
        NEXT
        LOCAL endpoints := NULL AS List<SqlAggregateEndpoints>
        VAR hasCount := FALSE
        FOR VAR slot := 1 TO context:Aggregates:Count
            VAR item := context:Aggregates[slot - 1]
            IF item:IsDistinct
                RETURN
            ENDIF
            VAR kind := item:FunctionToken:Type
            IF context:AggregateInputs[slot] == 0
                hasCount := TRUE
                LOOP
            ENDIF
            VAR isCount := SqlAggregateState.IsCount(kind)
            IF !isCount .AND. kind != XTokenType.MIN .AND. kind != XTokenType.MAX
                RETURN
            ENDIF
            VAR field := SqlFieldBinding.EarlyExitField(item:Argument, scope, TRUE)
            IF field == NULL .OR. SqlSourceStability.IsMemoryVariableAlias(context:SourceRdds[1])
                RETURN
            ENDIF
            IF isCount
                IF !CanCountField(field)
                    RETURN
                ENDIF
                hasCount := TRUE
                LOOP
            ENDIF
            IF !SqlKeySemantics.SupportsOrderedKey(field)
                RETURN
            ENDIF
            endpoints ??= List<SqlAggregateEndpoints>{}
            LOCAL pair := NULL AS SqlAggregateEndpoints
            FOREACH VAR previous IN endpoints
                IF previous:Field:Ordinal == field:Ordinal
                    pair := previous
                    EXIT
                ENDIF
            NEXT
            IF pair == NULL
                endpoints:Add(SqlAggregateEndpoints{}{Field := field, FirstSlot := slot})
            ELSEIF pair:SecondSlot != 0 .OR. context:Aggregates[pair:FirstSlot - 1]:FunctionToken:Type == kind
                RETURN
            ELSE
                pair:SecondSlot := slot
            ENDIF
        NEXT
        context:HasCount := hasCount
        context:Endpoints := endpoints
        RETURN

    PRIVATE STATIC METHOD CanCountField(field AS RddFieldInfo) AS LOGIC
        RETURN !field:Flags:HasFlag(DBFFieldFlags.Nullable) .AND. !field:Flags:HasFlag(DBFFieldFlags.System) .AND. ;
            field:FieldType != DbFieldType.NullFlags .AND. field:FieldType != DbFieldType.VOObject

    PRIVATE STATIC METHOD CanBoundEndpoint(field AS RddFieldInfo) AS LOGIC
        RETURN !SetDeleted() .AND. !field:Flags:HasFlag(DBFFieldFlags.Nullable)

    PRIVATE STATIC METHOD TryReadDirectAggregate(query AS FoxSelectContext, context AS SqlSelectAggregationContext, ;
        group AS SqlAggregateGroup, whereFacts := NULL AS SqlExpressionFacts) AS LOGIC
        VAR rdd := context:SourceRdds[1]
        IF !context:CanReadDirect .OR. !SqlSourceStability.IsStableDbfSource(rdd)
            RETURN FALSE
        ENDIF
        VAR matches := -1
        VAR budget := Int32.MaxValue
        IF context:Endpoints != NULL .AND. query:WhereClause != NULL .AND. context:IndexRange == NULL
            VAR requested := 0
            FOREACH VAR pair IN context:Endpoints
                requested += IIF(pair:SecondSlot != 0, 2, 1)
            NEXT
            budget := OrderedVisitLimit(context:ExactBitmap, rdd, requested, REF matches)
            IF budget == 0 .OR. (budget <= 64 .AND. context:OrderedProbe?:IsTrial == TRUE)
                RETURN FALSE
            ENDIF
        ENDIF
        IF !context:HasCount
            RETURN TryReadIndexMinMax(context, group, NULL, matches, budget)
        ENDIF
        IF SetDeleted() .OR. SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_NUMBER) != 0
            RETURN FALSE
        ENDIF
        IF query:WhereClause != NULL .AND. context:ExactBitmap == NULL .AND. context:RangeCount < 0
            // Count only rows accepted by the remaining predicate. Every eligible COUNT has the same result.
            whereFacts ??= SqlExpressionAnalysis.Analyze(query:WhereClause)
            group:CountRowsOnly := context:CountOnly .AND. !whereFacts:ContainsPotentiallyVolatileOperation
            RETURN FALSE
        ENDIF

        // Mixed bitmap reads do the checked positioning inside the saved probe scope.
        IF matches < 0
            SqlWorkarea.GoTopChecked(rdd)
        ENDIF
        VAR records := rdd:RecCount
        IF records > Int32.MaxValue
            RETURN FALSE
        ENDIF
        VAR count := (LONG)records
        IF context:RangeCount >= 0
            IF context:RangeRecords != records
                RETURN FALSE
            ENDIF
            count := context:RangeCount
        ELSEIF context:ExactBitmap != NULL
            IF context:ExactBitmap:Length != count
                RETURN FALSE
            ENDIF
            count := IIF(matches >= 0, matches, context:ExactBitmap:CountMatches())
        ENDIF
        IF context:Endpoints != NULL .AND. !TryReadIndexMinMax(context, group, NULL, matches, budget)
            RETURN FALSE
        ENDIF

        group:InputCount := count
        FOREACH VAR state IN group:States
            IF SqlAggregateState.IsCount(state:FunctionType)
                state:Count := count
            ENDIF
        NEXT
        IF context:RangeCount >= 0
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.RangeCountPlans)
        ELSEIF context:ExactBitmap != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.BitmapCountPlans)
        ELSE
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.RecordCountPlans)
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD TryReadIndexMinMax(context AS SqlSelectAggregationContext, group AS SqlAggregateGroup, ;
        probe := NULL AS SqlOrderedProbe, matches := -1 AS INT, budget := Int32.MaxValue AS INT) AS LOGIC
        VAR rdd := context:SourceRdds[1]
        FOREACH VAR pair IN context:Endpoints
            IF !TryFindFieldOrder(rdd, pair:Field, context:IndexRange, OUT pair:TemporaryOrder, OUT pair:Descending)
                RETURN FALSE
            ENDIF
        NEXT
        IF probe == NULL .AND. matches < 0
            RETURN ReadIndexEndpoints(context, group, NULL, matches, budget)
        ENDIF
        IF SqlWorkarea.RunIndexProbe(rdd, { =>
            IF context:HasCount
                SqlWorkarea.GoTopChecked(rdd)
                IF rdd:RecCount != context:ExactBitmap:Length
                    RETURN FALSE
                ENDIF
            ENDIF
            RETURN ReadIndexEndpoints(context, group, probe, matches, budget)
        })
            IF probe != NULL
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.AdaptiveMinMaxPlans)
            ENDIF
            RETURN TRUE
        ENDIF
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.AdaptiveMinMaxFallbacks)
        IF probe == NULL
            RETURN FALSE
        ENDIF
        // Scalar subqueries have their own expression context. Retain the direct read on retry.
        IF context:ProbeAliases != NULL
            context:AggregateEvaluators[1] := SqlExpressionPlan.ForField(rdd, (DWORD)context:MinMaxField:Ordinal)
        ENDIF
        // Avoid repeating the same 64 visits when the bitmap cannot extend the probe.
        IF !CanBoundEndpoint(context:MinMaxField)
            context:Endpoints := NULL
        ENDIF
        context:ProbeAliases := NULL
        RETURN FALSE

    PRIVATE STATIC METHOD ReadIndexEndpoints(context AS SqlSelectAggregationContext, group AS SqlAggregateGroup, ;
        probe AS SqlOrderedProbe, matches AS INT, budget AS INT) AS LOGIC
        VAR rdd := context:SourceRdds[1]
        VAR states := group:States
        FOREACH VAR pair IN context:Endpoints
            VAR fromTop := (states[pair:FirstSlot]:FunctionType == XTokenType.MAX) == pair:Descending
            // A complete nonnullable order must have a match within excluded + 1 keys.
            VAR limit := IIF(matches >= 0 .AND. CanBoundEndpoint(pair:Field), context:ExactBitmap:Length - matches + 1, 64)
            IF budget <= 0
                RETURN FALSE
            ENDIF
            VAR visited := 0
            VAR focus := SqlOrderScope{}
            LOCAL readFailure := NULL AS Exception
            TRY
                IF pair:TemporaryOrder != 0
                    focus:Activate(rdd, pair:TemporaryOrder, FALSE)
                ENDIF
                IF !TryReadIndexEndpoint(rdd, context, pair, fromTop, probe, Math.Min(limit, budget), REF visited, OUT pair:FirstValue)
                    RETURN FALSE
                ENDIF
                IF !pair:FirstValue:IsNull .AND. pair:SecondSlot != 0 .AND. ;
                   (visited >= budget .OR. !TryReadIndexEndpoint(rdd, context, pair, !fromTop, probe, ;
                       Math.Min(limit, budget - visited), REF visited, OUT pair:SecondValue))
                    RETURN FALSE
                ENDIF
                budget -= visited
            CATCH failure AS Exception
                readFailure := failure
                THROW
            FINALLY
                IF probe != NULL
                    System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.AdaptiveMinMaxRows, visited)
                ENDIF
                focus:Restore(readFailure)
            END TRY
        NEXT

        // Publish only after every tag succeeded. A later endpoint can still require a scan.
        FOREACH VAR pair IN context:Endpoints
            IF !pair:FirstValue:IsNull
                states[pair:FirstSlot]:Add(pair:FirstValue, FALSE)
                IF pair:SecondSlot != 0
                    states[pair:SecondSlot]:Add(pair:SecondValue, FALSE)
                ENDIF
                group:InputCount := 1
            ENDIF
        NEXT
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexMinMaxPlans)
        IF context:IndexRange != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexRangeMinMaxPlans)
        ELSEIF context:ExactBitmap != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.BitmapIndexMinMaxPlans)
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD TryReadIndexEndpoint(rdd AS IRdd, context AS SqlSelectAggregationContext, pair AS SqlAggregateEndpoints, ;
        fromTop AS LOGIC, probe AS SqlOrderedProbe, limit AS INT, visited REF INT, value OUT USUAL) AS LOGIC
        VAR field := pair:Field
        VAR bitmap := context:ExactBitmap
        VAR start := visited
        value := SqlValue.NullValue
        SqlIndexHelper.PositionIndex(rdd, fromTop, pair:Descending, context:IndexRange)
        DO WHILE !rdd:BoF .AND. !rdd:EoF
            visited++
            IF (probe == NULL .OR. probe:Matches(rdd)) .AND. ;
               (bitmap == NULL .OR. bitmap:GetMatchState((LONG)rdd:RecNo) == RecordBitmap.RecordMatchState.Match)
                value := SqlValue.FromField(rdd:GetValue(field:Ordinal))
                IF !value:IsNull
                    IF context:IndexRange != NULL .AND. !context:IndexRange:ContainsKey(value)
                        value := SqlValue.NullValue
                        RETURN TRUE
                    ENDIF
                    // CDX ties empty and minimum dates and can reorder signed zero.
                    RETURN !SqlSelectIndexRows.IsMinimumDate(value) .AND. ;
                        !(field:FieldType == DbFieldType.Number .AND. (REAL8)value == 0)
                ENDIF
            ENDIF
            // Even a dense filter can have a long gap at either end of a different tag.
            IF (probe != NULL .OR. bitmap != NULL) .AND. visited - start >= limit
                RETURN FALSE
            ENDIF
            SqlWorkarea.SkipChecked(rdd, IIF(fromTop, 1, -1))
        ENDDO
        RETURN TRUE
END CLASS

END NAMESPACE
