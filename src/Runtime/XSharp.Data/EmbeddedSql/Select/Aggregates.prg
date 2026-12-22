//
// Copyright (c) XSharp B.V.  All Rights Reserved.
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

INTERNAL CLASS SqlAggregateState
    PUBLIC PROPERTY FunctionType AS XTokenType AUTO
    PUBLIC PROPERTY IsDistinct AS LOGIC AUTO
    PUBLIC PROPERTY DistinctValues AS HashSet<USUAL> AUTO
    PUBLIC PROPERTY Count AS LONG AUTO
    PUBLIC PROPERTY NumericTotal AS FLOAT AUTO
    INTERNAL CurrencyTotal AS System.Decimal
    INTERNAL INITONLY IsCurrency AS LOGIC
    PUBLIC PROPERTY Value AS USUAL AUTO
    PUBLIC PROPERTY HasValue AS LOGIC AUTO

    INTERNAL STATIC METHOD IsCount(kind AS XTokenType) AS LOGIC
        RETURN kind == XTokenType.COUNT .OR. kind == XTokenType.CNT

    INTERNAL STATIC METHOD IsTotal(kind AS XTokenType) AS LOGIC
        RETURN kind == XTokenType.SUM .OR. kind == XTokenType.AVG

    INTERNAL STATIC METHOD IsSupported(kind AS XTokenType) AS LOGIC
        RETURN IsCount(kind) .OR. IsTotal(kind) .OR. kind == XTokenType.MIN .OR. kind == XTokenType.MAX

    INTERNAL CONSTRUCTOR(functionType AS XTokenType, isDistinct := FALSE AS LOGIC, isCurrency := FALSE AS LOGIC)
        SELF:FunctionType := functionType
        SELF:IsDistinct := isDistinct
        IF isDistinct
            SELF:DistinctValues := HashSet<USUAL>{SqlEqualityValueComparer.Instance}
        ENDIF
        SELF:Count := 0
        SELF:NumericTotal := 0
        SELF:IsCurrency := isCurrency
        SELF:HasValue := FALSE
        RETURN
END CLASS

INTERNAL CLASS SqlAggregateGroup
    PUBLIC PROPERTY KeyValues AS USUAL[] AUTO
    PUBLIC PROPERTY States AS SqlAggregateState[] AUTO
    PUBLIC PROPERTY Sequence AS LONG AUTO
    PUBLIC PROPERTY InputCount AS LONG AUTO
    INTERNAL CountRowsOnly AS LOGIC
    PUBLIC PROPERTY SourceRecordNumbers AS LONG[] AUTO

    INTERNAL CONSTRUCTOR(keyValues AS USUAL[], aggregates AS IList<SqlAggregateExpressionContext>, ;
        currencyAggregates AS LOGIC[], sequence AS LONG, countRowsOnly := FALSE AS LOGIC)
        SELF:KeyValues := keyValues
        SELF:Sequence := sequence
        SELF:InputCount := 0
        IF countRowsOnly
            SELF:CountRowsOnly := TRUE
            RETURN
        ENDIF
        SELF:States := SqlAggregateState[]{aggregates:Count}
        FOR LOCAL i := 0 AS INT TO aggregates:Count - 1
            SELF:States[i + 1] := SqlAggregateState{aggregates[i]:FunctionToken:Type, aggregates[i]:IsDistinct, currencyAggregates[i + 1]}
        NEXT
        RETURN
END CLASS

INTERNAL CLASS SqlAggregateEndpoints
    INTERNAL Field AS RddFieldInfo
    INTERNAL FirstSlot AS INT
    INTERNAL SecondSlot AS INT
    INTERNAL TemporaryOrder AS LONG
    INTERNAL Descending AS LOGIC
    INTERNAL FirstValue AS USUAL
    INTERNAL SecondValue AS USUAL
END CLASS

INTERNAL CLASS SqlSelectAggregationContext
    INTERNAL Aggregates AS List<SqlAggregateExpressionContext>
    INTERNAL AggregateIndexMap AS Dictionary<SqlAggregateExpressionContext, INT>
    INTERNAL AggregateEvaluators AS SqlExpressionPlan[]
    // Each input is zero for a row count, its own slot, or an earlier slot for the same field.
    INTERNAL AggregateInputs AS INT[]
    INTERNAL InputValues AS USUAL[]
    INTERNAL CurrencyAggregates AS LOGIC[]
    INTERNAL GroupExpressions AS List<SqlExpressionContext>
    INTERNAL ResolvedGroupExpressions AS STRING[]
    INTERNAL GroupCodeBlocks AS List<SqlExpressionPlan>
    INTERNAL LookupKey AS USUAL[]
    INTERNAL GroupsByKey AS Dictionary<USUAL[],SqlAggregateGroup>
    INTERNAL Groups AS List<SqlAggregateGroup>
    INTERNAL SourceRdds AS IRdd[]
    INTERNAL CorrelatedSelect AS LOGIC[]
    INTERNAL CorrelatedOrder AS LOGIC[]
    INTERNAL CorrelatedHaving AS LOGIC
    INTERNAL NeedsSourcePositions AS LOGIC
    INTERNAL GroupedCountOnly AS LOGIC
    INTERNAL HasCount AS LOGIC
    INTERNAL PROPERTY CountOnly AS LOGIC GET SELF:HasCount .AND. SELF:Endpoints == NULL
    INTERNAL PROPERTY CanReadDirect AS LOGIC GET SELF:HasCount .OR. SELF:Endpoints != NULL
    INTERNAL RangeCount := -1 AS LONG
    INTERNAL RangeRecords AS LONG
    INTERNAL Endpoints AS List<SqlAggregateEndpoints>
    INTERNAL PROPERTY MinMaxField AS RddFieldInfo GET IIF(SELF:Endpoints?:Count == 1, SELF:Endpoints[0]:Field, NULL)
    INTERNAL IndexRange AS SqlRangeBounds
    INTERNAL ProbeAliases AS SqlAliasScope
    INTERNAL OrderedProbe AS SqlOrderedProbe
    INTERNAL ExactBitmap AS RecordBitmap

    INTERNAL CONSTRUCTOR(aggregates AS List<SqlAggregateExpressionContext>)
        SELF:Aggregates := aggregates
        SELF:CurrencyAggregates := LOGIC[]{aggregates:Count}
        SELF:AggregateIndexMap := Dictionary<SqlAggregateExpressionContext, INT>{}
        SELF:AggregateEvaluators := SqlExpressionPlan[]{aggregates:Count}
        SELF:AggregateInputs := INT[]{aggregates:Count}
        FOR LOCAL i := 0 AS INT TO aggregates:Count - 1
            SELF:AggregateIndexMap[aggregates[i]] := i + 1
        NEXT
        SELF:GroupExpressions := List<SqlExpressionContext>{}
        SELF:ResolvedGroupExpressions := STRING[]{0}
        SELF:GroupCodeBlocks := List<SqlExpressionPlan>{}
        SELF:GroupsByKey := Dictionary<USUAL[],SqlAggregateGroup>{SqlEqualityKeyComparer{}}
        SELF:Groups := List<SqlAggregateGroup>{}
        RETURN

    INTERNAL METHOD SetInput(slot AS INT, evaluator AS SqlExpressionPlan) AS VOID
        SELF:AggregateInputs[slot] := slot
        SELF:AggregateEvaluators[slot] := evaluator
        RETURN

    // Keep every expression in the slot map. SUM and AVG already count non-NULL inputs.
    INTERNAL METHOD ShareFieldInputs() AS VOID
        VAR fields := SELF:AggregateEvaluators
        VAR used := 0
        FOR VAR i := 1 TO fields:Length
            VAR item := SELF:Aggregates[i - 1]
            VAR kind := item:FunctionToken:Type
            VAR rowCount := SELF:AggregateInputs[i] == 0
            VAR input := IIF(rowCount, 0, used + 1)
            VAR slot := used + 1
            FOR VAR j := 1 TO used
                VAR previous := SELF:Aggregates[j - 1]
                IF rowCount != (SELF:AggregateInputs[j] == 0) .OR. (!rowCount .AND. ;
                   (fields[i]:FieldPosition != fields[j]:FieldPosition .OR. !Object.ReferenceEquals(fields[i]:FieldRdd, fields[j]:FieldRdd)))
                    LOOP
                ENDIF
                input := SELF:AggregateInputs[j]
                IF item:IsDistinct != previous:IsDistinct
                    LOOP
                ENDIF
                VAR previousKind := previous:FunctionToken:Type
                IF kind != previousKind .AND. !(SqlAggregateState.IsCount(kind) .AND. SqlAggregateState.IsCount(previousKind))
                    // Never move a potentially overflowing total ahead of an intervening operation.
                    VAR promote := SqlAggregateState.IsCount(previousKind) .AND. j == used .AND. SqlAggregateState.IsTotal(kind)
                    VAR reuse := SqlAggregateState.IsTotal(previousKind) .AND. ;
                        (SqlAggregateState.IsTotal(kind) .OR. SqlAggregateState.IsCount(kind))
                    IF !(promote .OR. reuse) .OR. ;
                       !SqlEngine.IsNumericSqlFieldType(fields[i]:FieldRdd:GetField((INT)fields[i]:FieldPosition)?:FieldTypeStr)
                        LOOP
                    ENDIF
                    IF promote
                        SELF:Aggregates[j - 1] := item
                        SELF:CurrencyAggregates[j] := SELF:CurrencyAggregates[i]
                    ENDIF
                ENDIF
                slot := j
                EXIT
            NEXT
            IF slot != i
                SELF:AggregateIndexMap[item] := slot
            ENDIF
            IF slot <= used
                LOOP
            ENDIF
            used++
            IF used != i
                SELF:Aggregates[used - 1] := item
                fields[used] := fields[i]
                SELF:CurrencyAggregates[used] := SELF:CurrencyAggregates[i]
            ENDIF
            SELF:AggregateInputs[used] := input
            IF input > 0 .AND. input < used
                SELF:InputValues ??= USUAL[]{fields:Length}
            ENDIF
        NEXT
        IF used < fields:Length
            SELF:Aggregates:RemoveRange(used, fields:Length - used)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.SharedAggregateStates, fields:Length - used)
        ENDIF
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

    PRIVATE STATIC METHOD CollectAggregates(expression AS SqlExpressionContext, ;
        aggregates AS List<SqlAggregateExpressionContext>, insideAggregate := FALSE AS LOGIC) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        LOCAL childInsideAggregate := insideAggregate AS LOGIC
        IF expression IS SqlAggregateExpressionContext VAR aggregate
            IF insideAggregate
                THROW Error{"Nested aggregate functions are not supported"}
            ENDIF
            IF !aggregates:Contains(aggregate)
                aggregates:Add(aggregate)
            ENDIF
            childInsideAggregate := TRUE
        ENDIF
        expression:ForEachChild({ child => CollectAggregates(child, aggregates, childInsideAggregate) })
        RETURN

    INTERNAL STATIC METHOD UpdateAggregate(state AS SqlAggregateState, value AS USUAL, isStar AS LOGIC) AS VOID
        IF SqlAggregateState.IsCount(state:FunctionType)
            IF isStar
                state:Count++
            ELSEIF !IsNil(value) .AND. !value:IsNull
                IF !state:IsDistinct .OR. state:DistinctValues:Add(value)
                    state:Count++
                ENDIF
            ENDIF
            RETURN
        ENDIF
        IF IsNil(value) .OR. value:IsNull
            RETURN
        ENDIF
        IF state:IsDistinct .AND. !state:DistinctValues:Add(value)
            RETURN
        ENDIF
        IF SqlAggregateState.IsTotal(state:FunctionType)
            IF value:IsNumeric
                IF state:IsCurrency
                    state:CurrencyTotal += (System.Decimal)(CURRENCY)value
                    IF state:CurrencyTotal > 922337203685477.5807m .OR. ;
                       state:CurrencyTotal < -922337203685477.5808m
                        THROW OverflowException{"Currency value is out of range."}
                    ENDIF
                ELSE
                    state:NumericTotal += (FLOAT)value
                ENDIF
                state:Count++
            ELSE
                THROW Error{i"{state:FunctionType} requires a numeric expression"}
            ENDIF
            RETURN
        ENDIF
        IF !state:HasValue
            state:Value := value
            state:HasValue := TRUE
            RETURN
        ENDIF
        VAR comparison := value:CompareTo(state:Value)
        IF (state:FunctionType == XTokenType.MIN .AND. comparison < 0) .OR. ;
           (state:FunctionType == XTokenType.MAX .AND. comparison > 0)
            state:Value := value
        ENDIF
        state:Count++
        RETURN

    INTERNAL STATIC METHOD FinalizeAggregateState(state AS SqlAggregateState, hasInputRows AS LOGIC, kind AS XTokenType) AS USUAL
        SWITCH kind
        CASE XTokenType.COUNT
        CASE XTokenType.CNT
            RETURN state:Count
        CASE XTokenType.SUM
            IF !hasInputRows .OR. state:Count == 0
                RETURN SqlValue.NullValue
            ENDIF
            IF state:IsCurrency
                RETURN (CURRENCY)state:CurrencyTotal
            ENDIF
            RETURN state:NumericTotal
        CASE XTokenType.AVG
            IF !hasInputRows .OR. state:Count == 0
                RETURN SqlValue.NullValue
            ENDIF
            IF state:IsCurrency
                RETURN (CURRENCY)Math.Round(state:CurrencyTotal / state:Count, 4, MidpointRounding.AwayFromZero)
            ENDIF
            RETURN state:NumericTotal / state:Count
        CASE XTokenType.MIN
        CASE XTokenType.MAX
            IF !hasInputRows .OR. !state:HasValue
                RETURN SqlValue.NullValue
            ENDIF
            RETURN state:Value
        OTHERWISE
            THROW Error{"Unsupported aggregate function: " + kind:ToString()}
        END SWITCH

    INTERNAL STATIC METHOD GetAggregateValueBySlot(slotIndex AS INT, group AS SqlAggregateGroup, kind AS XTokenType) AS USUAL
        IF group:CountRowsOnly
            RETURN group:InputCount
        ENDIF
        RETURN FinalizeAggregateState(group:States[slotIndex], group:InputCount > 0, kind)

    INTERNAL STATIC METHOD TryMatchGroupExpressionIndex(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, context AS SqlSelectAggregationContext, ;
        groupIndex OUT INT) AS LOGIC
        groupIndex := -1
        IF context:GroupExpressions:Count == 0
            RETURN FALSE
        ENDIF
        VAR resolved := expression:ToResolvedString(tableAliases)
        FOR LOCAL i := 0 AS INT TO context:GroupExpressions:Count - 1
            IF resolved:Equals(context:ResolvedGroupExpressions[i + 1], StringComparison.OrdinalIgnoreCase)
                groupIndex := i
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD ResolveGroupItem(groupItem AS SqlExpressionContext, selectCtx AS FoxSelectContext) AS SqlExpressionContext
        IF groupItem IS SqlLiteralExpressionContext VAR literal .AND. ;
           literal:Token:Type == XTokenType.NUMERIC_CONST
            IF Int32.TryParse(literal:Token:Text, OUT VAR ordinal)
                IF ordinal < 1 .OR. ordinal > selectCtx:SelectList:Count
                    THROW Error{"GROUP BY ordinal is outside the SELECT list"}
                ENDIF
                RETURN selectCtx:SelectList[ordinal - 1]
            ENDIF
        ENDIF
        IF groupItem IS SqlNameExpressionContext VAR aliasName
            FOR LOCAL i := 0 AS INT TO selectCtx:FieldSelectionList:Count - 1
                IF !String.IsNullOrEmpty(selectCtx:FieldSelectionList[i]:Alias) .AND. ;
                   aliasName:Name:Equals(selectCtx:FieldSelectionList[i]:Alias, StringComparison.OrdinalIgnoreCase)
                    RETURN selectCtx:FieldSelectionList[i]:Expression
                ENDIF
            NEXT
        ENDIF
        RETURN groupItem

    PRIVATE STATIC METHOD UpdateGroup(group AS SqlAggregateGroup, context AS SqlSelectAggregationContext) AS VOID
        group:InputCount++
        IF group:CountRowsOnly
            RETURN
        ENDIF
        VAR evaluators := context:AggregateEvaluators
        VAR inputs := context:AggregateInputs
        VAR values := context:InputValues
        VAR states := group:States
        FOR LOCAL i := 1 AS INT TO states:Length
            VAR input := inputs[i]
            LOCAL value := NIL AS USUAL
            IF input == i
                value := evaluators[i]:Value()
                IF values != NULL
                    values[i] := value
                ENDIF
            ELSEIF input > 0
                value := values[input]
            ENDIF
            UpdateAggregate(states[i], value, input == 0)
        NEXT
        RETURN

    PRIVATE STATIC METHOD RefreshGroupSubquery(state AS SqlSelectExecutionState, group AS SqlAggregateGroup, ;
        expression AS SqlExpressionContext) AS VOID
        IF group:SourceRecordNumbers != NULL .AND. group:SourceRecordNumbers:Length == state:TableNames:Count
            PositionJoinSources(state:TableNames, state:AggregationContext:SourceRdds, group:SourceRecordNumbers, state:OuterJoinState)
        ENDIF
        PrepareSubqueryExpression(expression, state:ChildCorrelationScope, SqlSubqueryPreparationMode.RefreshCorrelated, state:SubqueryResults)
        RETURN

    // Keep the original argument for result names and metadata.
    PRIVATE STATIC METHOD IsLiteralCount(item AS SqlAggregateExpressionContext, sources := NULL AS IRdd[]) AS LOGIC
        IF item:IsDistinct .OR. !SqlAggregateState.IsCount(item:FunctionToken:Type) .OR. ;
           !TryExtractIntLiteral(item:Argument, OUT VAR _) .OR. !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            RETURN FALSE
        ENDIF
        // Folding a literal can enable shared field reads or skip an entire scan.
        IF sources != NULL
            FOREACH VAR source IN sources
                IF !IsBuiltinDbf(source)
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD CollectSelectAggregates(selectCtx AS FoxSelectContext) AS List<SqlAggregateExpressionContext>
        VAR aggregates := List<SqlAggregateExpressionContext>{}
        FOREACH VAR expression IN selectCtx:SelectList
            CollectAggregates(expression, aggregates)
        NEXT
        CollectAggregates(selectCtx:HavingClause, aggregates)
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            CollectAggregates(orderItem:Expression, aggregates)
        NEXT
        RETURN aggregates

    PRIVATE STATIC METHOD PrepareSelectAggregation(selectCtx AS FoxSelectContext, ;
        evaluationContext AS SqlExpressionEvaluationContext, hasStarSelection AS LOGIC) AS SqlSelectAggregationContext
        VAR aggregates := CollectSelectAggregates(selectCtx)
        IF aggregates:Count == 0 .AND. selectCtx:GroupByItems:Count == 0
            RETURN NULL
        ENDIF
        IF hasStarSelection
            THROW Error{"SELECT * is not valid with GROUP BY or aggregate functions"}
        ENDIF

        VAR context := SqlSelectAggregationContext{aggregates}
        context:SourceRdds := SqlWorkarea.ResolveRdds(selectCtx:TableList)
        FOREACH VAR groupItem IN selectCtx:GroupByItems
            VAR resolvedGroupItem := ResolveGroupItem(groupItem, selectCtx)
            VAR groupAggregates := List<SqlAggregateExpressionContext>{}
            CollectAggregates(resolvedGroupItem, groupAggregates)
            IF groupAggregates:Count > 0
                THROW Error{"Aggregate functions are not allowed in GROUP BY"}
            ENDIF
            ValidateGroupByFieldType(resolvedGroupItem, evaluationContext:TableAliases)
            context:GroupExpressions:Add(resolvedGroupItem)
            context:GroupCodeBlocks:Add(SqlExpressionExecutor.CompileValue(resolvedGroupItem, evaluationContext))
        NEXT

        context:ResolvedGroupExpressions := STRING[]{context:GroupExpressions:Count}
        FOR LOCAL i := 0 AS INT TO context:GroupExpressions:Count - 1
            context:ResolvedGroupExpressions[i + 1] := context:GroupExpressions[i]:ToResolvedString(evaluationContext:TableAliases)
        NEXT

        VAR shareInputs := evaluationContext:DirectFieldScope != NULL .AND. aggregates:Count > 1
        IF shareInputs
            FOREACH VAR source IN context:SourceRdds
                shareInputs := shareInputs .AND. source:Exclusive
            NEXT
        ENDIF
        FOR LOCAL i := 0 AS INT TO aggregates:Count - 1
            VAR aggregate := aggregates[i]
            VAR functionType := aggregate:FunctionToken:Type
            IF !SqlAggregateState.IsSupported(functionType)
                THROW Error{"Unsupported aggregate function: " + aggregate:FunctionToken:Text}
            ENDIF
            context:CurrencyAggregates[i + 1] := IsCurrencyAggregate(functionType, aggregate:Argument, ;
                evaluationContext:TableAliases, selectCtx:DerivedTables)
            IF !aggregate:IsStar .AND. !IsLiteralCount(aggregate, context:SourceRdds)
                VAR evaluator := SqlExpressionExecutor.CompileValue(aggregate:Argument, evaluationContext)
                context:SetInput(i + 1, evaluator)
                shareInputs := shareInputs .AND. evaluator:Kind == SqlExpressionPlanKind.FieldRef
            ELSEIF !SqlAggregateState.IsCount(functionType)
                THROW Error{"Only COUNT(*) is supported with '*'"}
            ENDIF
        NEXT
        IF shareInputs
            context:ShareFieldInputs()
        ENDIF

        IF context:GroupExpressions:Count == 0
            VAR emptyGroup := SqlAggregateGroup{USUAL[]{0}, context:Aggregates, context:CurrencyAggregates, 0}
            context:Groups:Add(emptyGroup)
            PrepareDirectAggregate(selectCtx, context, evaluationContext:TableAliases)
        ELSE
            context:LookupKey := USUAL[]{context:GroupExpressions:Count}
            PrepareGroupedCounts(context, IIF(evaluationContext:DirectFieldScope != NULL .AND. ;
                context:SourceRdds:Length == 1 .AND. selectCtx:DerivedTables:Count == 0 .AND. selectCtx:Joins:Count == 0, ;
                context:SourceRdds[1], NULL))
        ENDIF
        RETURN context

    // Check the final slots, including HAVING and ORDER BY. A total can have taken over a count.
    PRIVATE STATIC METHOD PrepareGroupedCounts(context AS SqlSelectAggregationContext, source AS IRdd) AS VOID
        IF context:Aggregates:Count == 0 .OR. !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            RETURN
        ENDIF
        FOR VAR slot := 1 TO context:Aggregates:Count
            IF context:AggregateInputs[slot] == 0
                LOOP
            ENDIF
            VAR item := context:Aggregates[slot - 1]
            VAR plan := context:AggregateEvaluators[slot]
            IF item:IsDistinct .OR. !SqlAggregateState.IsCount(item:FunctionToken:Type) .OR. ;
               plan:Kind != SqlExpressionPlanKind.FieldRef .OR. plan:NullExtendedTables != NULL .OR. ;
               !Object.ReferenceEquals(source, plan:FieldRdd) .OR. !IsBuiltinDbf(source) .OR. !source:Exclusive .OR. ;
               DbTransactionManager.CurrentLevel > 0 .OR. !SqlWorkarea.IsWorkareaUnfilteredUnordered(source)
                RETURN
            ENDIF
            VAR field := source:GetField((INT)plan:FieldPosition)
            IF field == NULL .OR. !CanCountField(field) .OR. !((field:FieldType == DbFieldType.Integer .AND. field:Length == 4) .OR. ;
               (field:FieldType == DbFieldType.Logic .AND. field:Length == 1))
                RETURN
            ENDIF
        NEXT
        context:GroupedCountOnly := TRUE
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.GroupedCountPlans)
        RETURN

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
            IF !(UnwrapParens(expression) IS SqlAggregateExpressionContext)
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
            VAR field := EarlyExitField(item:Argument, scope, TRUE)
            IF field == NULL .OR. IsMemoryVariableAlias(context:SourceRdds[1])
                RETURN
            ENDIF
            IF isCount
                IF !CanCountField(field)
                    RETURN
                ENDIF
                hasCount := TRUE
                LOOP
            ENDIF
            IF !SupportsIndexOrder(field)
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
        IF !context:CanReadDirect .OR. !IsStableDbfSource(rdd)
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
            TRY
                IF pair:TemporaryOrder != 0
                    SqlWorkarea.SetOrderChecked(rdd, pair:TemporaryOrder)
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
            FINALLY
                IF probe != NULL
                    System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.AdaptiveMinMaxRows, visited)
                ENDIF
                IF pair:TemporaryOrder != 0
                    SqlWorkarea.SetOrderChecked(rdd, 0)
                ENDIF
            END TRY
        NEXT

        // Publish only after every tag succeeded. A later endpoint can still require a scan.
        FOREACH VAR pair IN context:Endpoints
            IF !pair:FirstValue:IsNull
                UpdateAggregate(states[pair:FirstSlot], pair:FirstValue, FALSE)
                IF pair:SecondSlot != 0
                    UpdateAggregate(states[pair:SecondSlot], pair:SecondValue, FALSE)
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

    PRIVATE STATIC METHOD ValidateGroupByFieldType(resolvedGroupItem AS SqlExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>) AS VOID
        IF !(resolvedGroupItem IS SqlNameExpressionContext VAR groupField) .OR. ;
           groupField:IsMemoryVariable(aliases)
            RETURN
        ENDIF
        LOCAL sourceRdd := NULL AS IRdd
        IF aliases IS SqlAliasScope VAR aliasScope
            IF aliasScope:TryResolveField(groupField, OUT VAR scopedTable, OUT VAR _, FALSE)
                sourceRdd := SqlWorkarea.TryGetRdd(scopedTable)
            ENDIF
        ELSEIF !String.IsNullOrEmpty(groupField:Table)
            VAR sourceTable := ResolveSourceTable(groupField:Table, aliases)
            sourceRdd := SqlWorkarea.TryGetRdd(sourceTable)
        ELSEIF aliases != NULL
            FOREACH VAR tableAlias IN aliases
                VAR candidateRdd := SqlWorkarea.TryGetRdd(tableAlias:Value)
                IF candidateRdd != NULL .AND. candidateRdd:FieldIndex(groupField:Name) > 0
                    sourceRdd := candidateRdd
                    EXIT
                ENDIF
            NEXT
        ENDIF
        IF sourceRdd != NULL
            VAR fieldPosition := sourceRdd:FieldIndex(groupField:Name)
            IF fieldPosition > 0
                VAR fieldInfo := sourceRdd:GetField(fieldPosition)
                IF fieldInfo != NULL .AND. ;
                   (fieldInfo:FieldType == DbFieldType.Memo .OR. ;
                    fieldInfo:FieldType == DbFieldType.General .OR. ;
                    fieldInfo:FieldType == DbFieldType.Blob)
                    THROW Error{"Memo, General, and Blob fields cannot be used as GROUP BY keys"}
                ENDIF
            ENDIF
        ENDIF
        RETURN

    // Even a decorrelated lookup may read the first source row of the group.
    PRIVATE STATIC METHOD PrepareGroupCorrelations(context AS SqlSelectAggregationContext, ;
        query AS FoxSelectContext, scope AS SqlCorrelationScope) AS VOID
        context:CorrelatedHaving := HasCorrelatedProjectionSubquery(query:HavingClause, scope)
        context:NeedsSourcePositions := context:CorrelatedHaving
        context:CorrelatedSelect := LOGIC[]{query:SelectList:Count}
        FOR VAR i := 1 TO context:CorrelatedSelect:Length
            context:CorrelatedSelect[i] := HasCorrelatedProjectionSubquery(query:SelectList[i - 1], scope)
            context:NeedsSourcePositions := context:NeedsSourcePositions .OR. context:CorrelatedSelect[i]
        NEXT
        context:CorrelatedOrder := LOGIC[]{query:OrderByClause:Count}
        FOR VAR i := 1 TO context:CorrelatedOrder:Length
            context:CorrelatedOrder[i] := HasCorrelatedProjectionSubquery(query:OrderByClause[i - 1]:Expression, scope)
            context:NeedsSourcePositions := context:NeedsSourcePositions .OR. context:CorrelatedOrder[i]
        NEXT
        RETURN

    PRIVATE STATIC METHOD AccumulateSelectAggregationRow(context AS SqlSelectAggregationContext, ;
        tableNames AS IList<STRING>, outerJoinState := NULL AS SqlOuterJoinRuntimeState) AS VOID
        IF context:LookupKey == NULL
            AccumulateGroupRow(context:Groups[0], context, tableNames, outerJoinState)
            RETURN
        ENDIF
        VAR keyValues := context:LookupKey
        FOR LOCAL keyIndex := 1 AS INT TO context:GroupCodeBlocks:Count
            keyValues[keyIndex] := context:GroupCodeBlocks[keyIndex - 1]:Value()
        NEXT
        AccumulateGroupRow(GetAggregateGroup(context, keyValues), context, tableNames, outerJoinState)
        RETURN

    PRIVATE STATIC METHOD GetAggregateGroup(context AS SqlSelectAggregationContext, keyValues AS USUAL[]) AS SqlAggregateGroup
        IF !context:GroupsByKey:TryGetValue(keyValues, OUT VAR group)
            // A correlated scan owns its scratch buffer. GROUP BY can transfer its key instead.
            IF context:LookupKey == NULL
                keyValues := (USUAL[])keyValues:Clone()
            ELSE
                context:LookupKey := USUAL[]{keyValues:Length}
            ENDIF
            group := SqlAggregateGroup{keyValues, context:Aggregates, context:CurrencyAggregates, ;
                (LONG)context:Groups:Count, context:GroupedCountOnly}
            context:GroupsByKey:Add(keyValues, group)
            context:Groups:Add(group)
        ENDIF
        RETURN group

    PRIVATE STATIC METHOD AccumulateGroupRow(group AS SqlAggregateGroup, context AS SqlSelectAggregationContext, ;
        tableNames AS IList<STRING>, outerJoinState AS SqlOuterJoinRuntimeState) AS VOID
        IF context:NeedsSourcePositions .AND. group:InputCount == 0
            LOCAL tableCount := tableNames:Count AS INT
            group:SourceRecordNumbers := LONG[]{tableCount}
            FOR LOCAL sourceIndex := 1 AS INT TO tableCount
                VAR tableName := tableNames[(INT)sourceIndex - 1]
                IF outerJoinState != NULL .AND. outerJoinState:IsNullExtended(tableName)
                    group:SourceRecordNumbers[sourceIndex] := 0
                ELSE
                    group:SourceRecordNumbers[sourceIndex] := (LONG)context:SourceRdds[sourceIndex]:RecNo
                ENDIF
            NEXT
        ENDIF
        UpdateGroup(group, context)
        RETURN

    PRIVATE STATIC METHOD ProjectSelectAggregationRows(state AS SqlSelectExecutionState) AS List<SqlSelectResultRow>
        VAR context := state:AggregationContext
        VAR selectCtx := state:SelectContext
        VAR topRows := state:OutputPlan:TopRows
        VAR subqueryResults := state:SubqueryResults
        // Accumulation is complete. Only the ordered group list is needed for projection.
        context:GroupsByKey := NULL
        context:LookupKey := NULL
        LOCAL selectCount := selectCtx:SelectList:Count AS INT
        LOCAL orderCount := selectCtx:OrderByClause:Count AS INT
        VAR nullExtendedTables := state:OuterJoinState?:NullExtendedTables ?? state:ChildCorrelationScope:NullExtendedTables
        VAR effectiveAliases := state:ChildCorrelationScope:AliasScope

        // Precompile HAVING, SELECT, and ORDER BY plans once per query using
        // group-key and aggregate-slot readers (zero per-group MCompile calls).
        VAR groupScope := SqlGroupEvaluationScope{selectCtx, context}
        VAR evalContext := SqlExpressionEvaluationContext{effectiveAliases, NULL, subqueryResults, groupScope, nullExtendedTables, TRUE}

        LOCAL havingPlan := NULL AS SqlExpressionPlan
        IF selectCtx:HavingClause != NULL
            havingPlan := SqlExpressionExecutor.CompilePredicate(selectCtx:HavingClause, evalContext)
        ENDIF

        VAR integerAverages := LOGIC[]{selectCount}
        LOCAL selectPlans := SqlExpressionPlan[]{selectCount} AS SqlExpressionPlan[]
        FOR LOCAL selectIndex := 0 AS INT TO selectCount - 1
            VAR selExpr := selectCtx:SelectList[selectIndex]
            IF UnwrapParens(selExpr) IS SqlAggregateExpressionContext VAR agg .AND. ;
                    agg:FunctionToken:Type == XTokenType.AVG .AND. UnwrapParens(agg:Argument) IS SqlNameExpressionContext
                VAR arg := InferScalarProjectionFieldDefinition(agg:Argument, effectiveAliases, selectCtx:DerivedTables, subqueryResults)
                integerAverages[selectIndex + 1] := arg != NULL .AND. arg:FieldType == DbFieldType.Integer
            ENDIF
            selectPlans[selectIndex + 1] := SqlExpressionExecutor.CompileValue(selExpr, evalContext)
        NEXT

        LOCAL orderOrdinals := INT[]{orderCount} AS INT[]
        LOCAL orderPlans := SqlExpressionPlan[]{orderCount} AS SqlExpressionPlan[]
        FOR LOCAL orderIndex := 0 AS INT TO orderCount - 1
            VAR orderExpr := selectCtx:OrderByClause[orderIndex]:Expression
            IF orderExpr IS SqlLiteralExpressionContext VAR literal .AND. ;
               literal:Token != NULL .AND. literal:Token:Type == XTokenType.NUMERIC_CONST .AND. ;
               Int32.TryParse(literal:Token:Text:Trim(), OUT VAR ord)
                IF ord < 1 .OR. ord > selectCount
                    THROW Error{"ORDER BY ordinal is outside the SELECT list"}
                ENDIF
                orderOrdinals[orderIndex + 1] := ord
            ELSE
                orderPlans[orderIndex + 1] := SqlExpressionExecutor.CompileValue(orderExpr, evalContext)
            ENDIF
        NEXT

        VAR shareSortValues := orderCount > 0 .AND. CanShareSortValues(orderOrdinals, selectCount)
        LOCAL implicitOrder := orderCount == 0 .AND. context:GroupExpressions:Count > 0 .AND. ;
            selectCtx:TopExpression == NULL .AND. String.IsNullOrEmpty(selectCtx:TopCount) .AND. IsMachineSqlCollation() AS LOGIC
        LOCAL encoding := NULL AS Encoding
        IF implicitOrder
            encoding := RuntimeState.WinEncoding
        ENDIF
        VAR resultRows := List<SqlSelectResultRow>{IIF(topRows == NULL .AND. havingPlan == NULL, context:Groups:Count, 0)}
        LOCAL spare := NULL AS SqlSelectResultRow
        FOR VAR index := 0 TO context:Groups:Count - 1
            VAR group := context:Groups[index]
            context:Groups[index] := NULL
            groupScope:CurrentGroup := group

            IF havingPlan != NULL
                IF context:CorrelatedHaving
                    RefreshGroupSubquery(state, group, selectCtx:HavingClause)
                ENDIF
                IF havingPlan:Evaluate() != SqlTriState.True
                    LOOP
                ENDIF
            ENDIF

            VAR resultValues := spare?:Values ?? USUAL[]{selectCount}
            FOR LOCAL selectIndex := 0 AS INT TO selectCount - 1
                IF context:CorrelatedSelect[selectIndex + 1]
                    RefreshGroupSubquery(state, group, selectCtx:SelectList[selectIndex])
                ENDIF
                VAR projected := selectPlans[selectIndex + 1]:Value()
                IF integerAverages[selectIndex + 1] .AND. projected:IsNumeric
                    projected := Math.Truncate((REAL8)projected)
                ENDIF
                resultValues[selectIndex + 1] := projected
            NEXT

            LOCAL sortValues := NULL AS USUAL[]
            IF shareSortValues
                sortValues := resultValues
            ELSEIF orderCount > 0
                sortValues := spare?:SortValues ?? USUAL[]{orderCount}
                FOR LOCAL orderIndex := 0 AS INT TO orderCount - 1
                    IF orderOrdinals[orderIndex + 1] > 0
                        sortValues[orderIndex + 1] := resultValues[orderOrdinals[orderIndex + 1]]
                    ELSE
                        IF context:CorrelatedOrder[orderIndex + 1]
                            RefreshGroupSubquery(state, group, selectCtx:OrderByClause[orderIndex]:Expression)
                        ENDIF
                        sortValues[orderIndex + 1] := orderPlans[orderIndex + 1]:Value()
                    ENDIF
                NEXT
            ELSEIF implicitOrder
                sortValues := BuildMachineGroupSortKeys(group:KeyValues, encoding)
            ENDIF
            VAR projectedRow := spare
            IF projectedRow == NULL
                projectedRow := SqlSelectResultRow{resultValues, sortValues, group:Sequence}
            ELSE
                projectedRow:Sequence := group:Sequence
            ENDIF
            IF topRows != NULL
                spare := state:OutputPlan:Collect(projectedRow)
            ELSE
                resultRows:Add(projectedRow)
            ENDIF
        NEXT
        groupScope:CurrentGroup := NULL
        context:Groups := NULL
        IF implicitOrder
            resultRows:Sort(SqlSelectResultRowComparer{NULL})
        ENDIF
        RETURN resultRows

    PRIVATE STATIC METHOD BuildMachineGroupSortKeys(groupKeys AS USUAL[], encoding AS Encoding) AS USUAL[]
        LOCAL sortKeys := NULL AS USUAL[]
        FOR LOCAL i := 1 AS INT TO groupKeys:Length
            VAR value := groupKeys[i]
            IF !value:IsNull .AND. (value:IsString .OR. UsualType(value) == __UsualType.Memo)
                sortKeys ??= (USUAL[])groupKeys:Clone()
                sortKeys[i] := __Binary{encoding:GetBytes(value:ToString():TrimEnd(c' '))}
            ENDIF
        NEXT
        RETURN sortKeys ?? groupKeys

END CLASS

END NAMESPACE
