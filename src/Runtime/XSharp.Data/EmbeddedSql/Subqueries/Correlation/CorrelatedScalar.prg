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

INTERNAL SEALED CLASS SqlCorrelationAggregate
    INTERNAL Expression AS SqlSubqueryExpressionContext
    INTERNAL Aggregate AS SqlAggregateExpressionContext
    INTERNAL Input AS SqlExpressionPlan
    INTERNAL Definition AS SqlFieldDefinition
    INTERNAL Evaluator AS SqlCorrelatedScalarEvaluator
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    // A NULL-key shortcut must not hide a conversion error in another comparison.
    PRIVATE STATIC METHOD CanMemoizeCorrelationKey(pair AS SqlEqualityKeyFieldPair, ;
        derivedTables AS Dictionary<STRING,FoxSelectContext>) AS LOGIC
        IF Used(pair:InnerTable)
            RETURN pair:Compatible
        ENDIF
        IF derivedTables == NULL .OR. !derivedTables:TryGetValue(pair:InnerTable, OUT VAR derivedQuery) .OR. ;
           !SqlKeySemantics.TryGetFieldMetadata(pair:OuterTable, pair:OuterField:Name, OUT VAR outerType, OUT VAR outerLength)
            RETURN FALSE
        ENDIF
        VAR field := InferDerivedTableFieldDefinition(derivedQuery, pair:InnerField:Name)
        RETURN field != NULL .AND. SqlKeySemantics.TypesCompatible(outerType, outerLength, field:TypeCode, field:Width)

    // Only explicit SQL aliases are independent of live field lookup and work-area names.
    PRIVATE STATIC METHOD HasDynamicMemoReference(expression AS SqlExpressionContext, ;
        branch AS FoxSelectContext, outerScope AS SqlCorrelationScope) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlNameExpressionContext VAR field
            RETURN String.IsNullOrEmpty(field:Table) .OR. ;
                (!branch:TableAliases:ContainsKey(field:Table) .AND. !outerScope:OwnAliases:ContainsKey(field:Table))
        ENDIF
        IF expression IS SqlWildcardExpressionContext .OR. expression IS SqlSubqueryExpressionContext
            RETURN TRUE
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. HasDynamicMemoReference(child, branch, outerScope) })
        RETURN found

    PRIVATE STATIC METHOD TryCollectMemoBranchKeys(branch AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, seenOuterKeys AS HashSet<STRING>, ;
        outerValuePlans AS List<SqlExpressionPlan>, outerEvalContext AS SqlExpressionEvaluationContext, ;
        stableReferences REF LOGIC, residualWhere OUT SqlExpressionContext) AS LOGIC
        residualWhere := NULL
        IF branch:SelectList:Count != 1 .OR. branch:TableList:Count == 0
            RETURN FALSE
        ENDIF

        VAR correlationKeys := List<SqlEqualityKeyFieldPair>{}
        residualWhere := ExtractCorrelatedKeyEqualities(branch:WhereClause, ;
            branch:TableAliases, outerScope, correlationKeys)
        IF HasSingleBranchExternalReference(branch, outerScope, residualWhere)
            RETURN FALSE
        ELSEIF correlationKeys:Count == 0
            stableReferences := FALSE
            RETURN TRUE
        ENDIF

        outerEvalContext:DirectFieldScope := IIF(CanBindSubqueryFields(outerScope, branch), outerScope:AliasScope, NULL)
        stableReferences := stableReferences .AND. outerEvalContext:DirectFieldScope != NULL .AND. ;
            branch:DerivedTables:Count == 0 .AND. !SqlBranchExpressions.Any(branch, branch:WhereClause, ;
                { expr, allowAliases => HasDynamicMemoReference(expr, branch, outerScope) })
        FOREACH VAR keyPair IN correlationKeys
            IF !CanMemoizeCorrelationKey(keyPair, branch:DerivedTables)
                RETURN FALSE
            ENDIF
            VAR outerField := keyPair:OuterField
            LOCAL outerKeyId := keyPair:OuterTable + "." + outerField:Name AS STRING
            IF seenOuterKeys:Add(outerKeyId)
                IF !SqlExpressionExecutor.TryCompileValue(outerField, outerEvalContext, OUT VAR outerValuePlan)
                    RETURN FALSE
                ENDIF
                stableReferences := stableReferences .AND. outerValuePlan:Kind == SqlExpressionPlanKind.FieldRef
                outerValuePlans:Add(outerValuePlan)
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD TryCreateCorrelatedScalarMemo(subquery AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope) AS SqlCorrelatedScalarMemo
        IF outerScope == NULL .OR. subquery:SelectList:Count != 1 .OR. subquery:TableList:Count == 0
            RETURN NULL
        ENDIF

        VAR seenOuterKeys := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        VAR outerValuePlans := List<SqlExpressionPlan>{}
        VAR outerEvalContext := SqlExpressionEvaluationContext{outerScope:AliasScope, NULL, NULL, outerScope:NullExtendedTables}

        VAR stableReferences := TRUE
        IF !TryCollectMemoBranchKeys(subquery, outerScope, seenOuterKeys, outerValuePlans, outerEvalContext, ;
            REF stableReferences, OUT VAR remainder)
            RETURN NULL
        ENDIF
        FOREACH VAR branch IN subquery:UnionBranches
            IF !TryCollectMemoBranchKeys(branch, outerScope, seenOuterKeys, outerValuePlans, outerEvalContext, ;
                REF stableReferences, OUT VAR _)
                RETURN NULL
            ENDIF
        NEXT
        IF outerValuePlans:Count < 1
            RETURN NULL
        ENDIF
        VAR memo := SqlCorrelatedScalarMemo{outerValuePlans, subquery:UnionBranches:Count > 0}
        memo:ValidatedScope := IIF(stableReferences, outerScope, NULL)
        memo:CanShortcutNull := TryGetNullKeyValue(subquery, outerScope, remainder, OUT memo:NullKeyValue)
        RETURN memo

    // A NULL equality key cannot match, but the join and the rest of WHERE
    // still execute. Derived sources can also fail while being materialized.
    PRIVATE STATIC METHOD TryGetNullKeyValue(query AS FoxSelectContext, outerScope AS SqlCorrelationScope, ;
        remainder AS SqlExpressionContext, value OUT USUAL) AS LOGIC
        value := NULL
        IF query:GroupByItems:Count != 0 .OR. query:HavingClause != NULL .OR. ;
           query:TopExpression != NULL .OR. !String.IsNullOrEmpty(query:TopCount) .OR. query:UnionBranches:Count != 0 .OR. ;
           query:SourceBufferingExpressions:Any({ expr => expr != NULL })
            RETURN FALSE
        ENDIF
        FOREACH VAR derived IN query:DerivedTables:Values
            IF !IsSimpleInMemorySubquery(derived, SqlInMemorySubqueryKind.Scalar) .OR. ;
               !CanSkipMaterializedExistsProjection(derived) .OR. !CanSkipPredicate(derived:WhereClause, SqlAliasScope{derived:TableAliases}) .OR. ;
               derived:SourceBufferingExpressions:Any({ expr => expr != NULL })
                RETURN FALSE
            ENDIF
        NEXT
        VAR aliases := SqlAliasScope{query:TableAliases, outerScope:AliasScope}
        IF !CanSkipPredicate(remainder, aliases) .OR. !HasSafeJoinPredicates(query, aliases, query:TableList:Count > 2)
            RETURN FALSE
        ENDIF
        VAR projection := SqlExpressionContext.Unwrap(query:SelectList[0])
        IF projection IS SqlAggregateExpressionContext VAR agg
            VAR fn := agg:FunctionToken:Type
            IF SqlAggregateState.IsCount(fn)
                value := 0
                RETURN TRUE
            ENDIF
            RETURN fn == XTokenType.SUM .OR. fn == XTokenType.AVG .OR. fn == XTokenType.MIN .OR. fn == XTokenType.MAX
        ENDIF
        VAR aggregates := List<SqlAggregateExpressionContext>{}
        CollectAggregates(projection, aggregates)
        RETURN aggregates:Count == 0

    PRIVATE STATIC METHOD TryEvaluateUncorrelatedScalarBranch(branch AS FoxSelectContext, ;
        deduplicateValues AS LOGIC, evaluator OUT SqlCorrelatedScalarEvaluator) AS LOGIC
        evaluator := NULL
        IF branch == NULL .OR. branch:SelectList:Count != 1
            RETURN FALSE
        ENDIF
        VAR aggregates := List<SqlAggregateExpressionContext>{}
        CollectAggregates(branch:SelectList[0], aggregates)
        VAR tempResult := SqlSubqueryResult{}
        IF aggregates:Count > 0
            IF !TryExecuteSimpleSubqueryInMemory(branch, SqlInMemorySubqueryKind.Scalar, NULL, FALSE, tempResult, TRUE)
                RETURN FALSE
            ENDIF
            evaluator := SqlCorrelatedScalarEvaluator{TRUE, tempResult:Value, FALSE}
            RETURN TRUE
        ENDIF

        // Collect every projected row so the UNION can decide cardinality after duplicate removal.
        tempResult:ResultFieldDefinition := InferScalarProjectionFieldDefinition(branch:SelectList[0], branch:TableAliases, branch:DerivedTables)
        IF !TryExecuteSimpleSubqueryInMemory(branch, SqlInMemorySubqueryKind.ValueList, NULL, FALSE, tempResult, TRUE)
            RETURN FALSE
        ENDIF
        VAR values := tempResult:Values
        IF values == NULL .OR. values:Count == 0
            evaluator := SqlCorrelatedScalarEvaluator{FALSE, SqlValue.NullValue, FALSE}
            RETURN TRUE
        ENDIF
        LOCAL effectiveDedupe := deduplicateValues .OR. branch:IsDistinct AS LOGIC
        LOCAL firstVal := values[0] AS USUAL
        LOCAL multiRow := FALSE AS LOGIC
        IF values:Count > 1
            IF !effectiveDedupe
                multiRow := TRUE
            ELSE
                FOR LOCAL i := 1 AS INT TO values:Count - 1
                    IF !SqlEqualityValueComparer.Instance:Equals(firstVal, values[i])
                        multiRow := TRUE
                        EXIT
                    ENDIF
                NEXT
            ENDIF
        ENDIF
        evaluator := SqlCorrelatedScalarEvaluator{TRUE, firstVal, multiRow}
        RETURN TRUE

    PRIVATE STATIC METHOD TryCreateCorrelatedScalarEvaluator(subquery AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope) AS SqlCorrelatedScalarEvaluator
        IF outerScope == NULL
            RETURN NULL
        ENDIF
        IF subquery:UnionBranches:Count == 0
            RETURN TryCreateSingleBranchCorrelatedScalarEvaluator(subquery, outerScope, subquery:IsDistinct, ;
                outerScope:CanProbeCorrelation)
        ENDIF

        IF subquery:OrderByClause:Count != 0 .OR. subquery:TopExpression != NULL .OR. ;
           !String.IsNullOrEmpty(subquery:TopCount)
            RETURN NULL
        ENDIF

        // Pure UNION (all FALSE) deduplicates equal values; pure UNION ALL (all TRUE)
        // preserves duplicates. Mixed UNION / UNION ALL falls through to memoization.
        LOCAL firstUnionAll := subquery:UnionAll[0] AS LOGIC
        FOR LOCAL i := 1 AS INT TO subquery:UnionAll:Count - 1
            IF subquery:UnionAll[i] != firstUnionAll
                RETURN NULL
            ENDIF
        NEXT
        LOCAL deduplicateValues := !firstUnionAll AS LOGIC

        IF !AreUnionBranchSchemasCompatible(subquery, outerScope, TRUE, OUT VAR mergedField)
            RETURN NULL
        ENDIF

        VAR evaluators := List<SqlCorrelatedScalarEvaluator>{subquery:UnionBranches:Count + 1}
        FOR VAR branchIndex := 0 TO subquery:UnionBranches:Count
            VAR branch := UnionBranchAt(subquery, branchIndex)
            IF HasSingleBranchExternalReference(branch, outerScope, branch:WhereClause)
                VAR branchEval := TryCreateSingleBranchCorrelatedScalarEvaluator( ;
                    branch, outerScope, deduplicateValues .OR. branch:IsDistinct)
                IF branchEval == NULL
                    RETURN NULL
                ENDIF
                evaluators:Add(branchEval)
            ELSE
                IF !TryEvaluateUncorrelatedScalarBranch(branch, deduplicateValues, OUT VAR staticEval)
                    RETURN NULL
                ENDIF
                evaluators:Add(staticEval)
            ENDIF
        NEXT

        RETURN SqlCorrelatedScalarEvaluator{evaluators:ToArray(), deduplicateValues, mergedField}

    // Only adjacent, independently valid scalar aggregates over the same physical
    // sources can share a scan. Keep indexed probes and their candidate cache intact.
    PRIVATE STATIC METHOD TryPrepareSharedAggregates(query AS FoxSelectContext, start AS INT, scope AS SqlCorrelationScope, ;
        results AS SqlSubqueryResultStore, nextStart OUT INT) AS LOGIC
        nextStart := start + 1
        IF query:UnionBranches:Count != 0
            RETURN FALSE
        ENDIF
        VAR outer := SqlWorkarea.TryGetRdd(query:TableList[0])
        LOCAL inner := NULL AS IRdd
        VAR scan := SqlCorrelationScan{}
        VAR items := List<SqlCorrelationAggregate>{}
        VAR aggregates := List<SqlAggregateExpressionContext>{}
        FOR VAR i := start TO query:SelectList:Count - 1
            IF !(SqlExpressionContext.Unwrap(query:SelectList[i]) IS SqlSubqueryExpressionContext VAR expression) .OR. ;
               !expression:IsScalar() .OR. results:TryGet(expression, OUT VAR _)
                EXIT
            ENDIF
            VAR branch := expression:Subquery
            VAR source := ScalarBranchSource(branch)
            IF source == NULL .OR. branch:IsDistinct .OR. branch:UnionBranches:Count > 0 .OR. ;
               !(SqlExpressionContext.Unwrap(branch:SelectList[0]) IS SqlAggregateExpressionContext VAR aggregate) .OR. ;
               aggregate:IsDistinct .OR. !SqlAggregateState.IsSupported(aggregate:FunctionToken:Type) .OR. ;
               (aggregate:IsStar .AND. !SqlAggregateState.IsCount(aggregate:FunctionToken:Type))
                EXIT
            ENDIF
            IF inner == NULL
                IF !SqlSourceStability.IsBuiltinDbf(source) .OR. !SqlSourceStability.IsBuiltinDbf(outer) .OR. !StableCorrelationSources(outer, source) .OR. ;
                   SqlIndexHelper.GetOrderIntDirect(source, DBOI_ORDERCOUNT) != 0 .OR. IsAggregateSelect(query)
                    RETURN FALSE
                ENDIF
                inner := source
            ELSEIF !Object.ReferenceEquals(source, inner)
                EXIT
            ENDIF
            IF !HasStableQueryExpressions(branch) .OR. !HasExternalSubqueryReference(branch, scope) .OR. ;
               HasExternalSubqueryDependency(aggregate, branch:TableAliases, scope, NULL, FALSE, branch) .OR. ;
               !TryBindCorrelation(branch, scope, FALSE, OUT VAR bound) .OR. bound:Remainder != NULL .OR. ;
               bound:DirectScope == NULL .OR. !SameCorrelationKeys(scan, bound, outer)
                EXIT
            ENDIF
            VAR item := SqlCorrelationAggregate{}{Aggregate := aggregate}
            IF !aggregate:IsStar .AND. !IsLiteralCount(aggregate)
                item:Input := SqlFieldBinding.BindSelectField(aggregate:Argument, bound:DirectScope)
                IF item:Input == NULL .OR. !Object.ReferenceEquals(item:Input:FieldRdd, inner) .OR. ;
                   (SqlAggregateState.IsTotal(aggregate:FunctionToken:Type) .AND. ;
                    !SqlKeySemantics.IsNumeric(inner:GetField((INT)item:Input:FieldPosition):FieldTypeStr))
                    EXIT
                ENDIF
            ENDIF
            // A later invalid projection belongs to normal preparation, in source order.
            TRY
                ValidateSubqueryReferences(branch, scope)
                item:Definition := InferCorrelatedScalarResultFieldDefinition(branch, scope)
                IF !CanBypassSubqueryStorage(aggregate, item:Definition, branch:TableAliases)
                    EXIT
                ENDIF
            CATCH failure AS Exception WHEN !SqlErrors.IsFatalOrStorageException(failure)
                EXIT
            END TRY
            IF items:Count == 0
                scan := bound
            ENDIF
            item:Expression := expression
            items:Add(item)
            aggregates:Add(aggregate)
        NEXT
        IF items:Count < 2
            RETURN FALSE
        ENDIF
        // Do not retry overlapping suffixes of a failed scan.
        nextStart := start + items:Count
        RETURN BuildSharedAggregates(items, scan, inner, SqlSelectAggregationContext{aggregates}, results)

    PRIVATE STATIC METHOD BuildSharedAggregates(items AS List<SqlCorrelationAggregate>, scan AS SqlCorrelationScan, inner AS IRdd, ;
        context AS SqlSelectAggregationContext, results AS SqlSubqueryResultStore) AS LOGIC
        FOR VAR i := 1 TO items:Count
            VAR item := items[i - 1]
            VAR branch := item:Expression:Subquery
            IF item:Input != NULL
                context:SetInput(i, item:Input)
            ENDIF
            context:CurrencyAggregates[i] := IsCurrencyAggregate(item:Aggregate:FunctionToken:Type, ;
                item:Aggregate:Argument, branch:TableAliases, branch:DerivedTables)
        NEXT
        context:ShareFieldInputs()
        PrepareGroupedCounts(context, inner)
        TRY
            ScanInnerTableForCorrelation(items[0]:Expression:Subquery, scan, ;
                { key => context:GetGroup(key):AddRow(context) })
            FOREACH VAR item IN items
                VAR slot := context:AggregateIndexMap[item:Aggregate]
                VAR kind := item:Aggregate:FunctionToken:Type
                VAR conversion := SqlSelectProjection.ProjectionConversion(item:Aggregate, item:Definition)
                VAR values := Dictionary<USUAL[], USUAL>{context:Groups:Count, SqlEqualityKeyComparer{}}
                FOREACH VAR group IN context:Groups
                    values:Add(group:KeyValues, SqlSelectProjection.ConvertValue(group:Value(slot, kind), conversion))
                NEXT
                LOCAL missing := IIF(SqlAggregateState.IsCount(kind), (USUAL)0, SqlValue.NullValue) AS USUAL
                item:Evaluator := SqlCorrelatedScalarEvaluator{SqlCorrelatedKeyProbe{scan:KeyPlans}, values, NULL, missing, TRUE, TRUE}
            NEXT
        CATCH failure AS Exception WHEN IsSubqueryCalculationError(failure)
            // Individual preparation delays errors for keys the outer query never visits.
            RETURN FALSE
        END TRY

        FOREACH VAR item IN items
            VAR result := results:GetOrCreate(item:Expression)
            result:ResultFieldDefinition := item:Definition
            result:ScalarEvaluator := item:Evaluator
            result:IsPrepared := TRUE
        NEXT
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.SharedCorrelationScans)
        System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.CorrelatedScalarPlans, items:Count)
        RETURN TRUE

    PRIVATE STATIC METHOD SameCorrelationKeys(first AS SqlCorrelationScan, nextScan AS SqlCorrelationScan, outer AS IRdd) AS LOGIC
        IF first:KeyPlans != NULL .AND. first:KeyPlans:Count != nextScan:KeyPlans:Count
            RETURN FALSE
        ENDIF
        FOR VAR i := 0 TO nextScan:KeyPlans:Count - 1
            VAR key := nextScan:KeyPlans[i]
            IF key:Kind != SqlExpressionPlanKind.FieldRef .OR. !Object.ReferenceEquals(key:FieldRdd, outer) .OR. ;
               (first:KeyPlans != NULL .AND. (first:Positions[i + 1] != nextScan:Positions[i + 1] .OR. ;
                first:KeyPlans[i]:FieldPosition != key:FieldPosition))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD ScalarBranchSource(subquery AS FoxSelectContext) AS IRdd
        IF subquery:SelectList:Count != 1 .OR. subquery:TableList:Count != 1 .OR. ;
           subquery:DerivedTables:Count != 0 .OR. subquery:Joins:Count != 0 .OR. ;
           subquery:GroupByItems:Count != 0 .OR. subquery:HavingClause != NULL .OR. ;
           subquery:OrderByClause:Count != 0 .OR. ;
           subquery:TopExpression != NULL .OR. !String.IsNullOrEmpty(subquery:TopCount)
            RETURN NULL
        ENDIF

        RETURN SqlWorkarea.TryGetRdd(subquery:TableList[0])

    PRIVATE STATIC METHOD TryCreateSingleBranchCorrelatedScalarEvaluator(subquery AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, deduplicateValues AS LOGIC, allowProbe := FALSE AS LOGIC) AS SqlCorrelatedScalarEvaluator
        VAR innerRdd := ScalarBranchSource(subquery)
        IF outerScope == NULL .OR. innerRdd == NULL
            RETURN NULL
        ENDIF
        VAR innerTable := (STRING)subquery:TableList[0]
        VAR projExpr := SqlExpressionContext.Unwrap(subquery:SelectList[0])
        IF projExpr == NULL .OR. ;
           HasExternalSubqueryDependency(projExpr, subquery:TableAliases, outerScope, NULL, FALSE, subquery)
            RETURN NULL
        ENDIF

        LOCAL isAggregate := FALSE AS LOGIC
        LOCAL aggFunction := XTokenType.COUNT AS XTokenType
        LOCAL countRows := FALSE AS LOGIC
        LOCAL aggIsDistinct := FALSE AS LOGIC
        LOCAL valueExpr := projExpr AS SqlExpressionContext
        IF projExpr IS SqlAggregateExpressionContext VAR aggExpr
            aggFunction := aggExpr:FunctionToken:Type
            IF !SqlAggregateState.IsSupported(aggFunction) .OR. (aggExpr:IsStar .AND. !SqlAggregateState.IsCount(aggFunction))
                RETURN NULL
            ENDIF
            isAggregate := TRUE
            // Without a tag, updating a count in the lookup costs a second key comparison per match.
            countRows := aggExpr:IsStar .OR. (allowProbe .AND. IsLiteralCount(aggExpr) .AND. ;
                CanBindSubqueryFields(outerScope, subquery) .AND. SqlIndexHelper.GetOrderIntDirect(innerRdd, DBOI_ORDERCOUNT) > 0)
            aggIsDistinct := aggExpr:IsDistinct
            valueExpr := IIF(countRows, NULL, aggExpr:Argument)
        ELSE
            VAR nestedAggregates := List<SqlAggregateExpressionContext>{}
            CollectAggregates(projExpr, nestedAggregates)
            IF nestedAggregates:Count > 0
                // Compound expressions like COUNT(*) + 1 stay on memoization / in-memory.
                RETURN NULL
            ENDIF
        ENDIF

        IF valueExpr != NULL .AND. !AreInnerScalarExpressionFieldsValid(valueExpr, subquery:TableAliases, innerTable, innerRdd)
            RETURN NULL
        ENDIF

        VAR countField := FALSE
        IF allowProbe .AND. valueExpr != NULL
            VAR field := SqlFieldBinding.EarlyExitField(valueExpr, SqlAliasScope{subquery:TableAliases}, TRUE)
            allowProbe := field != NULL
            countField := allowProbe .AND. isAggregate .AND. SqlAggregateState.IsCount(aggFunction) .AND. CanCountField(field)
        ENDIF
        IF !TryBindCorrelation(subquery, outerScope, allowProbe, OUT VAR scan)
            RETURN NULL
        ENDIF

        // WHERE checks scalar cardinality before evaluating even a leading false conjunct.
        VAR directCount := (countRows .OR. countField) .AND. !aggIsDistinct .AND. scan:Remainder == NULL
        scan:UseOuterFilter := outerScope:OutputQuery != NULL .OR. countRows .OR. directCount

        LOCAL valuePlan := NULL AS SqlExpressionPlan
        IF valueExpr != NULL .AND. !SqlExpressionExecutor.TryCompileValue(valueExpr, ;
            SqlExpressionEvaluationContext{subquery:TableAliases}{DirectFieldScope := scan:DirectScope}, OUT valuePlan)
            RETURN NULL
        ENDIF

        IF !isAggregate
            valuePlan:ValidateProjection()
        ENDIF
        VAR values := Dictionary<USUAL[], USUAL>{SqlEqualityKeyComparer{}}
        LOCAL multiRowKeys := NULL AS HashSet<USUAL[]>
        LOCAL defaultValue := SqlValue.NullValue AS USUAL

        IF isAggregate .AND. SqlAggregateState.IsCount(aggFunction)
            defaultValue := 0
        ENDIF
        LOCAL conversion := NULL AS SqlFieldDefinition
        IF !isAggregate .OR. !SqlAggregateState.IsCount(aggFunction)
            VAR field := InferScalarProjectionFieldDefinition(projExpr, subquery:TableAliases, subquery:DerivedTables)
            IF !CanBypassSubqueryStorage(projExpr, field, subquery:TableAliases)
                RETURN NULL
            ENDIF
            conversion := SqlSelectProjection.ProjectionConversion(projExpr, SubqueryOutputField(projExpr, field))
        ENDIF
        IF directCount
            // A successful CDX count fills this same map and bypasses the row callback.
            scan:Counts := values
            ScanInnerTableForCorrelation(subquery, scan, { row => AccumulateCorrelationCount(row, values, valuePlan) })
        ELSEIF isAggregate
            VAR states := Dictionary<USUAL[], SqlAggregateState>{SqlEqualityKeyComparer{}}
            VAR isCurrency := IsCurrencyAggregate(aggFunction, valueExpr, subquery:TableAliases, subquery:DerivedTables)
            ScanInnerTableForCorrelation(subquery, scan, ;
                { rowValues => AccumulateCorrelatedScalarAggregate(rowValues, ;
                    aggFunction, aggIsDistinct, countRows, isCurrency, valuePlan, states) })
            FOREACH VAR entry IN states
                values[entry:Key] := SqlSelectProjection.ConvertValue(entry:Value:Result(TRUE, aggFunction), conversion)
            NEXT
        ELSE
            ScanInnerTableForCorrelation(subquery, scan, ;
                { rowValues => AccumulateCorrelatedScalarValue(rowValues, valuePlan, conversion, deduplicateValues, values, REF multiRowKeys) })
        ENDIF

        LOCAL isCardinalitySafe := isAggregate .OR. multiRowKeys == NULL AS LOGIC
        RETURN SqlCorrelatedScalarEvaluator{SqlCorrelatedKeyProbe{scan:KeyPlans}, values, multiRowKeys, defaultValue, isCardinalitySafe, isAggregate}

    PRIVATE STATIC METHOD AccumulateCorrelationCount(key AS USUAL[], counts AS Dictionary<USUAL[], USUAL>, ;
        field AS SqlExpressionPlan) AS VOID
        IF field != NULL
            VAR value := field:Value()
            IF IsNil(value) .OR. value:IsNull
                RETURN
            ENDIF
        ENDIF
        IF counts:TryGetValue(key, OUT VAR count)
            counts[key] := (LONG)count + 1
        ELSE
            counts:Add((USUAL[])key:Clone(), 1)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD AccumulateCorrelatedScalarAggregate(rowValues AS USUAL[], ;
        aggFunction AS XTokenType, aggIsDistinct AS LOGIC, countRows AS LOGIC, isCurrency AS LOGIC, ;
        valuePlan AS SqlExpressionPlan, states AS Dictionary<USUAL[], SqlAggregateState>) AS VOID
        IF !states:TryGetValue(rowValues, OUT VAR state)
            state := SqlAggregateState{aggFunction, aggIsDistinct, isCurrency}
            states:Add((USUAL[])rowValues:Clone(), state)
        ENDIF
        LOCAL val := NIL AS USUAL
        IF !countRows
            val := valuePlan:Value()
        ENDIF
        state:Add(val, countRows)
        RETURN

    PRIVATE STATIC METHOD AccumulateCorrelatedScalarValue(rowValues AS USUAL[], ;
        valuePlan AS SqlExpressionPlan, conversion AS SqlFieldDefinition, deduplicateValues AS LOGIC, ;
        values AS Dictionary<USUAL[], USUAL>, ;
        multiRowKeys REF HashSet<USUAL[]>) AS VOID
        // The ordinary scan evaluates all projections before reporting cardinality.
        VAR nextVal := NormalizeInMemorySubqueryValue(SqlSelectProjection.ConvertValue(valuePlan:Value(), conversion))
        IF multiRowKeys != NULL .AND. multiRowKeys:Contains(rowValues)
            RETURN
        ENDIF
        IF values:TryGetValue(rowValues, OUT VAR existingValue)
            IF deduplicateValues .AND. SqlEqualityValueComparer.Instance:Equals(existingValue, nextVal)
                RETURN
            ENDIF
            IF multiRowKeys == NULL
                multiRowKeys := HashSet<USUAL[]>{SqlEqualityKeyComparer{}}
            ENDIF
            multiRowKeys:Add((USUAL[])rowValues:Clone())
            RETURN
        ENDIF
        values:Add((USUAL[])rowValues:Clone(), nextVal)
        RETURN

END CLASS
END NAMESPACE
