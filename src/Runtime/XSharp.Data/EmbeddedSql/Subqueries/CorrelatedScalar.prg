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
    PRIVATE STATIC METHOD ResolveScalarKeyFieldType(tableName AS STRING, fieldName AS STRING, ;
        derivedTables AS Dictionary<STRING,FoxSelectContext>) AS STRING
        IF Used(tableName)
            RETURN HashJoinFieldType(tableName, fieldName)
        ENDIF
        IF derivedTables != NULL .AND. derivedTables:TryGetValue(tableName, OUT VAR derivedQuery)
            VAR derivedField := InferDerivedTableFieldDefinition(derivedQuery, fieldName)
            IF derivedField != NULL .AND. !String.IsNullOrEmpty(derivedField:TypeCode)
                LOCAL descriptor := derivedField:TypeCode AS STRING
                IF descriptor:Length >= 1
                    RETURN descriptor:Substring(0, 1)
                ENDIF
            ENDIF
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD TryCollectMemoBranchKeys(branch AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, seenOuterKeys AS HashSet<STRING>, ;
        outerValuePlans AS List<SqlExpressionPlan>, outerEvalContext AS SqlExpressionEvaluationContext) AS LOGIC
        IF branch:SelectList:Count != 1 .OR. branch:TableList:Count == 0
            RETURN FALSE
        ENDIF

        VAR correlationKeys := List<SqlEqualityKeyFieldPair>{}
        VAR residualWhere := ExtractCorrelatedKeyEqualities(branch:WhereClause, ;
            branch:TableAliases, outerScope, correlationKeys)
        IF ContainsPotentiallyVolatileExpression(branch:SelectList[0]) .OR. ;
           HasExternalSubqueryDependency(branch:SelectList[0], branch:TableAliases, outerScope, NULL, FALSE, branch) .OR. ;
           ContainsPotentiallyVolatileExpression(branch:HavingClause) .OR. ;
           HasExternalSubqueryDependency(branch:HavingClause, branch:TableAliases, outerScope, NULL, TRUE, branch) .OR. ;
           ContainsPotentiallyVolatileExpression(branch:TopExpression) .OR. ;
           HasExternalSubqueryDependency(branch:TopExpression, branch:TableAliases, outerScope, NULL, FALSE, branch) .OR. ;
           (residualWhere != NULL .AND. ;
            (HasExternalSubqueryDependency(residualWhere, branch:TableAliases, outerScope, NULL, FALSE, branch) .OR. ;
             ContainsInSubqueryExpression(residualWhere) .OR. ;
             ContainsPotentiallyVolatileExpression(residualWhere)))
            RETURN FALSE
        ENDIF
        FOREACH VAR groupItem IN branch:GroupByItems
            IF ContainsPotentiallyVolatileExpression(groupItem) .OR. ;
               HasExternalSubqueryDependency(groupItem, branch:TableAliases, outerScope, NULL, TRUE, branch)
                RETURN FALSE
            ENDIF
        NEXT
        FOREACH VAR joinContext IN branch:Joins
            IF HasExternalSubqueryDependency(joinContext:OnClause, branch:TableAliases, outerScope, NULL, FALSE, branch)
                RETURN FALSE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN branch:OrderByClause
            IF ContainsPotentiallyVolatileExpression(orderItem:Expression) .OR. ;
               HasExternalSubqueryDependency(orderItem:Expression, branch:TableAliases, outerScope, NULL, TRUE, branch)
                RETURN FALSE
            ENDIF
        NEXT

        VAR innerScope := SqlAliasScope{branch:TableAliases}
        FOREACH VAR keyPair IN correlationKeys
            VAR outerField := keyPair:OuterField
            IF !outerScope:AliasScope:TryResolveField(outerField, OUT VAR resolvedOuterTable, OUT VAR _, FALSE) .OR. ;
               !innerScope:TryResolveField(keyPair:InnerField, OUT VAR resolvedInnerTable, OUT VAR _, FALSE)
                RETURN FALSE
            ENDIF
            IF !Used(resolvedOuterTable)
                RETURN FALSE
            ENDIF
            VAR outerFieldType := HashJoinFieldType(resolvedOuterTable, outerField:Name)
            VAR innerFieldType := ResolveScalarKeyFieldType(resolvedInnerTable, keyPair:InnerField:Name, branch:DerivedTables)
            IF !IsSqlEqualityKeyFieldType(outerFieldType) .OR. !IsSqlEqualityKeyFieldType(innerFieldType)
                RETURN FALSE
            ENDIF
            LOCAL outerKeyId := resolvedOuterTable + "." + outerField:Name AS STRING
            IF seenOuterKeys:Add(outerKeyId)
                LOCAL outerValuePlan AS SqlExpressionPlan
                TRY
                    outerValuePlan := SqlExpressionExecutor.CompileValue(outerField, outerEvalContext)
                CATCH failure AS Exception
                    IF SqlIndexHelper.IsFatalOrStorageException(failure)
                        THROW
                    ENDIF
                    RETURN FALSE
                END TRY
                IF outerValuePlan == NULL
                    RETURN FALSE
                ENDIF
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
        VAR outerEvalContext := SqlExpressionEvaluationContext{outerScope:AliasScope, NULL, NULL, NULL, outerScope:NullExtendedTables}

        IF !TryCollectMemoBranchKeys(subquery, outerScope, seenOuterKeys, outerValuePlans, outerEvalContext)
            RETURN NULL
        ENDIF
        FOREACH VAR branch IN subquery:UnionBranches
            IF !TryCollectMemoBranchKeys(branch, outerScope, seenOuterKeys, outerValuePlans, outerEvalContext)
                RETURN NULL
            ENDIF
        NEXT
        IF outerValuePlans:Count < 1
            RETURN NULL
        ENDIF
        RETURN SqlCorrelatedScalarMemo{outerValuePlans, subquery:UnionBranches:Count > 0}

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
            RETURN TryCreateSingleBranchCorrelatedScalarEvaluator(subquery, outerScope, subquery:IsDistinct, TRUE)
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

        LOCAL padCharWidth := 0 AS INT
        IF mergedField != NULL .AND. ;
           String.Equals(mergedField:TypeCode, "C", StringComparison.OrdinalIgnoreCase)
            padCharWidth := mergedField:Width
        ENDIF

        VAR allBranches := List<FoxSelectContext>{subquery:UnionBranches:Count + 1}
        allBranches:Add(subquery)
        allBranches:AddRange(subquery:UnionBranches)

        VAR evaluators := List<SqlCorrelatedScalarEvaluator>{allBranches:Count}
        FOREACH VAR branch IN allBranches
            IF HasSingleBranchExternalReference(branch, outerScope)
                VAR branchEval := TryCreateSingleBranchCorrelatedScalarEvaluator( ;
                    branch, outerScope, deduplicateValues .OR. branch:IsDistinct, FALSE)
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

        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarPlans)
        RETURN SqlCorrelatedScalarEvaluator{evaluators:ToArray(), deduplicateValues, padCharWidth}

    PRIVATE STATIC METHOD TryCreateSingleBranchCorrelatedScalarEvaluator(subquery AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, deduplicateValues AS LOGIC, recordDiagnostic AS LOGIC) AS SqlCorrelatedScalarEvaluator
        IF outerScope == NULL .OR. subquery:SelectList:Count != 1 .OR. subquery:TableList:Count != 1 .OR. ;
           subquery:DerivedTables:Count != 0 .OR. subquery:Joins:Count != 0 .OR. ;
           subquery:GroupByItems:Count != 0 .OR. subquery:HavingClause != NULL .OR. ;
           subquery:OrderByClause:Count != 0 .OR. ;
           subquery:TopExpression != NULL .OR. !String.IsNullOrEmpty(subquery:TopCount)
            RETURN NULL
        ENDIF

        VAR innerTable := (STRING)subquery:TableList[0]
        VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
        IF innerRdd == NULL
            RETURN NULL
        ENDIF

        VAR projExpr := UnwrapParens(subquery:SelectList[0])
        IF projExpr == NULL .OR. ContainsPotentiallyVolatileExpression(projExpr) .OR. ;
           ContainsInSubqueryExpression(projExpr) .OR. ;
           HasExternalSubqueryDependency(projExpr, subquery:TableAliases, outerScope, NULL, FALSE, subquery)
            RETURN NULL
        ENDIF

        LOCAL isAggregate := FALSE AS LOGIC
        LOCAL aggFunction := XTokenType.COUNT AS XTokenType
        LOCAL aggIsStar := FALSE AS LOGIC
        LOCAL aggIsDistinct := FALSE AS LOGIC
        LOCAL valueExpr := projExpr AS SqlExpressionContext
        IF projExpr IS SqlAggregateExpressionContext VAR aggExpr
            aggFunction := aggExpr:FunctionToken:Type
            IF aggFunction != XTokenType.COUNT .AND. aggFunction != XTokenType.CNT .AND. ;
               aggFunction != XTokenType.SUM .AND. aggFunction != XTokenType.AVG .AND. ;
               aggFunction != XTokenType.MIN .AND. aggFunction != XTokenType.MAX
                RETURN NULL
            ENDIF
            IF aggExpr:IsStar .AND. aggFunction != XTokenType.COUNT .AND. aggFunction != XTokenType.CNT
                RETURN NULL
            ENDIF
            isAggregate := TRUE
            aggIsStar := aggExpr:IsStar
            aggIsDistinct := aggExpr:IsDistinct
            valueExpr := IIF(aggIsStar, NULL, aggExpr:Argument)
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

        VAR correlationKeys := List<SqlEqualityKeyFieldPair>{}
        VAR remainder := ExtractCorrelatedKeyEqualities(subquery:WhereClause, ;
            subquery:TableAliases, outerScope, correlationKeys)
        IF correlationKeys:Count < 1 .OR. ;
           (remainder != NULL .AND. ;
            (HasExternalSubqueryDependency(remainder, subquery:TableAliases, outerScope, NULL, FALSE, subquery) .OR. ;
             ContainsInSubqueryExpression(remainder) .OR. ;
             ContainsPotentiallyVolatileExpression(remainder)))
            RETURN NULL
        ENDIF

        VAR outerKeyPlans := BindCorrelatedKeyFields(correlationKeys, subquery:TableAliases, outerScope)
        IF outerKeyPlans == NULL
            RETURN NULL
        ENDIF
        VAR fieldPositions := TryResolveInnerKeyFieldPositions(innerTable, correlationKeys, subquery:TableAliases)
        IF fieldPositions == NULL
            RETURN NULL
        ENDIF

        LOCAL valuePlan := NULL AS SqlExpressionPlan
        IF valueExpr != NULL
            TRY
                valuePlan := SqlExpressionExecutor.CompileValue(valueExpr, ;
                    SqlExpressionEvaluationContext{subquery:TableAliases, NULL, NULL})
            CATCH failure AS Exception
                IF SqlIndexHelper.IsFatalOrStorageException(failure)
                    THROW
                ENDIF
                RETURN NULL
            END TRY
            IF valuePlan == NULL
                RETURN NULL
            ENDIF
        ENDIF

        LOCAL keyCount := correlationKeys:Count AS INT
        VAR values := Dictionary<USUAL[], USUAL>{SqlEqualityKeyComparer{}}
        LOCAL multiRowKeys := NULL AS HashSet<USUAL[]>
        LOCAL defaultValue := SqlValue.NullValue AS USUAL

        IF isAggregate
            IF aggFunction == XTokenType.COUNT .OR. aggFunction == XTokenType.CNT
                defaultValue := 0
            ENDIF
            VAR states := Dictionary<USUAL[], SqlAggregateState>{SqlEqualityKeyComparer{}}
            VAR isCurrency := IsCurrencyAggregate(aggFunction, valueExpr, subquery:TableAliases, subquery:DerivedTables)
            TRY
                ScanInnerTableForCorrelation(innerTable, subquery:TableAliases, remainder, fieldPositions, ;
                    { rowValues => AccumulateCorrelatedScalarAggregate(rowValues, keyCount, ;
                        aggFunction, aggIsDistinct, aggIsStar, isCurrency, valuePlan, states) })
            CATCH AS OverflowException WHEN isCurrency
                // An outer row may never probe the overflowing group.
                RETURN NULL
            END TRY
            FOREACH VAR entry IN states
                values[entry:Key] := FinalizeAggregateState(entry:Value, TRUE)
            NEXT
        ELSE
            ScanInnerTableForCorrelation(innerTable, subquery:TableAliases, remainder, fieldPositions, ;
                { rowValues => AccumulateCorrelatedScalarValue(rowValues, keyCount, valuePlan, deduplicateValues, values, REF multiRowKeys) })
        ENDIF

        LOCAL isCardinalitySafe := isAggregate .OR. multiRowKeys == NULL AS LOGIC
        IF recordDiagnostic
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarPlans)
        ENDIF
        RETURN SqlCorrelatedScalarEvaluator{SqlCorrelatedKeyProbe{outerKeyPlans}, values, multiRowKeys, defaultValue, isCardinalitySafe, isAggregate}

    PRIVATE STATIC METHOD AccumulateCorrelatedScalarAggregate(rowValues AS USUAL[], keyCount AS INT, ;
        aggFunction AS XTokenType, aggIsDistinct AS LOGIC, aggIsStar AS LOGIC, isCurrency AS LOGIC, ;
        valuePlan AS SqlExpressionPlan, states AS Dictionary<USUAL[], SqlAggregateState>) AS VOID
        FOR LOCAL index := 1 AS INT TO keyCount
            IF rowValues[index]:IsNull
                RETURN
            ENDIF
        NEXT
        IF !states:TryGetValue(rowValues, OUT VAR state)
            IF !CopyCorrelationKey(rowValues, keyCount, OUT VAR keyCopy)
                RETURN
            ENDIF
            state := SqlAggregateState{aggFunction, aggIsDistinct, isCurrency}
            states[keyCopy] := state
        ENDIF
        LOCAL val := NIL AS USUAL
        IF !aggIsStar
            val := valuePlan:Value()
        ENDIF
        UpdateAggregate(state, val, aggIsStar)
        RETURN

    PRIVATE STATIC METHOD AccumulateCorrelatedScalarValue(rowValues AS USUAL[], keyCount AS INT, ;
        valuePlan AS SqlExpressionPlan, deduplicateValues AS LOGIC, values AS Dictionary<USUAL[], USUAL>, ;
        multiRowKeys REF HashSet<USUAL[]>) AS VOID
        FOR LOCAL index := 1 AS INT TO keyCount
            IF rowValues[index]:IsNull
                RETURN
            ENDIF
        NEXT
        IF multiRowKeys != NULL .AND. multiRowKeys:Contains(rowValues)
            RETURN
        ENDIF
        IF values:TryGetValue(rowValues, OUT VAR existingValue)
            IF deduplicateValues
                VAR nextVal := NormalizeInMemorySubqueryValue(valuePlan:Value())
                IF SqlEqualityValueComparer.Instance:Equals(existingValue, nextVal)
                    RETURN
                ENDIF
            ENDIF
            IF multiRowKeys == NULL
                multiRowKeys := HashSet<USUAL[]>{SqlEqualityKeyComparer{}}
            ENDIF
            IF CopyCorrelationKey(rowValues, keyCount, OUT VAR dupKey)
                multiRowKeys:Add(dupKey)
            ENDIF
            RETURN
        ENDIF
        IF CopyCorrelationKey(rowValues, keyCount, OUT VAR keyCopy)
            values[keyCopy] := NormalizeInMemorySubqueryValue(valuePlan:Value())
        ENDIF
        RETURN

END CLASS
END NAMESPACE
