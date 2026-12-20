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
    PRIVATE STATIC METHOD TryCreateCorrelatedExistsEvaluator(query AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope) AS SqlCorrelatedExistsEvaluator
        IF outerScope == NULL
            RETURN NULL
        ENDIF
        IF (query:IsDistinct .OR. query:GroupByItems:Count > 0 .OR. query:UnionBranches:Count > 0) .AND. ;
           (!CanSkipMaterializedExistsProjection(query) .OR. ;
            query:UnionBranches:Any({ branch => !CanSkipMaterializedExistsProjection(branch) }))
            RETURN NULL
        ENDIF
        IF query:UnionBranches:Count == 0
            RETURN TryCreateSingleBranchCorrelatedExistsEvaluator(query, outerScope, TRUE)
        ENDIF

        IF !AreUnionBranchSchemasCompatible(query, outerScope, FALSE, OUT VAR _)
            RETURN NULL
        ENDIF

        VAR allBranches := List<FoxSelectContext>{query:UnionBranches:Count + 1}
        allBranches:Add(query)
        allBranches:AddRange(query:UnionBranches)

        VAR evaluators := List<SqlCorrelatedExistsEvaluator>{allBranches:Count}
        LOCAL alwaysTrue := FALSE AS LOGIC
        FOREACH VAR branch IN allBranches
            IF HasSingleBranchExternalReference(branch, outerScope, branch:WhereClause)
                VAR branchEval := TryCreateSingleBranchCorrelatedExistsEvaluator(branch, outerScope, FALSE)
                IF branchEval == NULL
                    RETURN NULL
                ENDIF
                evaluators:Add(branchEval)
            ELSE
                VAR tempResult := SqlSubqueryResult{}
                IF !TryExecuteSimpleSubqueryInMemory(branch, SqlInMemorySubqueryKind.Exists, NULL, FALSE, tempResult, TRUE)
                    RETURN NULL
                ENDIF
                IF tempResult:HasRows
                    alwaysTrue := TRUE
                ENDIF
            ENDIF
        NEXT

        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedExistsPlans)
        IF alwaysTrue
            RETURN SqlCorrelatedExistsEvaluator{TRUE}
        ENDIF
        IF evaluators:Count == 1
            RETURN evaluators[0]
        ENDIF
        RETURN SqlCorrelatedExistsEvaluator{evaluators:ToArray()}

    PRIVATE STATIC METHOD TryCreateSingleBranchCorrelatedExistsEvaluator(query AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, recordDiagnostic AS LOGIC) AS SqlCorrelatedExistsEvaluator
        IF outerScope == NULL .OR. query:TableList:Count != 1 .OR. query:DerivedTables:Count != 0 .OR. ;
           query:Joins:Count != 0 .OR. query:HavingClause != NULL .OR. ;
           query:OrderByClause:Count != 0 .OR. ;
           query:TopExpression != NULL .OR. !String.IsNullOrEmpty(query:TopCount) .OR. ;
           query:SelectList:Any({ item => SqlExpressionAnalysis.Analyze(item):ContainsSubquery .OR. ;
               HasExternalSubqueryDependency(item, query:TableAliases, outerScope, NULL, FALSE, query) })
            RETURN NULL
        ENDIF
        VAR innerTable := (STRING)query:TableList[0]
        IF !Used(innerTable)
            RETURN NULL
        ENDIF
        IF query:GroupByItems:Count > 0
            FOREACH VAR groupItem IN query:GroupByItems
                IF HasExternalSubqueryDependency(groupItem, query:TableAliases, outerScope, NULL, TRUE, query)
                    RETURN NULL
                ENDIF
            NEXT
            IF !TryCollectSimpleGroupColumns(query, innerTable, OUT VAR groupColumns)
                RETURN NULL
            ENDIF
            FOREACH VAR item IN query:SelectList
                IF UnwrapParens(item) IS SqlNameExpressionContext VAR field .AND. !groupColumns:Contains(field:Name)
                    RETURN NULL
                ENDIF
            NEXT
        ENDIF

        VAR keyPairs := List<SqlEqualityKeyFieldPair>{}
        VAR remainder := ExtractCorrelatedKeyEqualities(query:WhereClause, query:TableAliases, outerScope, keyPairs)
        IF keyPairs:Count == 0 .OR. ;
           HasExternalSubqueryDependency(remainder, query:TableAliases, outerScope, NULL, FALSE, query)
            RETURN NULL
        ENDIF

        VAR keyPlans := BindCorrelatedKeyFields(keyPairs, query:TableAliases, outerScope)
        IF keyPlans == NULL
            RETURN NULL
        ENDIF
        VAR fieldPositions := TryResolveInnerKeyFieldPositions(innerTable, keyPairs, query:TableAliases)
        IF fieldPositions == NULL
            RETURN NULL
        ENDIF

        ValidateExistsProjection(query)
        VAR keys := HashSet<USUAL[]>{SqlEqualityKeyComparer{}}
        LOCAL keyCount := keyPairs:Count AS INT
        ScanInnerTableForCorrelation(innerTable, query:TableAliases, remainder, fieldPositions, ;
            { rowValues => AddCorrelatedExistsKey(rowValues, keyCount, keys) })
        IF recordDiagnostic
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedExistsPlans)
        ENDIF
        RETURN SqlCorrelatedExistsEvaluator{keys, SqlCorrelatedKeyProbe{keyPlans}}

    PRIVATE STATIC METHOD AddCorrelatedExistsKey(rowValues AS USUAL[], keyCount AS INT, ;
        keys AS HashSet<USUAL[]>) AS VOID
        FOR LOCAL index := 1 AS INT TO keyCount
            IF rowValues[index]:IsNull
                RETURN
            ENDIF
        NEXT
        IF !keys:Contains(rowValues)
            VAR keyCopy := USUAL[]{keyCount}
            FOR LOCAL index := 1 AS INT TO keyCount
                keyCopy[index] := rowValues[index]
            NEXT
            keys:Add(keyCopy)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD BindCorrelatedKeyFields(pairs AS IList<SqlEqualityKeyFieldPair>, ;
        innerAliases AS IDictionary<STRING,STRING>, outerScope AS SqlCorrelationScope) AS List<SqlExpressionPlan>
        VAR innerScope := SqlAliasScope{innerAliases}
        VAR evalContext := SqlExpressionEvaluationContext{outerScope:AliasScope, NULL, NULL, NULL, outerScope:NullExtendedTables}
        VAR plans := List<SqlExpressionPlan>{pairs:Count}
        FOREACH VAR pair IN pairs
            IF !outerScope:AliasScope:TryResolveField(pair:OuterField, OUT VAR outerTable, OUT VAR _, FALSE) .OR. ;
               !innerScope:TryResolveField(pair:InnerField, OUT VAR innerTable, OUT VAR _, FALSE)
                RETURN NULL
            ENDIF
            IF !Used(outerTable) .OR. !Used(innerTable) .OR. ;
               !SqlEqualityKeyFieldsCompatible(outerTable, pair:OuterField:Name, innerTable, pair:InnerField:Name)
                RETURN NULL
            ENDIF
            LOCAL plan AS SqlExpressionPlan
            TRY
                plan := SqlExpressionExecutor.CompileValue(pair:OuterField, evalContext)
            CATCH failure AS Exception
                IF SqlIndexHelper.IsFatalOrStorageException(failure)
                    THROW
                ENDIF
                RETURN NULL
            END TRY
            IF plan == NULL
                RETURN NULL
            ENDIF
            plans:Add(plan)
        NEXT
        RETURN plans

    PRIVATE STATIC METHOD TryCreateCorrelatedInEvaluator(inExpression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope) AS SqlCorrelatedInEvaluator
        VAR subquery := inExpression:Subquery
        IF outerScope == NULL
            RETURN NULL
        ENDIF
        IF subquery:UnionBranches:Count == 0
            RETURN TryCreateSingleBranchCorrelatedInEvaluator(inExpression:ValueExpression, subquery, outerScope, TRUE)
        ENDIF

        IF !AreUnionBranchSchemasCompatible(subquery, outerScope, TRUE, OUT VAR _)
            RETURN NULL
        ENDIF

        VAR outerValueExpr := UnwrapParens(inExpression:ValueExpression)
        IF !(outerValueExpr IS SqlNameExpressionContext VAR outerValue) .OR. ;
           !outerScope:AliasScope:TryResolveField(outerValue, OUT VAR resolvedOuterTable, OUT VAR _, FALSE) .OR. ;
           !Used(resolvedOuterTable)
            RETURN NULL
        ENDIF

        VAR allBranches := List<FoxSelectContext>{subquery:UnionBranches:Count + 1}
        allBranches:Add(subquery)
        allBranches:AddRange(subquery:UnionBranches)

        VAR evaluators := List<SqlCorrelatedInEvaluator>{allBranches:Count}
        FOREACH VAR branch IN allBranches
            IF HasSingleBranchExternalReference(branch, outerScope, branch:WhereClause)
                VAR branchEval := TryCreateSingleBranchCorrelatedInEvaluator(inExpression:ValueExpression, branch, outerScope, FALSE)
                IF branchEval == NULL
                    RETURN NULL
                ENDIF
                evaluators:Add(branchEval)
            ELSE
                IF branch:SelectList:Count != 1 .OR. branch:TableList:Count != 1
                    RETURN NULL
                ENDIF
                VAR branchValueExpr := UnwrapParens(branch:SelectList[0])
                VAR branchTable := (STRING)branch:TableList[0]
                VAR branchScope := SqlAliasScope{branch:TableAliases}
                IF !(branchValueExpr IS SqlNameExpressionContext VAR branchField) .OR. ;
                   !Used(branchTable) .OR. ;
                   !branchScope:TryResolveField(branchField, OUT VAR resolvedBranchTable, OUT VAR _, FALSE) .OR. ;
                   !resolvedBranchTable:Equals(branchTable, StringComparison.OrdinalIgnoreCase) .OR. ;
                   !SqlEqualityKeyFieldsCompatible(resolvedOuterTable, outerValue:Name, branchTable, branchField:Name)
                    RETURN NULL
                ENDIF
                VAR tempResult := SqlSubqueryResult{}
                IF !TryExecuteSimpleSubqueryInMemory(branch, SqlInMemorySubqueryKind.ValueList, NULL, FALSE, tempResult, TRUE)
                    RETURN NULL
                ENDIF
                IF tempResult:Values != NULL .AND. tempResult:Values:Count > 0
                    VAR staticBucket := SqlCorrelatedInBucket{}
                    FOREACH VAR val IN tempResult:Values
                        IF SqlExpressionPlan.IsUnknown(val)
                            staticBucket:HasNull := TRUE
                        ELSE
                            staticBucket:Values:Add(val)
                        ENDIF
                    NEXT
                    evaluators:Add(SqlCorrelatedInEvaluator{staticBucket})
                ENDIF
            ENDIF
        NEXT

        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedInPlans)
        IF evaluators:Count == 1
            RETURN evaluators[0]
        ENDIF
        RETURN SqlCorrelatedInEvaluator{evaluators:ToArray()}

    PRIVATE STATIC METHOD TryCreateSingleBranchCorrelatedInEvaluator(valueExpression AS SqlExpressionContext, ;
        subquery AS FoxSelectContext, outerScope AS SqlCorrelationScope, recordDiagnostic AS LOGIC) AS SqlCorrelatedInEvaluator
        IF outerScope == NULL .OR. subquery:SelectList:Count != 1 .OR. subquery:TableList:Count != 1 .OR. ;
           subquery:DerivedTables:Count != 0 .OR. subquery:Joins:Count != 0 .OR. ;
           subquery:HavingClause != NULL .OR. subquery:OrderByClause:Count != 0 .OR. ;
           subquery:TopExpression != NULL .OR. ;
           !String.IsNullOrEmpty(subquery:TopCount)
            RETURN NULL
        ENDIF

        VAR outerValueExpr := UnwrapParens(valueExpression)
        VAR innerValueExpr := UnwrapParens(subquery:SelectList[0])
        IF !(outerValueExpr IS SqlNameExpressionContext VAR outerValue) .OR. ;
           !(innerValueExpr IS SqlNameExpressionContext VAR innerValue)
            RETURN NULL
        ENDIF

        LOCAL innerTable := (STRING)subquery:TableList[0] AS STRING
        IF !Used(innerTable)
            RETURN NULL
        ENDIF
        VAR innerScope := SqlAliasScope{subquery:TableAliases}
        IF !outerScope:AliasScope:TryResolveField(outerValue, OUT VAR resolvedOuterTable, OUT VAR _, FALSE) .OR. ;
           !innerScope:TryResolveField(innerValue, OUT VAR resolvedInnerTable, OUT VAR _, FALSE)
            RETURN NULL
        ENDIF
        IF !resolvedInnerTable:Equals(innerTable, StringComparison.OrdinalIgnoreCase) .OR. ;
           !Used(resolvedOuterTable)
            RETURN NULL
        ENDIF
        IF !SqlEqualityKeyFieldsCompatible(resolvedOuterTable, outerValue:Name, innerTable, innerValue:Name)
            RETURN NULL
        ENDIF
        IF subquery:GroupByItems:Count > 0
            FOREACH VAR groupItem IN subquery:GroupByItems
                IF HasExternalSubqueryDependency(groupItem, subquery:TableAliases, outerScope, NULL, TRUE, subquery)
                    RETURN NULL
                ENDIF
            NEXT
            IF !TryCollectSimpleGroupColumns(subquery, innerTable, OUT VAR groupColumns) .OR. ;
               !groupColumns:Contains(innerValue:Name)
                RETURN NULL
            ENDIF
        ENDIF

        VAR correlationKeys := List<SqlEqualityKeyFieldPair>{}
        VAR innerOnlyWhere := ExtractCorrelatedKeyEqualities(subquery:WhereClause, ;
            subquery:TableAliases, outerScope, correlationKeys)
        IF correlationKeys:Count < 1 .OR. ;
           HasExternalSubqueryDependency(innerOnlyWhere, subquery:TableAliases, outerScope, NULL, FALSE, subquery)
            RETURN NULL
        ENDIF

        VAR outerKeyPlans := BindCorrelatedKeyFields(correlationKeys, subquery:TableAliases, outerScope)
        IF outerKeyPlans == NULL
            RETURN NULL
        ENDIF

        VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
        LOCAL valueFieldPos := IIF(innerRdd != NULL, (INT)innerRdd:FieldIndex(innerValue:Name), 0) AS INT
        IF valueFieldPos <= 0
            RETURN NULL
        ENDIF
        VAR fieldPositions := TryResolveInnerKeyFieldPositions(innerTable, correlationKeys, subquery:TableAliases, valueFieldPos)
        IF fieldPositions == NULL
            RETURN NULL
        ENDIF

        VAR buckets := Dictionary<USUAL[],SqlCorrelatedInBucket>{SqlEqualityKeyComparer{}}
        LOCAL keyCount := correlationKeys:Count AS INT
        VAR keyBuffer := USUAL[]{keyCount}
        ScanInnerTableForCorrelation(innerTable, subquery:TableAliases, innerOnlyWhere, fieldPositions, ;
            { rowValues => AddCorrelatedInBucketValue(rowValues, keyCount, keyBuffer, buckets) })
        IF recordDiagnostic
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedInPlans)
        ENDIF
        RETURN SqlCorrelatedInEvaluator{SqlCorrelatedKeyProbe{outerKeyPlans}, buckets}

    PRIVATE STATIC METHOD AddCorrelatedInBucketValue(rowValues AS USUAL[], keyCount AS INT, ;
        keyBuffer AS USUAL[], buckets AS Dictionary<USUAL[],SqlCorrelatedInBucket>) AS VOID
        FOR LOCAL keyIndex := 1 AS INT TO keyCount
            VAR keyVal := rowValues[keyIndex + 1]
            IF keyVal:IsNull
                RETURN
            ENDIF
            keyBuffer[keyIndex] := keyVal
        NEXT
        IF !buckets:TryGetValue(keyBuffer, OUT VAR bucket)
            VAR storedKey := USUAL[]{keyCount}
            FOR LOCAL keyIndex := 1 AS INT TO keyCount
                storedKey[keyIndex] := keyBuffer[keyIndex]
            NEXT
            bucket := SqlCorrelatedInBucket{}
            buckets[storedKey] := bucket
        ENDIF
        VAR candidateValue := rowValues[1]
        IF SqlExpressionPlan.IsUnknown(candidateValue)
            bucket:HasNull := TRUE
        ELSE
            bucket:Values:Add(candidateValue)
        ENDIF
        RETURN

END CLASS
END NAMESPACE
