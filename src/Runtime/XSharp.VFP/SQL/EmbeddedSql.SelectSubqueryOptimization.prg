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

BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlCorrelatedKeyProbe
    PRIVATE _plans AS IList<SqlExpressionPlan>
    PRIVATE _probeKey AS USUAL[]

    INTERNAL CONSTRUCTOR(plans AS IList<SqlExpressionPlan>)
        SELF:_plans := plans
        SELF:_probeKey := USUAL[]{plans:Count}
        RETURN

    INTERNAL METHOD EvaluateProbeKey(hasNullKey OUT LOGIC, stopOnNull := TRUE AS LOGIC) AS USUAL[]
        hasNullKey := FALSE
        FOR LOCAL keyIndex := 1 AS INT TO SELF:_plans:Count
            VAR value := SELF:_plans[keyIndex - 1]:Value()
            SELF:_probeKey[keyIndex] := value
            IF value:IsNull
                hasNullKey := TRUE
                IF stopOnNull
                    EXIT
                ENDIF
            ENDIF
        NEXT
        RETURN SELF:_probeKey

END CLASS

INTERNAL CLASS SqlCorrelatedScalarMemo
    INTERNAL Values AS Dictionary<USUAL[],USUAL>
    INTERNAL INITONLY AllowNullKeyComponents AS LOGIC
    PRIVATE _probe AS SqlCorrelatedKeyProbe

    INTERNAL CONSTRUCTOR(outerValuePlans AS IList<SqlExpressionPlan>, allowNullKeyComponents := FALSE AS LOGIC)
        SELF:Values := Dictionary<USUAL[],USUAL>{SqlEqualityKeyComparer{}}
        SELF:AllowNullKeyComponents := allowNullKeyComponents
        SELF:_probe := SqlCorrelatedKeyProbe{outerValuePlans}
        RETURN

    INTERNAL METHOD EvaluateProbeKey(hasNullKey OUT LOGIC) AS USUAL[]
        RETURN SELF:_probe:EvaluateProbeKey(OUT hasNullKey, !SELF:AllowNullKeyComponents)

    INTERNAL METHOD StoreValue(probeKey AS USUAL[], value AS USUAL) AS VOID
        VAR storedKey := USUAL[]{probeKey:Length}
        FOR LOCAL i := 1 AS INT TO probeKey:Length
            storedKey[i] := probeKey[i]
        NEXT
        SELF:Values[storedKey] := value
        RETURN
END CLASS

INTERNAL CLASS SqlCorrelatedInBucket
    INTERNAL Values AS HashSet<USUAL>
    INTERNAL HasNull AS LOGIC

    INTERNAL CONSTRUCTOR()
        SELF:Values := HashSet<USUAL>{SqlEqualityValueComparer.Instance}
        RETURN
END CLASS

INTERNAL CLASS SqlCorrelatedInEvaluator
    PRIVATE _probe AS SqlCorrelatedKeyProbe
    PRIVATE _buckets AS Dictionary<USUAL[],SqlCorrelatedInBucket>
    PRIVATE _staticBucket AS SqlCorrelatedInBucket
    PRIVATE _branches AS SqlCorrelatedInEvaluator[]

    INTERNAL CONSTRUCTOR(probe AS SqlCorrelatedKeyProbe, buckets AS Dictionary<USUAL[],SqlCorrelatedInBucket>)
        SELF:_probe := probe
        SELF:_buckets := buckets
        RETURN

    INTERNAL CONSTRUCTOR(staticBucket AS SqlCorrelatedInBucket)
        SELF:_staticBucket := staticBucket
        RETURN

    INTERNAL CONSTRUCTOR(branches AS SqlCorrelatedInEvaluator[])
        SELF:_branches := branches
        RETURN

    INTERNAL METHOD TryGetBucket(bucket OUT SqlCorrelatedInBucket) AS LOGIC
        IF SELF:_staticBucket != NULL
            bucket := SELF:_staticBucket
            RETURN TRUE
        ENDIF
        VAR probeKey := SELF:_probe:EvaluateProbeKey(OUT VAR hasNullKey)
        IF hasNullKey
            bucket := NULL
            RETURN FALSE
        ENDIF
        RETURN SELF:_buckets:TryGetValue(probeKey, OUT bucket)

    INTERNAL METHOD Evaluate(candidate AS USUAL, negated AS LOGIC) AS SqlTriState
        IF SELF:_branches != NULL
            LOCAL candidateUnknown := SqlExpressionPlan.IsUnknown(candidate) AS LOGIC
            LOCAL anyRow := FALSE AS LOGIC
            LOCAL anyNull := FALSE AS LOGIC
            FOR LOCAL i := 1 AS INT TO SELF:_branches:Length
                IF SELF:_branches[i]:TryGetBucket(OUT VAR branchBucket)
                    anyRow := TRUE
                    IF !candidateUnknown .AND. branchBucket:Values:Contains(candidate)
                        RETURN IIF(negated, SqlTriState.False, SqlTriState.True)
                    ENDIF
                    IF branchBucket:HasNull
                        anyNull := TRUE
                    ENDIF
                ENDIF
            NEXT
            IF !anyRow
                RETURN IIF(negated, SqlTriState.True, SqlTriState.False)
            ENDIF
            IF candidateUnknown .OR. anyNull
                RETURN SqlTriState.Unknown
            ENDIF
            RETURN IIF(negated, SqlTriState.True, SqlTriState.False)
        ENDIF

        IF !SELF:TryGetBucket(OUT VAR bucket)
            // A NULL correlation component or missing key means the inner query returned 0 rows.
            RETURN IIF(negated, SqlTriState.True, SqlTriState.False)
        ENDIF
        IF SqlExpressionPlan.IsUnknown(candidate)
            RETURN SqlTriState.Unknown
        ENDIF
        IF bucket:Values:Contains(candidate)
            RETURN IIF(negated, SqlTriState.False, SqlTriState.True)
        ENDIF
        IF bucket:HasNull
            RETURN SqlTriState.Unknown
        ENDIF
        RETURN IIF(negated, SqlTriState.True, SqlTriState.False)
END CLASS

INTERNAL CLASS SqlCorrelatedExistsEvaluator
    PRIVATE _keys AS HashSet<USUAL[]>
    PRIVATE _probe AS SqlCorrelatedKeyProbe
    PRIVATE _alwaysTrue AS LOGIC
    PRIVATE _branches AS SqlCorrelatedExistsEvaluator[]

    INTERNAL CONSTRUCTOR(keys AS HashSet<USUAL[]>, probe AS SqlCorrelatedKeyProbe)
        SELF:_keys := keys
        SELF:_probe := probe
        RETURN

    INTERNAL CONSTRUCTOR(alwaysTrue AS LOGIC)
        SELF:_alwaysTrue := alwaysTrue
        RETURN

    INTERNAL CONSTRUCTOR(branches AS SqlCorrelatedExistsEvaluator[])
        SELF:_branches := branches
        RETURN

    INTERNAL METHOD HasRows() AS LOGIC
        IF SELF:_alwaysTrue
            RETURN TRUE
        ENDIF
        IF SELF:_branches != NULL
            FOR LOCAL i := 1 AS INT TO SELF:_branches:Length
                IF SELF:_branches[i]:HasRows()
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE
        ENDIF
        IF SELF:_probe == NULL
            RETURN FALSE
        ENDIF
        VAR key := SELF:_probe:EvaluateProbeKey(OUT VAR hasNull)
        RETURN !hasNull .AND. SELF:_keys:Contains(key)
END CLASS

INTERNAL CLASS SqlCorrelatedScalarEvaluator
    PRIVATE _probe AS SqlCorrelatedKeyProbe
    PRIVATE _values AS Dictionary<USUAL[], USUAL>
    PRIVATE _multiRowKeys AS HashSet<USUAL[]>
    PRIVATE _defaultValue AS USUAL
    PRIVATE _alwaysProducesRow AS LOGIC
    PRIVATE _isStatic AS LOGIC
    PRIVATE _staticHasRow AS LOGIC
    PRIVATE _staticValue AS USUAL
    PRIVATE _staticMultiRow AS LOGIC
    PRIVATE _branches AS SqlCorrelatedScalarEvaluator[]
    PRIVATE _deduplicateValues AS LOGIC
    PRIVATE _padCharWidth AS INT
    INTERNAL PROPERTY IsCardinalitySafe AS LOGIC AUTO

    INTERNAL CONSTRUCTOR(probe AS SqlCorrelatedKeyProbe, values AS Dictionary<USUAL[], USUAL>, ;
        multiRowKeys AS HashSet<USUAL[]>, defaultValue AS USUAL, isCardinalitySafe AS LOGIC, ;
        alwaysProducesRow := FALSE AS LOGIC)
        SELF:_probe := probe
        SELF:_values := values
        SELF:_multiRowKeys := multiRowKeys
        SELF:_defaultValue := defaultValue
        SELF:_alwaysProducesRow := alwaysProducesRow
        SELF:IsCardinalitySafe := isCardinalitySafe
        RETURN

    INTERNAL CONSTRUCTOR(staticHasRow AS LOGIC, staticValue AS USUAL, staticMultiRow AS LOGIC)
        SELF:_isStatic := TRUE
        SELF:_staticHasRow := staticHasRow
        SELF:_staticValue := staticValue
        SELF:_staticMultiRow := staticMultiRow
        SELF:IsCardinalitySafe := !staticMultiRow
        RETURN

    INTERNAL CONSTRUCTOR(branches AS SqlCorrelatedScalarEvaluator[], deduplicateValues AS LOGIC, padCharWidth AS INT)
        SELF:_branches := branches
        SELF:_deduplicateValues := deduplicateValues
        SELF:_padCharWidth := padCharWidth
        SELF:IsCardinalitySafe := FALSE
        RETURN

    INTERNAL METHOD TryEvaluateBranch(hasRow OUT LOGIC, value OUT USUAL, isMultiRow OUT LOGIC) AS VOID
        IF SELF:_isStatic
            hasRow := SELF:_staticHasRow
            value := SELF:_staticValue
            isMultiRow := SELF:_staticMultiRow
            RETURN
        ENDIF
        VAR key := SELF:_probe:EvaluateProbeKey(OUT VAR hasNull)
        IF hasNull
            isMultiRow := FALSE
            hasRow := SELF:_alwaysProducesRow
            value := SELF:_defaultValue
            RETURN
        ENDIF
        IF SELF:_multiRowKeys != NULL .AND. SELF:_multiRowKeys:Contains(key)
            isMultiRow := TRUE
            hasRow := TRUE
            value := SELF:_defaultValue
            RETURN
        ENDIF
        isMultiRow := FALSE
        IF SELF:_values:TryGetValue(key, OUT value)
            hasRow := TRUE
            RETURN
        ENDIF
        hasRow := SELF:_alwaysProducesRow
        value := SELF:_defaultValue
        RETURN

    INTERNAL METHOD CheckCardinality() AS VOID
        IF SELF:_branches != NULL
            SELF:Evaluate()
            RETURN
        ENDIF
        IF SELF:_isStatic
            IF SELF:_staticMultiRow
                THROW Error{"Scalar subquery returned more than one record"}
            ENDIF
            RETURN
        ENDIF
        IF SELF:_multiRowKeys == NULL
            RETURN
        ENDIF
        VAR key := SELF:_probe:EvaluateProbeKey(OUT VAR hasNull)
        IF !hasNull .AND. SELF:_multiRowKeys:Contains(key)
            THROW Error{"Scalar subquery returned more than one record"}
        ENDIF
        RETURN

    INTERNAL METHOD Evaluate() AS USUAL
        IF SELF:_branches != NULL
            LOCAL hasMatch := FALSE AS LOGIC
            LOCAL matchedValue := USUAL{DBNull.Value} AS USUAL
            FOR LOCAL i := 1 AS INT TO SELF:_branches:Length
                SELF:_branches[i]:TryEvaluateBranch(OUT VAR branchHasRow, OUT VAR branchValue, OUT VAR branchMultiRow)
                IF branchMultiRow
                    THROW Error{"Scalar subquery returned more than one record"}
                ENDIF
                IF branchHasRow
                    IF !hasMatch
                        hasMatch := TRUE
                        matchedValue := branchValue
                    ELSEIF !SELF:_deduplicateValues .OR. !SqlEqualityValueComparer.Instance:Equals(matchedValue, branchValue)
                        THROW Error{"Scalar subquery returned more than one record"}
                    ENDIF
                ENDIF
            NEXT
            IF !hasMatch
                RETURN USUAL{DBNull.Value}
            ENDIF
            IF SELF:_padCharWidth > 0 .AND. !IsNil(matchedValue) .AND. !matchedValue:IsNull
                VAR valType := UsualType(matchedValue)
                IF valType == __UsualType.String .OR. valType == __UsualType.Memo
                    VAR text := matchedValue:ToString()
                    IF text:Length < SELF:_padCharWidth
                        matchedValue := text:PadRight(SELF:_padCharWidth)
                    ENDIF
                ENDIF
            ENDIF
            RETURN matchedValue
        ENDIF

        IF SELF:_isStatic
            IF SELF:_staticMultiRow
                THROW Error{"Scalar subquery returned more than one record"}
            ENDIF
            RETURN IIF(SELF:_staticHasRow, SELF:_staticValue, USUAL{DBNull.Value})
        ENDIF

        VAR key := SELF:_probe:EvaluateProbeKey(OUT VAR hasNull)
        IF hasNull
            RETURN SELF:_defaultValue
        ENDIF
        IF SELF:_multiRowKeys != NULL .AND. SELF:_multiRowKeys:Contains(key)
            THROW Error{"Scalar subquery returned more than one record"}
        ENDIF
        IF SELF:_values:TryGetValue(key, OUT VAR val)
            RETURN val
        ENDIF
        RETURN SELF:_defaultValue
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD CanOptimizeSubqueries() AS LOGIC
        RETURN RuntimeState.Optimize .AND. SqlOptimizationsEnabled()

    PRIVATE STATIC METHOD RestoreRecordPosition(oRdd AS IRdd, savedRecNo AS LONG, ;
        wasBof AS LOGIC, wasEof AS LOGIC) AS VOID
        IF oRdd == NULL
            RETURN
        ENDIF
        IF wasBof .AND. !wasEof
            oRdd:GoTop()
            oRdd:Skip(-1)
        ELSEIF wasEof
            oRdd:GoBottom()
            oRdd:Skip(1)
        ELSE
            oRdd:GoTo((DWORD)savedRecNo)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD IsSafeForOuterBitmapPruning(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope, subqueryResults AS SqlSubqueryResultStore) AS LOGIC
        IF expression == NULL
            RETURN TRUE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subquery
            IF !subquery:IsExists() .AND. !subquery:IsIn() .AND. !subquery:IsScalar()
                RETURN FALSE
            ENDIF
            IF subqueryResults == NULL .OR. !subqueryResults:TryGet(subquery, OUT VAR result) .OR. !result:IsPrepared
                RETURN FALSE
            ENDIF
            IF subquery:IsScalar()
                RETURN result:ScalarEvaluator != NULL .AND. result:ScalarEvaluator:IsCardinalitySafe
            ENDIF
            IF !result:HasDecorrelatedEvaluator .AND. ;
               ((subquery:IsIn() .AND. result:Values == NULL) .OR. ;
                HasExternalSubqueryReference(subquery:Subquery, outerScope))
                RETURN FALSE
            ENDIF
            RETURN IsSafeForOuterBitmapPruning(subquery:ValueExpression, outerScope, subqueryResults)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            LOCAL isZeroArgDeleted := functionCall:FunctionToken != NULL .AND. ;
                String.Equals(functionCall:FunctionToken:Text, "DELETED", StringComparison.OrdinalIgnoreCase) .AND. ;
                (functionCall:Exprs == NULL .OR. functionCall:Exprs:Count == 0) AS LOGIC
            IF !isZeroArgDeleted .AND. !SqlFunctionClassification.IsPureFunction(functionCall)
                RETURN FALSE
            ENDIF
        ELSEIF expression IS SqlSimpleExpressionContext
            RETURN FALSE
        ENDIF
        LOCAL safe := TRUE AS LOGIC
        expression:ForEachChild({ child => safe := safe .AND. IsSafeForOuterBitmapPruning(child, outerScope, subqueryResults) })
        RETURN safe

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
                CATCH AS Exception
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

    PRIVATE STATIC METHOD HasPreparedSubqueryValues(inExpression AS SqlSubqueryExpressionContext, ;
        subqueryResults AS SqlSubqueryResultStore) AS LOGIC
        IF subqueryResults != NULL
            RETURN subqueryResults:TryGet(inExpression, OUT VAR result) .AND. result:Values != NULL
        ENDIF
        RETURN inExpression:Values != NULL

    PRIVATE STATIC METHOD TryGetPreparedScalarValue(scalarExpression AS SqlSubqueryExpressionContext, ;
        subqueryResults AS SqlSubqueryResultStore, scalarValue OUT USUAL) AS LOGIC
        IF subqueryResults != NULL
            IF subqueryResults:TryGet(scalarExpression, OUT VAR result)
                scalarValue := result:Value
                RETURN TRUE
            ENDIF
            scalarValue := NIL
            RETURN FALSE
        ENDIF
        scalarValue := scalarExpression:Value
        RETURN TRUE

    // Only a positive conjunct can safely discard rows before the full WHERE.
    PRIVATE STATIC METHOD FindMembershipCandidate(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope, tableName AS STRING, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS SqlSubqueryExpressionContext
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN FindMembershipCandidate(paren:Expr, outerScope, tableName, subqueryResults)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression .AND. ;
               logicExpression:Op:Type == XTokenType.AND
            VAR candidate := FindMembershipCandidate(logicExpression:Left, outerScope, tableName, subqueryResults)
            IF candidate != NULL
                RETURN candidate
            ENDIF
            RETURN FindMembershipCandidate(logicExpression:Right, outerScope, tableName, subqueryResults)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            IF !HasPreparedSubqueryValues(inExpression, subqueryResults) .OR. ;
               HasExternalSubqueryReference(inExpression:Subquery, outerScope) .OR. ;
               !(inExpression:ValueExpression IS SqlNameExpressionContext VAR field) .OR. ;
               String.IsNullOrEmpty(field:Table)
                RETURN NULL
            ENDIF
            LOCAL resolved := ResolveSourceTable(field:Table, outerScope?:AliasScope) AS STRING
            IF String.Equals(resolved, tableName, StringComparison.OrdinalIgnoreCase)
                RETURN inExpression
            ENDIF
        ENDIF
        RETURN NULL

    // Pruning must not suppress a scalar cardinality error or a failure opening
    // a correlated source. Only admit correlated shapes whose execution is
    // known to be single-row (COUNT) or existence-only and uses open fields.
    PRIVATE STATIC METHOD IsSafeCorrelatedCandidate(query AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, scalar AS LOGIC) AS LOGIC
        IF outerScope == NULL .OR. query:TableList:Count != 1 .OR. query:SelectList:Count != 1 .OR. ;
           query:Joins:Count != 0 .OR. query:GroupByItems:Count != 0 .OR. ;
           query:HavingClause != NULL .OR. query:UnionBranches:Count != 0 .OR. ;
           query:OrderByClause:Count != 0 .OR. query:IsDistinct .OR. ;
           !String.IsNullOrEmpty(query:TopCount)
            RETURN FALSE
        ENDIF
        LOCAL innerTable := (STRING)query:TableList[0] AS STRING
        IF !Used(innerTable)
            RETURN FALSE
        ENDIF
        IF HasExternalSubqueryDependency(query:SelectList[0], query:TableAliases, outerScope, NULL, FALSE, query)
            RETURN FALSE
        ENDIF
        IF scalar
            IF !(query:SelectList[0] IS SqlAggregateExpressionContext VAR aggregate) .OR. ;
               !aggregate:IsStar .OR. ;
               (aggregate:FunctionToken:Type != XTokenType.COUNT .AND. ;
                aggregate:FunctionToken:Type != XTokenType.CNT)
                RETURN FALSE
            ENDIF
        ELSE
            VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
            IF !(query:SelectList[0] IS SqlNameExpressionContext VAR selected) .OR. ;
               String.IsNullOrEmpty(selected:Table) .OR. !query:TableAliases:ContainsKey(selected:Table) .OR. ;
               !String.Equals(query:TableAliases[selected:Table], innerTable, StringComparison.OrdinalIgnoreCase) .OR. ;
               innerRdd == NULL .OR. innerRdd:FieldIndex(selected:Name) == 0
                RETURN FALSE
            ENDIF
        ENDIF
        VAR correlationKeys := List<SqlEqualityKeyFieldPair>{}
        VAR innerOnlyWhere := ExtractCorrelatedKeyEqualities(query:WhereClause, ;
            query:TableAliases, outerScope, correlationKeys)
        IF correlationKeys:Count == 0 .OR. ;
           (innerOnlyWhere != NULL .AND. ;
            (HasExternalSubqueryDependency(innerOnlyWhere, query:TableAliases, outerScope, NULL, FALSE, query) .OR. ;
             ContainsInSubqueryExpression(innerOnlyWhere)))
            RETURN FALSE
        ENDIF
        VAR innerScope := SqlAliasScope{query:TableAliases}
        FOREACH VAR keyPair IN correlationKeys
            IF !innerScope:TryResolveField(keyPair:InnerField, OUT VAR innerKeyTable, OUT VAR _, FALSE) .OR. ;
               !outerScope:AliasScope:TryResolveField(keyPair:OuterField, OUT VAR outerKeyTable, OUT VAR _, FALSE)
                RETURN FALSE
            ENDIF
            IF !String.Equals(innerKeyTable, innerTable, StringComparison.OrdinalIgnoreCase) .OR. ;
               !Used(outerKeyTable) .OR. ;
               !SqlEqualityKeyFieldsCompatible(outerKeyTable, keyPair:OuterField:Name, ;
                                                innerKeyTable, keyPair:InnerField:Name)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD HasUnsafeCorrelatedCandidate(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF subqueryExpression:IsQuantified()
                RETURN TRUE
            ELSEIF subqueryExpression:IsScalar()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery, outerScope) .AND. ;
                       !IsSafeCorrelatedCandidate(subqueryExpression:Subquery, outerScope, TRUE)
            ELSEIF subqueryExpression:IsExists()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery, outerScope) .AND. ;
                       !IsSafeCorrelatedCandidate(subqueryExpression:Subquery, outerScope, FALSE)
            ELSEIF subqueryExpression:IsIn()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery, outerScope)
            ENDIF
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. HasUnsafeCorrelatedCandidate(child, outerScope) })
        RETURN found

    PRIVATE STATIC METHOD IsSafeMembershipOperand(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            RETURN !HasExternalSubqueryReference(scalarExpression:Subquery, outerScope) .OR. ;
                   IsSafeCorrelatedCandidate(scalarExpression:Subquery, outerScope, TRUE)
        ELSEIF expression IS SqlNameExpressionContext VAR field
            IF outerScope == NULL .OR. String.IsNullOrEmpty(field:Table) .OR. ;
               !outerScope:AliasScope:TryResolveQualifiedTable(field:Table, OUT VAR tableName, OUT VAR _)
                RETURN FALSE
            ENDIF
            VAR tableRdd := SqlWorkarea.TryGetRdd(tableName)
            RETURN tableRdd != NULL .AND. tableRdd:FieldIndex(field:Name) > 0
        ELSEIF expression IS SqlLiteralExpressionContext VAR literal
            VAR tokenType := literal:Token:Type
            RETURN tokenType == XTokenType.NUMERIC_CONST .OR. tokenType == XTokenType.STRING_CONST .OR. ;
                   tokenType == XTokenType.DATE_CONST .OR. tokenType == XTokenType.DATETIME_CONST .OR. ;
                   tokenType == XTokenType.TRUE_CONST .OR. tokenType == XTokenType.FALSE_CONST
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD IsNumericMembershipOperand(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope, subqueryResults := NULL AS SqlSubqueryResultStore) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            // Deferred correlated values have not been read yet. Eligibility
            // already restricts them to COUNT(*), which is numeric.
            IF !TryGetPreparedScalarValue(scalarExpression, subqueryResults, OUT VAR scalarValue)
                RETURN TRUE
            ENDIF
            RETURN IsNil(scalarValue) .OR. scalarValue:IsNull .OR. scalarValue:IsNumeric
        ELSEIF expression IS SqlNameExpressionContext VAR field
            IF outerScope == NULL .OR. String.IsNullOrEmpty(field:Table) .OR. ;
               !outerScope:AliasScope:TryResolveQualifiedTable(field:Table, OUT VAR tableName, OUT VAR _)
                RETURN FALSE
            ENDIF
            RETURN IsNumericSqlFieldType(HashJoinFieldType(tableName, field:Name))
        ELSEIF expression IS SqlLiteralExpressionContext VAR literal
            RETURN literal:Token:Type == XTokenType.NUMERIC_CONST
        ENDIF
        RETURN FALSE

    // Do not skip evaluation of volatile expressions or expressions that can
    // fail on rows rejected by the bitmap.
    PRIVATE STATIC METHOD IsSafeMembershipRemainder(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope, hasScalar AS LOGIC, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS LOGIC
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN IsSafeMembershipRemainder(paren:Expr, outerScope, hasScalar, subqueryResults)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression
            RETURN logicExpression:Op:Type == XTokenType.AND .AND. ;
                   IsSafeMembershipRemainder(logicExpression:Left, outerScope, hasScalar, subqueryResults) .AND. ;
                   IsSafeMembershipRemainder(logicExpression:Right, outerScope, hasScalar, subqueryResults)
        ELSEIF expression IS SqlCompareExpressionContext VAR comparison
            RETURN IsSafeMembershipOperand(comparison:Left, outerScope) .AND. ;
                   IsSafeMembershipOperand(comparison:Right, outerScope) .AND. ;
                   (!hasScalar .OR. (IsNumericMembershipOperand(comparison:Left, outerScope, subqueryResults) .AND. ;
                                     IsNumericMembershipOperand(comparison:Right, outerScope, subqueryResults)))
        ELSEIF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            RETURN HasPreparedSubqueryValues(inExpression, subqueryResults) .AND. ;
                   !HasExternalSubqueryReference(inExpression:Subquery, outerScope) .AND. ;
                   IsSafeMembershipOperand(inExpression:ValueExpression, outerScope)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR existsExpression .AND. existsExpression:IsExists()
            RETURN !HasExternalSubqueryReference(existsExpression:Subquery, outerScope) .OR. ;
                   IsSafeCorrelatedCandidate(existsExpression:Subquery, outerScope, FALSE)
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD BuildMembershipCandidates(expression AS SqlSubqueryExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>, tableName AS STRING, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS List<LONG>
        IF !SqlWorkAreaScope.TryEnter(tableName, OUT VAR areaScope, OUT VAR tableRdd)
            RETURN NULL
        ENDIF
        LOCAL savedRecNo := (LONG)tableRdd:RecNo AS LONG
        LOCAL wasBof := tableRdd:BoF AS LOGIC
        LOCAL wasEof := tableRdd:EoF AS LOGIC
        LOCAL candidates := NULL AS List<LONG>
        TRY
            VAR evaluationContext := SqlExpressionEvaluationContext{aliases, NULL, subqueryResults}
            VAR predicate := SqlExpressionExecutor.CompilePredicate(expression, evaluationContext)
            VAR bitmap := RecordBitmap{}
            bitmap:Length := (LONG)tableRdd:RecCount
            VAR visited := List<LONG>{}
            tableRdd:GoTop()
            DO WHILE !tableRdd:EoF
                LOCAL recordNumber := (LONG)tableRdd:RecNo AS LONG
                visited:Add(recordNumber)
                IF predicate:Evaluate() == SqlTriState.True
                    bitmap:SetMatchState(recordNumber, RecordBitmap.RecordMatchState.Match)
                ENDIF
                tableRdd:Skip(1)
            ENDDO
            candidates := List<LONG>{}
            FOREACH VAR recordNumber IN visited
                IF bitmap:GetMatchState(recordNumber) == RecordBitmap.RecordMatchState.Match
                    candidates:Add(recordNumber)
                ENDIF
            NEXT
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.MembershipBitmaps)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.MembershipCandidates, candidates:Count)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.MembershipScanned, visited:Count)
        CATCH AS Exception
            candidates := NULL
        FINALLY
            RestoreRecordPosition(tableRdd, savedRecNo, wasBof, wasEof)
            areaScope:Restore()
        END TRY
        RETURN candidates

    // Candidate pruning must not skip or duplicate calls whose behavior may be
    // observable. Opaque macro expressions and function calls therefore keep
    // the full scan/recheck path, even when another conjunct is indexable.
    PRIVATE STATIC METHOD ContainsPotentiallyVolatileExpression(expression AS SqlExpressionContext) AS LOGIC
        RETURN SqlExpressionAnalysis.Analyze(expression):ContainsPotentiallyVolatileOperation
    END METHOD

    PRIVATE STATIC METHOD IsSimpleExistsQuery(query AS FoxSelectContext) AS LOGIC
        RETURN query:TableList:Count == 1 .AND. query:DerivedTables:Count == 0 .AND. ;
               query:Joins:Count == 0 .AND. query:GroupByItems:Count == 0 .AND. query:HavingClause == NULL .AND. ;
               query:OrderByClause:Count == 0 .AND. query:UnionBranches:Count == 0 .AND. !query:IsDistinct .AND. ;
               query:TopExpression == NULL .AND. String.IsNullOrEmpty(query:TopCount) .AND. ;
               !query:SelectList:Any({ item => SqlExpressionAnalysis.Analyze(item):ContainsSubquery })

    PRIVATE STATIC METHOD ValidateExistsProjection(query AS FoxSelectContext, ;
        aliasScope := NULL AS IDictionary<STRING,STRING>) AS VOID
        VAR source := (STRING)query:TableList[0]
        LOCAL effectiveAliases := IIF(aliasScope != NULL, aliasScope, ;
            (IDictionary<STRING,STRING>)query:TableAliases) AS IDictionary<STRING,STRING>
        FOREACH VAR item IN query:SelectList
            ValidateExistsProjectionExpression(item, query:TableAliases, effectiveAliases, source)
        NEXT
        RETURN

    PRIVATE STATIC METHOD ValidateExistsProjectionExpression(expression AS SqlExpressionContext, ;
        ownAliases AS Dictionary<STRING,STRING>, aliases AS IDictionary<STRING,STRING>, source AS STRING) AS VOID
        IF expression IS SqlNameExpressionContext VAR field .AND. !field:IsMemoryVariable(aliases)
            IF String.IsNullOrEmpty(field:Table)
                IF aliases IS SqlAliasScope VAR scopedAliases
                    IF !scopedAliases:TryResolveUnqualifiedTable(field:Name, OUT VAR _, OUT VAR _, TRUE) .AND. ;
                       !XSharp.MemVar.TryGet(field:Name, OUT VAR _)
                        THROW Error{"EXISTS projection column not found: " + field:Name}
                    ENDIF
                ELSE
                    VAR sourceRdd := SqlWorkarea.TryGetRdd(source)
                    IF (sourceRdd == NULL .OR. sourceRdd:FieldIndex(field:Name) == 0) .AND. !XSharp.MemVar.TryGet(field:Name, OUT VAR _)
                        THROW Error{"EXISTS projection column not found: " + field:Name}
                    ENDIF
                ENDIF
            ELSE
                VAR tableName := ResolveSourceTable(field:Table, aliases)
                VAR tableRdd := SqlWorkarea.TryGetRdd(tableName)
                IF tableRdd == NULL .OR. tableRdd:FieldIndex(field:Name) == 0
                    THROW Error{"EXISTS projection column not found: " + field:Name}
                ENDIF
            ENDIF
        ELSEIF expression IS SqlWildcardExpressionContext VAR wildcard .AND. ;
               !String.IsNullOrEmpty(wildcard:Table) .AND. !ownAliases:ContainsKey(wildcard:Table)
            THROW Error{"Invalid EXISTS projection alias: " + wildcard:Table}
        ENDIF
        expression:ForEachChild({ child => ValidateExistsProjectionExpression(child, ownAliases, aliases, source) })
        RETURN

    PRIVATE STATIC METHOD TryCollectSimpleGroupColumns(query AS FoxSelectContext, innerTable AS STRING, ;
        groupColumns OUT HashSet<STRING>) AS LOGIC
        groupColumns := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
        IF innerRdd == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR groupItem IN query:GroupByItems
            VAR unwrapped := UnwrapParens(groupItem)
            IF !(unwrapped IS SqlNameExpressionContext VAR field) .OR. field:IsMemoryVariable(query:TableAliases)
                RETURN FALSE
            ENDIF
            IF !String.IsNullOrEmpty(field:Table)
                VAR resolved := ResolveSourceTable(field:Table, query:TableAliases)
                IF !String.Equals(resolved, innerTable, StringComparison.OrdinalIgnoreCase)
                    RETURN FALSE
                ENDIF
            ENDIF
            IF innerRdd:FieldIndex(field:Name) <= 0
                RETURN FALSE
            ENDIF
            groupColumns:Add(field:Name)
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD IsAllowedInGroupedExistsProjection(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, innerTable AS STRING, groupColumns AS HashSet<STRING>) AS LOGIC
        IF expression == NULL .OR. expression IS SqlLiteralExpressionContext .OR. ;
           expression IS SqlWildcardExpressionContext
            RETURN TRUE
        ENDIF
        IF expression IS SqlNameExpressionContext VAR field
            IF field:IsMemoryVariable(aliases)
                RETURN TRUE
            ENDIF
            IF !String.IsNullOrEmpty(field:Table) .AND. ;
               !String.Equals(ResolveSourceTable(field:Table, aliases), innerTable, StringComparison.OrdinalIgnoreCase)
                RETURN FALSE
            ENDIF
            RETURN groupColumns:Contains(field:Name)
        ENDIF
        IF expression IS SqlSubqueryExpressionContext
            RETURN FALSE
        ENDIF
        LOCAL allowed := TRUE AS LOGIC
        expression:ForEachChild({ child => allowed := allowed .AND. IsAllowedInGroupedExistsProjection(child, aliases, innerTable, groupColumns) })
        RETURN allowed

    PRIVATE STATIC METHOD ScanInnerTableForCorrelation(innerTable AS STRING, ;
        innerAliases AS Dictionary<STRING,STRING>, remainder AS SqlExpressionContext, ;
        fieldPositions AS INT[], onRow AS Action<USUAL[]>) AS VOID
        IF !SqlWorkAreaScope.TryEnter(innerTable, OUT VAR areaScope, OUT VAR innerRdd)
            RETURN
        ENDIF
        LOCAL savedRecNo := (LONG)innerRdd:RecNo AS LONG
        LOCAL wasBof := innerRdd:BoF AS LOGIC
        LOCAL wasEof := innerRdd:EoF AS LOGIC
        TRY
            LOCAL recordCount := (LONG)innerRdd:RecCount AS LONG
            IF recordCount <= 0
                RETURN
            ENDIF

            LOCAL predicate := NULL AS SqlExpressionPlan
            LOCAL bitmap := NULL AS RecordBitmap
            LOCAL useDirectBitmap := FALSE AS LOGIC
            LOCAL respectDeleted := SetDeleted() AS LOGIC
            IF remainder != NULL
                predicate := SqlExpressionExecutor.CompilePredicate(remainder, ;
                    SqlExpressionEvaluationContext{innerAliases, NULL, NULL})
                VAR candidateBitmap := QueryOptimizer.OptimizeQuery(remainder, recordCount, innerAliases, TRUE, innerTable)
                IF candidateBitmap != NULL .AND. !candidateBitmap:IsAllMatch()
                    bitmap := candidateBitmap
                    IF bitmap:NextMatch(1) == 0
                        RETURN
                    ENDIF
                    useDirectBitmap := SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd)
                ENDIF
            ENDIF

            VAR values := USUAL[]{fieldPositions:Length}
            IF useDirectBitmap
                LOCAL nextRec := bitmap:NextMatch(1) AS LONG
                DO WHILE nextRec > 0
                    innerRdd:GoTo((DWORD)nextRec)
                    IF !innerRdd:EoF .AND. (!respectDeleted .OR. !innerRdd:Deleted) .AND. ;
                       (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                        FOR LOCAL i := 1 AS INT TO fieldPositions:Length
                            values[i] := USUAL{innerRdd:GetValue(fieldPositions[i])}
                        NEXT
                        onRow(values)
                    ENDIF
                    nextRec := bitmap:NextMatch(nextRec + 1)
                ENDDO
            ELSE
                innerRdd:GoTop()
                DO WHILE !innerRdd:EoF
                    LOCAL currentRec := (LONG)innerRdd:RecNo AS LONG
                    IF (bitmap == NULL .OR. bitmap:GetMatchState(currentRec) == RecordBitmap.RecordMatchState.Match) .AND. ;
                       (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                        FOR LOCAL i := 1 AS INT TO fieldPositions:Length
                            values[i] := USUAL{innerRdd:GetValue(fieldPositions[i])}
                        NEXT
                        onRow(values)
                    ENDIF
                    innerRdd:Skip(1)
                ENDDO
            ENDIF
        FINALLY
            RestoreRecordPosition(innerRdd, savedRecNo, wasBof, wasEof)
            areaScope:Restore()
        END TRY
        RETURN

    PRIVATE STATIC METHOD TryResolveInnerKeyFieldPositions(innerTable AS STRING, ;
        pairs AS IList<SqlEqualityKeyFieldPair>, innerAliases AS IDictionary<STRING,STRING>, ;
        leadingFieldPosition := 0 AS INT) AS INT[]
        VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
        IF innerRdd == NULL
            RETURN NULL
        ENDIF
        LOCAL offset := IIF(leadingFieldPosition > 0, 1, 0) AS INT
        VAR positions := INT[]{pairs:Count + offset}
        IF offset == 1
            positions[1] := leadingFieldPosition
        ENDIF
        FOR LOCAL i := 0 AS INT TO pairs:Count - 1
            LOCAL innerField := pairs[i]:InnerField AS SqlNameExpressionContext
            IF !String.IsNullOrEmpty(innerField:Table)
                VAR resolved := ResolveSourceTable(innerField:Table, innerAliases)
                IF !String.Equals(resolved, innerTable, StringComparison.OrdinalIgnoreCase)
                    RETURN NULL
                ENDIF
            ENDIF
            LOCAL pos := (INT)innerRdd:FieldIndex(innerField:Name) AS INT
            IF pos <= 0
                RETURN NULL
            ENDIF
            positions[i + 1 + offset] := pos
        NEXT
        RETURN positions

    PRIVATE STATIC METHOD TryCollectBranchColumnFieldDefs(branch AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, defs OUT List<SqlFieldDefinition>) AS LOGIC
        defs := List<SqlFieldDefinition>{}
        IF branch == NULL .OR. branch:TableList:Count != 1
            RETURN FALSE
        ENDIF
        VAR branchTable := (STRING)branch:TableList[0]
        IF !Used(branchTable)
            RETURN FALSE
        ENDIF
        VAR branchScope := SqlAliasScope{branch:TableAliases, outerScope?:AliasScope}
        FOREACH VAR item IN branch:SelectList
            IF item IS SqlWildcardExpressionContext VAR wildcard
                IF !String.IsNullOrEmpty(wildcard:Table) .AND. !branch:TableAliases:ContainsKey(wildcard:Table)
                    RETURN FALSE
                ENDIF
                IF !SqlWorkAreaScope.TryEnter(branchTable, OUT VAR areaScope, OUT VAR rdd)
                    RETURN FALSE
                ENDIF
                TRY
                    VAR tableStruct := ReadSqlSchema(rdd)
                    FOR LOCAL col := 1 AS INT TO tableStruct:Length
                        defs:Add(tableStruct[col])
                    NEXT
                FINALLY
                    areaScope:Restore()
                END TRY
            ELSE
                VAR fieldDef := InferScalarProjectionFieldDefinition(item, branchScope, branch:DerivedTables)
                IF fieldDef == NULL
                    RETURN FALSE
                ENDIF
                defs:Add(fieldDef)
            ENDIF
        NEXT
        RETURN defs:Count > 0

    PRIVATE STATIC METHOD AreUnionBranchSchemasCompatible(query AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, requireSingleColumn AS LOGIC, mergedSingleField OUT SqlFieldDefinition) AS LOGIC
        mergedSingleField := NULL
        IF !TryCollectBranchColumnFieldDefs(query, outerScope, OUT VAR mergedDefs)
            RETURN FALSE
        ENDIF
        IF requireSingleColumn .AND. mergedDefs:Count != 1
            RETURN FALSE
        ENDIF
        FOREACH VAR branch IN query:UnionBranches
            IF !TryCollectBranchColumnFieldDefs(branch, outerScope, OUT VAR branchDefs) .OR. ;
               branchDefs:Count != mergedDefs:Count
                RETURN FALSE
            ENDIF
            FOR LOCAL col := 0 AS INT TO mergedDefs:Count - 1
                IF !TryWidenFieldDefinitions(mergedDefs[col], branchDefs[col], OUT VAR widened)
                    RETURN FALSE
                ENDIF
                mergedDefs[col] := widened
            NEXT
        NEXT
        IF requireSingleColumn
            mergedSingleField := mergedDefs[0]
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD HasSingleBranchExternalReference(branch AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope) AS LOGIC
        IF branch == NULL .OR. outerScope == NULL
            RETURN FALSE
        ENDIF
        IF HasExternalSubqueryDependency(branch:WhereClause, branch:TableAliases, outerScope, NULL, FALSE, branch) .OR. ;
           HasExternalSubqueryDependency(branch:HavingClause, branch:TableAliases, outerScope, NULL, TRUE, branch) .OR. ;
           HasExternalSubqueryDependency(branch:TopExpression, branch:TableAliases, outerScope, NULL, FALSE, branch)
            RETURN TRUE
        ENDIF
        FOREACH VAR selectItem IN branch:SelectList
            IF HasExternalSubqueryDependency(selectItem, branch:TableAliases, outerScope, NULL, FALSE, branch)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR groupItem IN branch:GroupByItems
            IF HasExternalSubqueryDependency(groupItem, branch:TableAliases, outerScope, NULL, TRUE, branch)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN branch:OrderByClause
            IF HasExternalSubqueryDependency(orderItem:Expression, branch:TableAliases, outerScope, NULL, TRUE, branch)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR joinContext IN branch:Joins
            IF HasExternalSubqueryDependency(joinContext:OnClause, branch:TableAliases, outerScope, NULL, FALSE, branch)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD TryCreateCorrelatedExistsEvaluator(query AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope) AS SqlCorrelatedExistsEvaluator
        IF outerScope == NULL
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
            IF HasSingleBranchExternalReference(branch, outerScope)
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
                IF !IsAllowedInGroupedExistsProjection(item, query:TableAliases, innerTable, groupColumns)
                    RETURN NULL
                ENDIF
            NEXT
        ENDIF

        VAR keyPairs := List<SqlEqualityKeyFieldPair>{}
        VAR remainder := ExtractCorrelatedKeyEqualities(query:WhereClause, query:TableAliases, outerScope, keyPairs)
        IF keyPairs:Count == 0 .OR. HasExternalSubqueryDependency(remainder, query:TableAliases, outerScope, NULL, FALSE, query) .OR. ;
           ContainsPotentiallyVolatileExpression(remainder)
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
            CATCH AS Exception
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
            IF HasSingleBranchExternalReference(branch, outerScope)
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
           (innerOnlyWhere != NULL .AND. ;
            (HasExternalSubqueryDependency(innerOnlyWhere, subquery:TableAliases, outerScope, NULL, FALSE, subquery) .OR. ;
             ContainsPotentiallyVolatileExpression(innerOnlyWhere) .OR. ;
             ContainsInSubqueryExpression(innerOnlyWhere)))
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

    PRIVATE STATIC METHOD AreAllAliasesOpen(aliases AS IDictionary<STRING,STRING>) AS LOGIC
        IF aliases == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR tableName IN aliases:Values
            IF !Used(tableName)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD TryClassifyCorrelationKeyField(field AS SqlNameExpressionContext, ;
        combinedScope AS SqlAliasScope, innerAllOpen AS LOGIC, isInner OUT LOGIC, isOuter OUT LOGIC) AS LOGIC
        isInner := FALSE
        isOuter := FALSE
        IF field == NULL .OR. field:IsMemoryVariable(combinedScope)
            RETURN FALSE
        ENDIF
        IF String.IsNullOrEmpty(field:Table) .AND. !innerAllOpen
            RETURN FALSE
        ENDIF
        IF !combinedScope:TryResolveField(field, OUT VAR _, OUT VAR scopeDepth, FALSE)
            RETURN FALSE
        ENDIF
        isInner := scopeDepth == 0
        isOuter := scopeDepth >= 1
        RETURN TRUE

    PRIVATE STATIC METHOD ExtractCorrelatedKeyEqualities(expression AS SqlExpressionContext, ;
        innerAliases AS IDictionary<STRING,STRING>, outerScope AS SqlCorrelationScope, ;
        keys AS IList<SqlEqualityKeyFieldPair>) AS SqlExpressionContext
        IF expression == NULL .OR. outerScope == NULL
            RETURN expression
        ENDIF
        VAR combinedScope := SqlAliasScope{innerAliases, outerScope:AliasScope}
        LOCAL innerAllOpen := AreAllAliasesOpen(innerAliases) AS LOGIC
        RETURN ExtractCorrelatedKeyEqualitiesCore(expression, combinedScope, innerAllOpen, keys)

    PRIVATE STATIC METHOD ExtractCorrelatedKeyEqualitiesCore(expression AS SqlExpressionContext, ;
        combinedScope AS SqlAliasScope, innerAllOpen AS LOGIC, ;
        keys AS IList<SqlEqualityKeyFieldPair>) AS SqlExpressionContext
        IF expression == NULL
            RETURN NULL
        ENDIF
        IF expression IS SqlParenExpressionContext VAR paren
            VAR residual := ExtractCorrelatedKeyEqualitiesCore(paren:Expr, combinedScope, innerAllOpen, keys)
            IF residual == NULL
                RETURN NULL
            ENDIF
            RETURN SqlParenExpressionContext{} { Open := paren:Open, Expr := residual, Close := paren:Close }
        ENDIF
        IF expression IS SqlLogicExpressionContext VAR logicExpression .AND. logicExpression:Op:Type == XTokenType.AND
            VAR leftResidual := ExtractCorrelatedKeyEqualitiesCore(logicExpression:Left, combinedScope, innerAllOpen, keys)
            VAR rightResidual := ExtractCorrelatedKeyEqualitiesCore(logicExpression:Right, combinedScope, innerAllOpen, keys)
            IF leftResidual == NULL
                RETURN rightResidual
            ELSEIF rightResidual == NULL
                RETURN leftResidual
            ENDIF
            RETURN SqlLogicExpressionContext{} { Left := leftResidual, Op := logicExpression:Op, Right := rightResidual }
        ENDIF
        IF expression IS SqlCompareExpressionContext VAR compare .AND. compare:Op:Type == XTokenType.EQ .AND. ;
           compare:Left IS SqlNameExpressionContext VAR leftField .AND. ;
           compare:Right IS SqlNameExpressionContext VAR rightField
            IF TryClassifyCorrelationKeyField(leftField, combinedScope, innerAllOpen, OUT VAR leftInner, OUT VAR leftOuter) .AND. ;
               TryClassifyCorrelationKeyField(rightField, combinedScope, innerAllOpen, OUT VAR rightInner, OUT VAR rightOuter)
                IF leftInner .AND. rightOuter
                    keys:Add(SqlEqualityKeyFieldPair{rightField, leftField})
                    RETURN NULL
                ELSEIF rightInner .AND. leftOuter
                    keys:Add(SqlEqualityKeyFieldPair{leftField, rightField})
                    RETURN NULL
                ENDIF
            ENDIF
        ENDIF
        RETURN expression

    PRIVATE STATIC METHOD AreInnerScalarExpressionFieldsValid(expression AS SqlExpressionContext, ;
        innerAliases AS Dictionary<STRING,STRING>, innerTable AS STRING, innerRdd AS IRdd) AS LOGIC
        IF expression == NULL
            RETURN TRUE
        ENDIF
        IF expression IS SqlNameExpressionContext VAR field
            IF field:IsMemoryVariable(innerAliases)
                RETURN TRUE
            ENDIF
            IF !String.IsNullOrEmpty(field:Table)
                VAR resolved := ResolveSourceTable(field:Table, innerAliases)
                RETURN String.Equals(resolved, innerTable, StringComparison.OrdinalIgnoreCase) .AND. ;
                       innerRdd:FieldIndex(field:Name) > 0
            ENDIF
            RETURN innerRdd:FieldIndex(field:Name) > 0 .OR. XSharp.MemVar.TryGet(field:Name, OUT VAR _)
        ELSEIF expression IS SqlSubqueryExpressionContext
            RETURN FALSE
        ENDIF
        LOCAL valid := TRUE AS LOGIC
        expression:ForEachChild({ child => valid := valid .AND. AreInnerScalarExpressionFieldsValid(child, innerAliases, innerTable, innerRdd) })
        RETURN valid

    PRIVATE STATIC METHOD CopyCorrelationKey(rowValues AS USUAL[], keyCount AS INT, keyCopy OUT USUAL[]) AS LOGIC
        keyCopy := NULL
        FOR LOCAL index := 1 AS INT TO keyCount
            IF rowValues[index]:IsNull
                RETURN FALSE
            ENDIF
        NEXT
        keyCopy := USUAL[]{keyCount}
        FOR LOCAL index := 1 AS INT TO keyCount
            keyCopy[index] := rowValues[index]
        NEXT
        RETURN TRUE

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
            evaluator := SqlCorrelatedScalarEvaluator{FALSE, USUAL{DBNull.Value}, FALSE}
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
            CATCH AS Exception
                RETURN NULL
            END TRY
            IF valuePlan == NULL
                RETURN NULL
            ENDIF
        ENDIF

        LOCAL keyCount := correlationKeys:Count AS INT
        VAR values := Dictionary<USUAL[], USUAL>{SqlEqualityKeyComparer{}}
        LOCAL multiRowKeys := NULL AS HashSet<USUAL[]>
        LOCAL defaultValue := USUAL{DBNull.Value} AS USUAL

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

    PRIVATE STATIC METHOD NormalizeInMemorySubqueryValue(value AS USUAL) AS USUAL
        RETURN IIF(IsNil(value) .OR. value:IsNull, USUAL{DBNull.Value}, value)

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
        plan OUT SqlInMemorySubqueryPlan) AS LOGIC
        plan := NULL
        IF kind == SqlInMemorySubqueryKind.Exists
            ValidateExistsProjection(query, aliasScope)
        ENDIF

        LOCAL evalContext := SqlExpressionEvaluationContext{aliasScope, NULL, NULL, NULL, inheritedNulls} AS SqlExpressionEvaluationContext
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
                CATCH AS Exception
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
                    VAR groupEvalContext := SqlExpressionEvaluationContext{aliasScope, NULL, NULL, groupScope, inheritedNulls}
                    TRY
                        valuePlan := SqlExpressionExecutor.CompileValue(projExpr, groupEvalContext)
                    CATCH AS Exception
                        RETURN FALSE
                    END TRY
                ELSE
                    TRY
                        valuePlan := SqlExpressionExecutor.CompileValue(projExpr, evalContext)
                    CATCH AS Exception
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
            CATCH AS Exception
                IF kind == SqlInMemorySubqueryKind.Exists
                    THROW
                ENDIF
                RETURN FALSE
            END TRY
            LOCAL recordCount := (LONG)innerRdd:RecCount AS LONG
            IF recordCount > 0 .AND. RuntimeState.Optimize .AND. ;
               !ContainsPotentiallyVolatileExpression(query:WhereClause)
                VAR candidateBitmap := QueryOptimizer.OptimizeQuery(query:WhereClause, ;
                    recordCount, aliasScope, TRUE, innerTable)
                IF candidateBitmap != NULL .AND. !candidateBitmap:IsAllMatch()
                    innerBitmap := candidateBitmap
                ENDIF
            ENDIF
        ENDIF

        plan := SqlInMemorySubqueryPlan{} { ;
            InnerTable := innerTable, ;
            WherePlan := wherePlan, ;
            ValuePlan := valuePlan, ;
            AggregationContext := aggContext, ;
            GroupScope := groupScope, ;
            InferredFieldDefinition := inferredFieldDef, ;
            IsDistinct := query:IsDistinct, ;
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
                        liveNulls, result:ResultFieldDefinition, OUT cachedPlan)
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
            sourceWorkAreaScope:OpenDuplicateSources(outerScope:CollectAllTableNames())
            VAR inheritedNulls := outerScope:BuildInheritedNullExtendedTables(query:TableList)
            VAR innerTable := (STRING)query:TableList[0]
            VAR aliasScope := SqlAliasScope{query:TableAliases, outerScope:AliasScope}
            IF !SqlWorkAreaScope.TryEnter(innerTable, OUT VAR areaScope, OUT VAR innerRdd)
                RETURN FALSE
            ENDIF
            LOCAL savedRecNo := (LONG)innerRdd:RecNo AS LONG
            LOCAL wasBof := innerRdd:BoF AS LOGIC
            LOCAL wasEof := innerRdd:EoF AS LOGIC
            TRY
                IF !TryBuildInMemorySubqueryPlan(query, kind, aliasScope, innerTable, innerRdd, ;
                    inheritedNulls, result:ResultFieldDefinition, OUT VAR ephemeralPlan)
                    RETURN FALSE
                ENDIF
                RETURN RunInMemorySubqueryScanCore(ephemeralPlan, innerRdd, kind, result)
            FINALLY
                RestoreRecordPosition(innerRdd, savedRecNo, wasBof, wasEof)
                areaScope:Restore()
            END TRY
        FINALLY
            sourceWorkAreaScope:Dispose()
        END TRY

    PRIVATE STATIC METHOD RunInMemorySubqueryScan(plan AS SqlInMemorySubqueryPlan, kind AS SqlInMemorySubqueryKind, ;
        result AS SqlSubqueryResult) AS LOGIC
        IF !SqlWorkAreaScope.TryEnter(plan:InnerTable, OUT VAR areaScope, OUT VAR innerRdd)
            RETURN FALSE
        ENDIF
        LOCAL savedRecNo := (LONG)innerRdd:RecNo AS LONG
        LOCAL wasBof := innerRdd:BoF AS LOGIC
        LOCAL wasEof := innerRdd:EoF AS LOGIC
        TRY
            RETURN RunInMemorySubqueryScanCore(plan, innerRdd, kind, result)
        FINALLY
            RestoreRecordPosition(innerRdd, savedRecNo, wasBof, wasEof)
            areaScope:Restore()
        END TRY

    PRIVATE STATIC METHOD RunInMemorySubqueryScanCore(plan AS SqlInMemorySubqueryPlan, innerRdd AS IRdd, ;
        kind AS SqlInMemorySubqueryKind, result AS SqlSubqueryResult) AS LOGIC
        LOCAL recordCount := (LONG)innerRdd:RecCount AS LONG
        VAR bitmap := plan:InnerBitmap
        LOCAL emptyByBitmap := bitmap != NULL .AND. bitmap:NextMatch(1) == 0 AS LOGIC

        LOCAL aggGroup := NULL AS SqlAggregateGroup
        IF kind == SqlInMemorySubqueryKind.Scalar .AND. plan:AggregationContext != NULL
            aggGroup := SqlAggregateGroup{USUAL[]{0}, plan:AggregationContext:Aggregates, ;
                plan:AggregationContext:CurrencyAggregates, 0}
        ENDIF

        LOCAL foundExists := FALSE AS LOGIC
        LOCAL hasScalarValue := FALSE AS LOGIC
        LOCAL scalarValue := USUAL{DBNull.Value} AS USUAL
        LOCAL values := NULL AS List<USUAL>
        LOCAL distinctValues := NULL AS HashSet<USUAL>
        IF kind == SqlInMemorySubqueryKind.ValueList
            values := List<USUAL>{}
            IF plan:IsDistinct
                distinctValues := HashSet<USUAL>{SqlEqualityValueComparer.Instance}
            ENDIF
        ENDIF

        IF recordCount > 0 .AND. !emptyByBitmap
            LOCAL respectDeleted := SetDeleted() AS LOGIC
            LOCAL useDirectBitmap := bitmap != NULL .AND. SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd) AS LOGIC
            VAR predicate := plan:WherePlan

            IF useDirectBitmap
                LOCAL nextRec := bitmap:NextMatch(1) AS LONG
                DO WHILE nextRec > 0
                    innerRdd:GoTo((DWORD)nextRec)
                    IF !innerRdd:EoF .AND. (!respectDeleted .OR. !innerRdd:Deleted) .AND. ;
                       (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                        IF AccumulateInMemorySubqueryRow(plan, kind, aggGroup, REF foundExists, ;
                            REF hasScalarValue, REF scalarValue, values, distinctValues)
                            EXIT
                        ENDIF
                    ENDIF
                    nextRec := bitmap:NextMatch(nextRec + 1)
                ENDDO
            ELSE
                innerRdd:GoTop()
                DO WHILE !innerRdd:EoF
                    LOCAL currentRec := (LONG)innerRdd:RecNo AS LONG
                    IF (bitmap == NULL .OR. bitmap:GetMatchState(currentRec) == RecordBitmap.RecordMatchState.Match) .AND. ;
                       (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                        IF AccumulateInMemorySubqueryRow(plan, kind, aggGroup, REF foundExists, ;
                            REF hasScalarValue, REF scalarValue, values, distinctValues)
                            EXIT
                        ENDIF
                    ENDIF
                    innerRdd:Skip(1)
                ENDDO
            ENDIF
        ENDIF

        SWITCH kind
        CASE SqlInMemorySubqueryKind.Exists
            result:HasRows := foundExists
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.InMemoryExistsExecutions)
        CASE SqlInMemorySubqueryKind.Scalar
            IF plan:AggregationContext != NULL
                plan:GroupScope:CurrentGroup := aggGroup
                result:Value := NormalizeInMemorySubqueryValue(plan:ValuePlan:Value())
            ELSE
                result:Value := IIF(hasScalarValue, scalarValue, USUAL{DBNull.Value})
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
        kind AS SqlInMemorySubqueryKind, aggGroup AS SqlAggregateGroup, foundExists REF LOGIC, ;
        hasScalarValue REF LOGIC, scalarValue REF USUAL, values AS List<USUAL>, ;
        distinctValues AS HashSet<USUAL>) AS LOGIC
        SWITCH kind
        CASE SqlInMemorySubqueryKind.Exists
            foundExists := TRUE
            RETURN TRUE
        CASE SqlInMemorySubqueryKind.Scalar
            IF aggGroup != NULL
                UpdateGroup(aggGroup, plan:AggregationContext)
                RETURN FALSE
            ENDIF
            VAR val := NormalizeInMemorySubqueryValue(plan:ValuePlan:Value())
            IF hasScalarValue
                IF !plan:IsDistinct .OR. !SqlEqualityValueComparer.Instance:Equals(scalarValue, val)
                    THROW Error{"Scalar subquery returned more than one record"}
                ENDIF
            ELSE
                hasScalarValue := TRUE
                scalarValue := val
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

    PRIVATE STATIC METHOD ContainsInSubqueryExpression(expression AS SqlExpressionContext) AS LOGIC
        RETURN SqlExpressionAnalysis.Analyze(expression):ContainsSubquery

END CLASS
END NAMESPACE
