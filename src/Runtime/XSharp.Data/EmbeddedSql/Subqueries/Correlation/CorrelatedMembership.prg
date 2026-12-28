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

INTERNAL STATIC CLASS SqlCorrelationMembership
    PRIVATE STATIC METHOD TryBindGroups(query AS FoxSelectContext, outerScope AS SqlCorrelationScope, ;
        innerTable AS STRING, columns OUT HashSet<STRING>) AS LOGIC
        columns := NULL
        FOREACH VAR groupItem IN query:GroupByItems
            IF SqlSubqueryAnalysis.HasExternalSubqueryDependency(groupItem, query:TableAliases, outerScope, NULL, TRUE, query)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN SqlSubqueryEligibility.TryCollectSimpleGroupColumns(query, innerTable, OUT columns)

    INTERNAL STATIC METHOD TryCreateExists(query AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope) AS SqlCorrelatedExistsEvaluator
        IF outerScope == NULL
            RETURN NULL
        ENDIF
        IF (query:IsDistinct .OR. query:GroupByItems:Count > 0 .OR. query:UnionBranches:Count > 0) .AND. ;
           (!SqlSubqueryEligibility.CanSkipMaterializedExistsProjection(query) .OR. ;
            query:UnionBranches:Any({ branch => !SqlSubqueryEligibility.CanSkipMaterializedExistsProjection(branch) }))
            RETURN NULL
        ENDIF
        IF query:UnionBranches:Count == 0
            RETURN TryCreateExistsBranch(query, outerScope, outerScope:CanProbeCorrelation)
        ENDIF

        IF !SqlUnionSchema.AreUnionBranchSchemasCompatible(query, outerScope, FALSE, OUT VAR _)
            RETURN NULL
        ENDIF

        VAR evaluators := List<SqlCorrelatedExistsEvaluator>{query:UnionBranches:Count + 1}
        LOCAL alwaysTrue := FALSE AS LOGIC
        FOR VAR branchIndex := 0 TO query:UnionBranches:Count
            VAR branch := SqlUnionPlan.UnionBranchAt(query, branchIndex)
            IF SqlCorrelationBinding.HasSingleBranchExternalReference(branch, outerScope, branch:WhereClause)
                VAR branchEval := TryCreateExistsBranch(branch, outerScope)
                IF branchEval == NULL
                    RETURN NULL
                ENDIF
                evaluators:Add(branchEval)
            ELSE
                VAR tempResult := SqlSubqueryResult{}
                IF !SqlInMemorySubquery.TryExecute(branch, SqlInMemorySubqueryKind.Exists, NULL, FALSE, tempResult, TRUE)
                    RETURN NULL
                ENDIF
                IF tempResult:HasRows
                    alwaysTrue := TRUE
                ENDIF
            ENDIF
        NEXT

        IF alwaysTrue
            RETURN SqlCorrelatedExistsEvaluator{TRUE}
        ENDIF
        IF evaluators:Count == 1
            RETURN evaluators[0]
        ENDIF
        RETURN SqlCorrelatedExistsEvaluator{evaluators:ToArray()}

    PRIVATE STATIC METHOD TryCreateExistsBranch(query AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, allowProbe := FALSE AS LOGIC) AS SqlCorrelatedExistsEvaluator
        IF outerScope == NULL .OR. !SqlCorrelationBinding.SupportsBranch(query) .OR. ;
           query:SelectList:Any({ item => SqlExpressionAnalysis.Analyze(item):ContainsSubquery .OR. ;
               SqlSubqueryAnalysis.HasExternalSubqueryDependency(item, query:TableAliases, outerScope, NULL, FALSE, query) })
            RETURN NULL
        ENDIF
        VAR innerTable := (STRING)query:TableList[0]
        IF !Used(innerTable)
            RETURN NULL
        ENDIF
        IF query:GroupByItems:Count > 0
            IF !TryBindGroups(query, outerScope, innerTable, OUT VAR groupColumns)
                RETURN NULL
            ENDIF
            FOREACH VAR item IN query:SelectList
                IF SqlExpressionContext.Unwrap(item) IS SqlNameExpressionContext VAR field .AND. !groupColumns:Contains(field:Name)
                    RETURN NULL
                ENDIF
            NEXT
        ENDIF

        IF !SqlCorrelationBinding.TryBind(query, outerScope, allowProbe, OUT VAR scan)
            RETURN NULL
        ENDIF
        scan:ExistsOnly := TRUE
        SqlSubqueryEligibility.ValidateExistsProjection(query)
        VAR keys := SqlKeySet{SqlEqualityKeyComparer{}}
        SqlCorrelationScan.Run(scan, { key =>
            IF !keys:Contains(key)
                keys:Add((USUAL[])key:Clone())
            ENDIF
        })
        RETURN SqlCorrelatedExistsEvaluator{keys, scan:Keys:CreateProbe()}

    INTERNAL STATIC METHOD TryCreateMembership(inExpression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope) AS ISqlMembership
        VAR subquery := inExpression:Subquery
        IF outerScope == NULL .OR. (inExpression:IsQuantified() .AND. ;
           (!outerScope:CanProbeCorrelation .OR. subquery:UnionBranches:Count > 0 .OR. inExpression:Op:Type == XTokenType.DOLLAR))
            RETURN NULL
        ENDIF
        IF subquery:UnionBranches:Count == 0
            RETURN TryCreateMembershipBranch(inExpression, subquery, outerScope, ;
                outerScope:CanProbeCorrelation)
        ENDIF

        IF !SqlUnionSchema.AreUnionBranchSchemasCompatible(subquery, outerScope, TRUE, OUT VAR mergedField)
            RETURN NULL
        ENDIF

        VAR outerValueExpr := SqlExpressionContext.Unwrap(inExpression:ValueExpression)
        IF !(outerValueExpr IS SqlNameExpressionContext VAR outerValue) .OR. ;
           !outerScope:AliasScope:TryResolveField(outerValue, OUT VAR resolvedOuterTable, OUT VAR _, FALSE) .OR. ;
           !Used(resolvedOuterTable)
            RETURN NULL
        ENDIF

        VAR evaluators := List<ISqlMembership>{subquery:UnionBranches:Count + 1}
        FOR VAR branchIndex := 0 TO subquery:UnionBranches:Count
            VAR branch := SqlUnionPlan.UnionBranchAt(subquery, branchIndex)
            IF SqlCorrelationBinding.HasSingleBranchExternalReference(branch, outerScope, branch:WhereClause)
                VAR branchEval := TryCreateMembershipBranch(inExpression, branch, outerScope, FALSE, mergedField)
                IF branchEval == NULL
                    RETURN NULL
                ENDIF
                evaluators:Add(branchEval)
            ELSE
                IF branch:SelectList:Count != 1 .OR. branch:TableList:Count != 1
                    RETURN NULL
                ENDIF
                VAR branchValueExpr := SqlExpressionContext.Unwrap(branch:SelectList[0])
                VAR branchTable := (STRING)branch:TableList[0]
                VAR branchScope := SqlAliasScope{branch:TableAliases}
                IF !(branchValueExpr IS SqlNameExpressionContext VAR branchField) .OR. ;
                   !Used(branchTable) .OR. ;
                   !branchScope:TryResolveField(branchField, OUT VAR resolvedBranchTable, OUT VAR _, FALSE) .OR. ;
                   !resolvedBranchTable:Equals(branchTable, StringComparison.OrdinalIgnoreCase) .OR. ;
                   !SqlKeySemantics.FieldsCompatible(resolvedOuterTable, outerValue:Name, branchTable, branchField:Name)
                    RETURN NULL
                ENDIF
                VAR tempResult := SqlSubqueryResult{}
                IF !SqlInMemorySubquery.TryExecute(branch, SqlInMemorySubqueryKind.ValueList, NULL, FALSE, tempResult, TRUE)
                    RETURN NULL
                ENDIF
                USING VAR captured := tempResult:Values ASTYPE SqlScalarRows
                IF tempResult:Values != NULL .AND. tempResult:Values:Count > 0
                    VAR staticBucket := SqlMembershipBucket{}
                    FOREACH VAR val IN tempResult:Values
                        staticBucket:Add(SqlSelectProjection.UnionValue(val, mergedField))
                    NEXT
                    evaluators:Add(staticBucket)
                ENDIF
            ENDIF
        NEXT

        IF evaluators:Count == 1
            RETURN evaluators[0]
        ENDIF
        RETURN SqlCorrelatedInEvaluator{evaluators:ToArray()}

    PRIVATE STATIC METHOD TryCreateMembershipBranch(inExpression AS SqlSubqueryExpressionContext, ;
        subquery AS FoxSelectContext, outerScope AS SqlCorrelationScope, allowProbe := FALSE AS LOGIC, ;
        mergedField := NULL AS SqlFieldDefinition) AS SqlCorrelatedInEvaluator
        IF outerScope == NULL .OR. subquery:SelectList:Count != 1 .OR. !SqlCorrelationBinding.SupportsBranch(subquery)
            RETURN NULL
        ENDIF

        VAR outerValueExpr := SqlExpressionContext.Unwrap(inExpression:ValueExpression)
        VAR innerValueExpr := SqlExpressionContext.Unwrap(subquery:SelectList[0])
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
        IF !SqlKeySemantics.FieldsCompatible(resolvedOuterTable, outerValue:Name, innerTable, innerValue:Name)
            RETURN NULL
        ENDIF
        IF subquery:GroupByItems:Count > 0
            IF !TryBindGroups(subquery, outerScope, innerTable, OUT VAR groupColumns) .OR. ;
               !groupColumns:Contains(innerValue:Name)
                RETURN NULL
            ENDIF
        ENDIF

        VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
        LOCAL valueFieldPos := IIF(innerRdd != NULL, (INT)innerRdd:FieldIndex(innerValue:Name), 0) AS INT
        IF valueFieldPos <= 0 .OR. !SqlCorrelationBinding.TryBind(subquery, outerScope, allowProbe, OUT VAR scan, valueFieldPos)
            RETURN NULL
        ENDIF
        VAR valueField := innerRdd:GetField(valueFieldPos)
        IF valueField:FieldType == DbFieldType.DateTime .AND. valueField:IsNullable
            RETURN NULL
        ENDIF

        VAR order := XTokenType.EQ
        IF inExpression:IsQuantified()
            // Only reorder comparisons when all values have compatible, stable SQL semantics.
            VAR probe := SqlFieldBinding.ResolveSelectField(outerValue, outerScope:AliasScope, OUT VAR outerRdd, TRUE)
            IF scan:OuterField == NULL .OR. probe == NULL .OR. !SqlCorrelationBinding.StableCorrelationSources(outerRdd, innerRdd)
                RETURN NULL
            ENDIF
            VAR op := inExpression:Op:Type
            IF op != XTokenType.EQ .AND. op != XTokenType.NEQ .AND. op != XTokenType.POUND
                IF !SqlKeySemantics.SupportsOrderedKey(probe) .OR. !SqlKeySemantics.SupportsOrderedKey(valueField) .OR. ;
                   probe:FieldType != valueField:FieldType
                    RETURN NULL
                ENDIF
                order := SqlMembershipBucket.ExtremumOperator(op, inExpression:LeadingToken:Type == XTokenType.ALL)
            ENDIF
        ENDIF

        VAR rows := SqlMembershipRows{order}
        VAR buckets := SqlHashMap<SqlMembershipBucket>{rows}
        VAR keyBuffer := USUAL[]{scan:Keys:KeyPlans:Count}
        SqlCorrelationScan.Run(scan, { rowValues =>
            System.Array.Copy(rowValues, 1, keyBuffer, 0, keyBuffer:Length)
            VAR found := buckets:TryGetValue(keyBuffer, OUT VAR bucket, OUT VAR index)
            bucket ??= SqlMembershipBucket{order, rows:Shared}
            bucket:Add(IIF(mergedField == NULL, rowValues[1], SqlSelectProjection.UnionValue(rowValues[1], mergedField)))
            IF !found
                buckets:Add((USUAL[])keyBuffer:Clone(), bucket)
            ELSE
                buckets:Save(index, bucket)
            ENDIF
        })
        IF order != XTokenType.EQ
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.QuantifiedExtrema)
        ENDIF
        RETURN SqlCorrelatedInEvaluator{scan:Keys:CreateProbe(), buckets}

END CLASS
END NAMESPACE
