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

INTERNAL STATIC CLASS SqlCorrelationMemoization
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
        VAR field := SqlFieldInference.InferDerivedTableFieldDefinition(derivedQuery, pair:InnerField:Name)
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
        residualWhere := SqlCorrelationBinding.ExtractCorrelatedKeyEqualities(branch:WhereClause, ;
            branch:TableAliases, outerScope, correlationKeys)
        IF SqlCorrelationBinding.HasSingleBranchExternalReference(branch, outerScope, residualWhere)
            RETURN FALSE
        ELSEIF correlationKeys:Count == 0
            stableReferences := FALSE
            RETURN TRUE
        ENDIF

        outerEvalContext:DirectFieldScope := IIF(SqlSubqueryEligibility.CanBindSubqueryFields(outerScope, branch), outerScope:AliasScope, NULL)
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

    INTERNAL STATIC METHOD TryCreateMemo(subquery AS FoxSelectContext, ;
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
            IF !SqlInMemorySubquery.IsSimple(derived, SqlInMemorySubqueryKind.Scalar) .OR. ;
               !SqlSubqueryEligibility.CanSkipMaterializedExistsProjection(derived) .OR. !SqlExpressionSafety.CanSkipPredicate(derived:WhereClause, SqlAliasScope{derived:TableAliases}) .OR. ;
               derived:SourceBufferingExpressions:Any({ expr => expr != NULL })
                RETURN FALSE
            ENDIF
        NEXT
        VAR aliases := SqlAliasScope{query:TableAliases, outerScope:AliasScope}
        IF !SqlExpressionSafety.CanSkipPredicate(remainder, aliases) .OR. !SqlJoinEligibility.HasSafeJoinPredicates(query, aliases, query:TableList:Count > 2)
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
        SqlAggregateAnalysis.CollectAggregates(projection, aggregates)
        RETURN aggregates:Count == 0
END CLASS

END NAMESPACE
