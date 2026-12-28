//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlSubqueryAnalysis

    INTERNAL STATIC METHOD HasCorrelatedInSubquery(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF HasCorrelatedInSubquery(subqueryExpression:ValueExpression, outerScope)
                RETURN TRUE
            ENDIF
            IF HasExternalSubqueryReference(subqueryExpression:Subquery, outerScope)
                SqlColumnValidation.ValidateSubqueryReferences(subqueryExpression:Subquery, outerScope)
                RETURN TRUE
            ENDIF
            RETURN FALSE
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. HasCorrelatedInSubquery(child, outerScope) })
        RETURN found

    INTERNAL STATIC METHOD IsOuterScopeQualifier(qualifier AS STRING, outerScope AS SqlCorrelationScope) AS LOGIC
        RETURN outerScope != NULL .AND. outerScope:AliasScope:TryResolveQualifiedTable(qualifier, OUT VAR _, OUT VAR _)

    INTERNAL STATIC METHOD IsAggregateSelect(query AS FoxSelectContext) AS LOGIC
        RETURN query:GroupByItems:Count > 0 .OR. SqlAggregateAnalysis.CollectSelectAggregates(query):Count > 0

    INTERNAL STATIC METHOD HasUngroupedOuterReferenceInQuery(subquery AS FoxSelectContext, ;
        owner AS FoxSelectContext, parentScope AS SqlAliasScope, ownerDepth := 1 AS INT) AS LOGIC
        IF subquery == NULL
            RETURN FALSE
        ENDIF
        VAR scope := SqlAliasScope{subquery:TableAliases, parentScope}
        IF SqlBranchExpressions.Any(subquery, subquery:WhereClause, { expr, allowAliases => ;
            HasUngroupedOuterReference(expr, subquery, allowAliases, scope, owner, ownerDepth, OUT VAR _) })
            RETURN TRUE
        ENDIF
        FOREACH VAR branch IN subquery:UnionBranches
            IF HasUngroupedOuterReferenceInQuery(branch, owner, parentScope, ownerDepth)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD HasUngroupedOuterReference(expression AS SqlExpressionContext, ;
        query AS FoxSelectContext, allowAliases AS LOGIC, scope AS SqlAliasScope, ;
        owner AS FoxSelectContext, ownerDepth AS INT, ownerOnly OUT LOGIC) AS LOGIC
        ownerOnly := TRUE
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpr
            ownerOnly := (String.IsNullOrEmpty(nameExpr:Table) .OR. scope:ContainsAliasKey(nameExpr:Table)) .AND. ;
                !(allowAliases .AND. SqlExpressionAnalysis.TrySelectAlias(nameExpr, query, OUT VAR _)) .AND. ;
                scope:TryResolveField(nameExpr, OUT VAR _, OUT VAR depth, FALSE) .AND. depth == ownerDepth
            IF !ownerOnly
                RETURN FALSE
            ENDIF
        ELSE
            LOCAL ungrouped := FALSE AS LOGIC
            LOCAL onlyOuter := TRUE AS LOGIC
            expression:ForEachChild({ child =>
                IF HasUngroupedOuterReference(child, query, allowAliases, scope, owner, ownerDepth, OUT VAR childOuter)
                    ungrouped := TRUE
                ENDIF
                onlyOuter := onlyOuter .AND. childOuter
            })
            ownerOnly := onlyOuter
            IF expression IS SqlSubqueryExpressionContext VAR nested
                ownerOnly := FALSE
                RETURN ungrouped .OR. HasUngroupedOuterReferenceInQuery(nested:Subquery, owner, scope, ownerDepth + 1)
            ENDIF
            IF !ungrouped .OR. !ownerOnly
                RETURN ungrouped
            ENDIF
        ENDIF
        // Match a whole group key only when no inner name shadows one of its operands.
        FOREACH VAR item IN owner:GroupByItems
            IF SqlGroupExpression.Matches(expression, SqlAggregateAnalysis.ResolveGroupItem(item, owner), owner:TableAliases)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    INTERNAL STATIC METHOD HasSingleBranchExternalReference(branch AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, whereClause AS SqlExpressionContext, localShadow := NULL AS SqlAliasScope) AS LOGIC
        RETURN SqlBranchExpressions.Any(branch, whereClause, { expr, allowAliases => ;
            HasExternalSubqueryDependency(expr, branch:TableAliases, outerScope, localShadow, allowAliases, branch) })

    INTERNAL STATIC METHOD IsCorrelatedBranch(query AS FoxSelectContext, index AS INT, outerScope AS SqlCorrelationScope, ;
        branch OUT FoxSelectContext) AS LOGIC
        branch := SqlSelectBranch.UnionBranchAt(query, index)
        RETURN HasSingleBranchExternalReference(branch, outerScope, branch:WhereClause)

    INTERNAL STATIC METHOD HasExternalSubqueryReference(selectCtx AS FoxSelectContext, ;
        outerScope := NULL AS SqlCorrelationScope, localShadow := NULL AS SqlAliasScope) AS LOGIC
        IF selectCtx == NULL
            RETURN FALSE
        ENDIF
        IF HasSingleBranchExternalReference(selectCtx, outerScope, selectCtx:WhereClause, localShadow)
            RETURN TRUE
        ENDIF
        FOREACH VAR branch IN selectCtx:UnionBranches
            IF HasExternalSubqueryReference(branch, outerScope, localShadow)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    INTERNAL STATIC METHOD IsLocalSubqueryQualifier(qualifier AS STRING, ;
            innerAliases AS IDictionary<STRING,STRING>, ;
            localShadow AS SqlAliasScope, ;
            outerScope AS SqlCorrelationScope) AS LOGIC
        IF innerAliases != NULL .AND. innerAliases:ContainsKey(qualifier)
            RETURN TRUE
        ENDIF
        IF localShadow != NULL .AND. localShadow:ContainsAliasKey(qualifier)
            RETURN TRUE
        ENDIF
        // When an enclosing query explicitly owns the qualifier (e.g., outer FROM emp
        // vs inner FROM emp m referencing emp.Id), treat it as correlated rather
        // than matching the inner table's backing name.
        IF outerScope != NULL .AND. outerScope:AliasScope:ContainsAliasKey(qualifier)
            RETURN FALSE
        ENDIF
        IF SqlAliasScope.HasTableName(innerAliases, qualifier) .OR. ;
           (localShadow != NULL .AND. localShadow:TryResolveQualifiedTable(qualifier, OUT VAR _, OUT VAR _))
            RETURN TRUE
        ENDIF
        // The m. prefix denotes a variable only when no scope or open work area owns it.
        RETURN SqlAliasScope.IsMemoryVariable(qualifier, innerAliases) .AND. ;
               !IsOuterScopeQualifier(qualifier, outerScope) .AND. !Used(qualifier)

    INTERNAL STATIC METHOD HasExternalSubqueryDependency(expression AS SqlExpressionContext, ;
            aliases AS IDictionary<STRING,STRING>, ;
            outerScope := NULL AS SqlCorrelationScope, ;
            localShadow := NULL AS SqlAliasScope, ;
            allowInnerSelectAliases := FALSE AS LOGIC, ;
            innerQuery := NULL AS FoxSelectContext) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR nestedSubquery
            IF HasExternalSubqueryDependency(nestedSubquery:ValueExpression, aliases, outerScope, localShadow, allowInnerSelectAliases, innerQuery)
                RETURN TRUE
            ENDIF
            VAR extendedShadow := SqlAliasScope{aliases, localShadow}
            RETURN HasExternalSubqueryReference(nestedSubquery:Subquery, outerScope, extendedShadow)
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpression
            IF !String.IsNullOrEmpty(nameExpression:Table)
                RETURN !IsLocalSubqueryQualifier(nameExpression:Table, aliases, localShadow, outerScope)
            ENDIF
            IF outerScope == NULL .OR. String.IsNullOrEmpty(nameExpression:Name)
                RETURN FALSE
            ENDIF
            IF allowInnerSelectAliases .AND. SqlExpressionAnalysis.TrySelectAlias(nameExpression, innerQuery, OUT VAR _)
                RETURN FALSE
            ENDIF
            IF SqlAliasScope.HasField(aliases, nameExpression:Name) .OR. ;
               (localShadow != NULL .AND. localShadow:HasField(nameExpression:Name))
                RETURN FALSE
            ENDIF
            RETURN outerScope:AliasScope:HasField(nameExpression:Name)
        ELSEIF expression IS SqlWildcardExpressionContext VAR wildcardExpression
            IF !String.IsNullOrEmpty(wildcardExpression:Table)
                RETURN !IsLocalSubqueryQualifier(wildcardExpression:Table, aliases, localShadow, outerScope)
            ENDIF
            RETURN FALSE
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. ;
            HasExternalSubqueryDependency(child, aliases, outerScope, localShadow, allowInnerSelectAliases, innerQuery) })
        RETURN found

END CLASS
END NAMESPACE
