//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.VFP

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD HasCorrelatedInSubquery(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF HasCorrelatedInSubquery(subqueryExpression:ValueExpression, outerScope)
                RETURN TRUE
            ENDIF
            IF HasExternalSubqueryReference(subqueryExpression:Subquery, outerScope)
                ValidateSubqueryReferences(subqueryExpression:Subquery, outerScope)
                RETURN TRUE
            ENDIF
            RETURN FALSE
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. HasCorrelatedInSubquery(child, outerScope) })
        RETURN found

    PRIVATE STATIC METHOD ContainsTableValue(aliases AS IDictionary<STRING,STRING>, tableName AS STRING) AS LOGIC
        IF aliases == NULL .OR. String.IsNullOrEmpty(tableName)
            RETURN FALSE
        ENDIF
        FOREACH VAR candidate IN aliases:Values
            IF candidate:Equals(tableName, StringComparison.OrdinalIgnoreCase)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD ContainsTableValueInScope(scope AS SqlAliasScope, tableName AS STRING) AS LOGIC
        IF scope == NULL .OR. String.IsNullOrEmpty(tableName)
            RETURN FALSE
        ENDIF
        LOCAL current := scope AS SqlAliasScope
        DO WHILE current != NULL
            IF ContainsTableValue(current:TableAliases, tableName)
                RETURN TRUE
            ENDIF
            current := current:Parent
        ENDDO
        RETURN FALSE

    PRIVATE STATIC METHOD FieldExistsInAliases(aliases AS IDictionary<STRING,STRING>, fieldName AS STRING) AS LOGIC
        IF aliases == NULL .OR. String.IsNullOrEmpty(fieldName)
            RETURN FALSE
        ENDIF
        FOREACH VAR candidate IN aliases:Values
            VAR rdd := SqlWorkarea.TryGetRdd(candidate)
            IF rdd != NULL .AND. rdd:FieldIndex(fieldName) > 0
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD IsInnerSelectAlias(fieldName AS STRING, query AS FoxSelectContext) AS LOGIC
        IF query == NULL .OR. query:FieldSelectionList == NULL .OR. String.IsNullOrEmpty(fieldName)
            RETURN FALSE
        ENDIF
        FOREACH VAR item IN query:FieldSelectionList
            IF !String.IsNullOrEmpty(item:Alias) .AND. ;
               fieldName:Equals(item:Alias, StringComparison.OrdinalIgnoreCase)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD IsUnboundMemoryVariableDependency(dependency AS STRING, ;
        innerAliases AS IDictionary<STRING,STRING>, ;
        localShadow := NULL AS SqlAliasScope, ;
        outerScope := NULL AS SqlCorrelationScope) AS LOGIC
        IF !String.Equals(dependency, "m", StringComparison.OrdinalIgnoreCase)
            RETURN FALSE
        ENDIF
        IF innerAliases != NULL .AND. ;
           (innerAliases:ContainsKey(dependency) .OR. ContainsTableValue(innerAliases, dependency))
            RETURN FALSE
        ENDIF
        IF localShadow != NULL .AND. ;
           (localShadow:ContainsAliasKey(dependency) .OR. ContainsTableValueInScope(localShadow, dependency))
            RETURN FALSE
        ENDIF
        IF outerScope != NULL .AND. ;
           (outerScope:AliasScope:ContainsAliasKey(dependency) .OR. ContainsTableValueInScope(outerScope:AliasScope, dependency))
            RETURN FALSE
        ENDIF
        RETURN !Used(dependency)

    PRIVATE STATIC METHOD IsOuterScopeQualifier(qualifier AS STRING, outerScope AS SqlCorrelationScope) AS LOGIC
        RETURN outerScope != NULL .AND. ;
               (outerScope:AliasScope:ContainsAliasKey(qualifier) .OR. ;
                ContainsTableValueInScope(outerScope:AliasScope, qualifier))

    PRIVATE STATIC METHOD ValidateSubqueryReferences(subquery AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope) AS VOID
        IF subquery == NULL
            RETURN
        ENDIF
        FOREACH VAR expression IN subquery:SelectList
            ValidateSubqueryExpressionQualifiers(expression, subquery:TableAliases, outerScope)
        NEXT
        ValidateSubqueryExpressionQualifiers(subquery:WhereClause, subquery:TableAliases, outerScope)
        ValidateSubqueryExpressionQualifiers(subquery:HavingClause, subquery:TableAliases, outerScope)
        ValidateSubqueryExpressionQualifiers(subquery:TopExpression, subquery:TableAliases, outerScope)
        FOREACH VAR groupItem IN subquery:GroupByItems
            ValidateSubqueryExpressionQualifiers(groupItem, subquery:TableAliases, outerScope)
        NEXT
        FOREACH VAR joinContext IN subquery:Joins
            ValidateSubqueryExpressionQualifiers(joinContext:OnClause, subquery:TableAliases, outerScope)
        NEXT
        FOREACH VAR orderItem IN subquery:OrderByClause
            ValidateSubqueryExpressionQualifiers(orderItem:Expression, subquery:TableAliases, outerScope)
        NEXT
        FOREACH VAR branch IN subquery:UnionBranches
            ValidateSubqueryReferences(branch, outerScope)
        NEXT
        RETURN

    PRIVATE STATIC METHOD ValidateSubqueryExpressionQualifiers(expression AS SqlExpressionContext, ;
        innerAliases AS Dictionary<STRING,STRING>, outerScope AS SqlCorrelationScope) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlWildcardExpressionContext VAR wildcard
            IF !String.IsNullOrEmpty(wildcard:Table) .AND. ;
               !innerAliases:ContainsKey(wildcard:Table) .AND. ;
               !ContainsTableValue(innerAliases, wildcard:Table)
                THROW Error{"Invalid alias specification: " + wildcard:Table}
            ENDIF
            RETURN
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpression
            IF !String.IsNullOrEmpty(nameExpression:Table) .AND. ;
               !IsLocalSubqueryQualifier(nameExpression:Table, innerAliases, NULL, outerScope) .AND. ;
               !IsOuterScopeQualifier(nameExpression:Table, outerScope)
                THROW Error{"Unknown table alias in subquery: " + nameExpression:Table}
            ENDIF
            RETURN
        ENDIF
        expression:ForEachChild({ child => ValidateSubqueryExpressionQualifiers(child, innerAliases, outerScope) })
        RETURN

    PRIVATE STATIC METHOD ContainsScalarSubquery(expression AS SqlExpressionContext) AS LOGIC
        RETURN SqlExpressionAnalysis.Analyze(expression):ContainsScalarOrQuantifiedSubquery

    PRIVATE STATIC METHOD ValidateNestedSubqueries(expression AS SqlExpressionContext, ;
        parentScope AS SqlCorrelationScope) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        expression:ForEachChild({ child => ValidateNestedSubqueries(child, parentScope) })
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. ;
           subqueryExpression:Subquery != NULL
            VAR child := subqueryExpression:Subquery
            ValidateSubqueryReferences(child, parentScope)
            ValidateSelectSubqueries(child, parentScope)
        ENDIF
        RETURN

    // Keep the parser syntax-focused. VFP rejects logical special-function
    // results when used with arithmetic operators; validate that semantic
    // mismatch here before row execution so empty sources behave consistently.
    PRIVATE STATIC METHOD ValidateSpecialFunctionArithmetic(query AS FoxSelectContext) AS VOID
        IF query == NULL
            RETURN
        ENDIF
        FOREACH VAR expression IN query:SelectList
            ValidateSpecialFunctionArithmeticExpression(expression)
        NEXT
        ValidateSpecialFunctionArithmeticExpression(query:WhereClause)
        ValidateSpecialFunctionArithmeticExpression(query:HavingClause)
        FOREACH VAR groupItem IN query:GroupByItems
            ValidateSpecialFunctionArithmeticExpression(groupItem)
        NEXT
        FOREACH VAR orderItem IN query:OrderByClause
            ValidateSpecialFunctionArithmeticExpression(orderItem:Expression)
        NEXT
        FOREACH VAR join IN query:Joins
            ValidateSpecialFunctionArithmeticExpression(join:OnClause)
        NEXT
        FOREACH VAR derivedTable IN query:DerivedTables
            ValidateSpecialFunctionArithmetic(derivedTable:Value)
        NEXT
        FOREACH VAR unionBranch IN query:UnionBranches
            ValidateSpecialFunctionArithmetic(unionBranch)
        NEXT
        RETURN

    PRIVATE STATIC METHOD ValidateSpecialFunctionArithmeticExpression(expression AS SqlExpressionContext) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlBinaryExpressionContext VAR binaryExpression
            IF binaryExpression:Op:Type:IsArithmeticOperator() .AND. ;
               (IsSpecialFunctionValue(binaryExpression:Left) .OR. ;
                IsSpecialFunctionValue(binaryExpression:Right))
                THROW Error{Gencode.EG_DATATYPE, "SQL", "Operator/operand type mismatch"}
            ENDIF
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            IF (prefixExpression:Op:Type == XTokenType.PLUS .OR. ;
                prefixExpression:Op:Type == XTokenType.MINUS) .AND. ;
               IsSpecialFunctionValue(prefixExpression:Expr)
                THROW Error{Gencode.EG_DATATYPE, "SQL", "Operator/operand type mismatch"}
            ENDIF
        ELSEIF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            ValidateSpecialFunctionArithmetic(subqueryExpression:Subquery)
        ENDIF
        expression:ForEachChild({ child => ValidateSpecialFunctionArithmeticExpression(child) })
        RETURN

    PRIVATE STATIC METHOD IsSpecialFunctionValue(expression AS SqlExpressionContext) AS LOGIC
        IF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN IsSpecialFunctionValue(parenExpression:Expr)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall .AND. ;
               functionCall:FunctionToken != NULL
            RETURN functionCall:FunctionToken:Type == XTokenType.ISNULL .OR. ;
                   functionCall:FunctionToken:Type == XTokenType.INLIST
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD ValidateSelectSubqueries(query AS FoxSelectContext, ;
        outerScope := NULL AS SqlCorrelationScope) AS VOID
        IF outerScope == NULL
            ValidateSpecialFunctionArithmetic(query)
        ENDIF
        ValidateSelectTableBuffering(query)
        VAR nextScope := SqlCorrelationScope.Create(query:TableAliases, NULL, outerScope)
        FOREACH VAR derivedEntry IN query:DerivedTables
            IF HasExternalSubqueryReference(derivedEntry:Value, nextScope)
                THROW Error{"Derived table subqueries cannot be correlated"}
            ENDIF
            ValidateSelectSubqueries(derivedEntry:Value, NULL)
        NEXT
        FOREACH VAR expression IN query:SelectList
            IF HasCorrelatedProjectionSubquery(expression, nextScope) .AND. IsAggregateSelect(query)
                ValidateCorrelatedProjectionGrouping(expression, query, nextScope)
            ENDIF
            ValidateNestedSubqueries(expression, nextScope)
        NEXT
        ValidateNestedSubqueries(query:WhereClause, nextScope)
        ValidateNestedSubqueries(query:HavingClause, nextScope)
        FOREACH VAR groupItem IN query:GroupByItems
            ValidateNestedSubqueries(groupItem, nextScope)
        NEXT
        FOREACH VAR orderItem IN query:OrderByClause
            ValidateNestedSubqueries(orderItem:Expression, nextScope)
        NEXT
        FOREACH VAR joinContext IN query:Joins
            ValidateNestedSubqueries(joinContext:OnClause, nextScope)
        NEXT
        FOREACH VAR branch IN query:UnionBranches
            ValidateSelectSubqueries(branch, outerScope)
        NEXT
        RETURN

    PRIVATE STATIC METHOD HasCorrelatedProjectionSubquery(expression AS SqlExpressionContext, ;
        outerScope := NULL AS SqlCorrelationScope) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. subqueryExpression:Subquery != NULL
            IF HasCorrelatedProjectionSubquery(subqueryExpression:ValueExpression, outerScope) .OR. ;
               HasExternalSubqueryReference(subqueryExpression:Subquery, outerScope)
                RETURN TRUE
            ENDIF
            RETURN FALSE
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. HasCorrelatedProjectionSubquery(child, outerScope) })
        RETURN found

    PRIVATE STATIC METHOD IsAggregateSelect(query AS FoxSelectContext) AS LOGIC
        IF query:GroupByItems:Count > 0
            RETURN TRUE
        ENDIF
        VAR aggregates := List<SqlAggregateExpressionContext>{}
        FOREACH VAR expression IN query:SelectList
            CollectAggregates(expression, aggregates)
        NEXT
        CollectAggregates(query:HavingClause, aggregates)
        FOREACH VAR orderItem IN query:OrderByClause
            CollectAggregates(orderItem:Expression, aggregates)
        NEXT
        RETURN aggregates:Count > 0

    PRIVATE STATIC METHOD ValidateCorrelatedProjectionGrouping(expression AS SqlExpressionContext, ;
            parentQuery AS FoxSelectContext, parentScope AS SqlCorrelationScope) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            VAR subquery := scalarExpression:Subquery
            IF HasExternalSubqueryReference(subquery, parentScope) .AND. ;
               HasUngroupedOuterReferenceInQuery(subquery, parentQuery, parentScope, NULL)
                THROW Error{"Correlated scalar projection references must appear in GROUP BY"}
            ENDIF
        ENDIF
        expression:ForEachChild({ child => ValidateCorrelatedProjectionGrouping(child, parentQuery, parentScope) })
        RETURN

    PRIVATE STATIC METHOD HasUngroupedOuterReferenceInQuery(subquery AS FoxSelectContext, ;
            parentQuery AS FoxSelectContext, parentScope AS SqlCorrelationScope, ;
            localShadow AS SqlAliasScope) AS LOGIC
        IF subquery == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR expr IN subquery:SelectList
            IF HasUngroupedOuterReference(expr, subquery:TableAliases, parentQuery, parentScope, localShadow, FALSE, subquery)
                RETURN TRUE
            ENDIF
        NEXT
        IF HasUngroupedOuterReference(subquery:WhereClause, subquery:TableAliases, parentQuery, parentScope, localShadow, FALSE, subquery) .OR. ;
           HasUngroupedOuterReference(subquery:HavingClause, subquery:TableAliases, parentQuery, parentScope, localShadow, TRUE, subquery) .OR. ;
           HasUngroupedOuterReference(subquery:TopExpression, subquery:TableAliases, parentQuery, parentScope, localShadow, FALSE, subquery)
            RETURN TRUE
        ENDIF
        FOREACH VAR groupItem IN subquery:GroupByItems
            IF HasUngroupedOuterReference(groupItem, subquery:TableAliases, parentQuery, parentScope, localShadow, TRUE, subquery)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR joinContext IN subquery:Joins
            IF HasUngroupedOuterReference(joinContext:OnClause, subquery:TableAliases, parentQuery, parentScope, localShadow, FALSE, subquery)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN subquery:OrderByClause
            IF HasUngroupedOuterReference(orderItem:Expression, subquery:TableAliases, parentQuery, parentScope, localShadow, TRUE, subquery)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR branch IN subquery:UnionBranches
            IF HasUngroupedOuterReferenceInQuery(branch, parentQuery, parentScope, localShadow)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD HasUngroupedOuterReference(expression AS SqlExpressionContext, ;
            innerAliases AS Dictionary<STRING,STRING>, parentQuery AS FoxSelectContext, ;
            parentScope AS SqlCorrelationScope, localShadow AS SqlAliasScope, ;
            allowInnerSelectAliases AS LOGIC, innerQuery AS FoxSelectContext) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR nestedSubquery
            IF HasUngroupedOuterReference(nestedSubquery:ValueExpression, innerAliases, parentQuery, parentScope, localShadow, allowInnerSelectAliases, innerQuery)
                RETURN TRUE
            ENDIF
            VAR extendedShadow := SqlAliasScope{innerAliases, localShadow}
            RETURN HasUngroupedOuterReferenceInQuery(nestedSubquery:Subquery, parentQuery, parentScope, extendedShadow)
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpression
            IF nameExpression:IsMemoryVariable(parentScope?:AliasScope)
                RETURN FALSE
            ENDIF
            LOCAL resolvedReference := NULL AS STRING
            IF !String.IsNullOrEmpty(nameExpression:Table)
                IF !innerAliases:ContainsKey(nameExpression:Table) .AND. ;
                   (localShadow == NULL .OR. !localShadow:ContainsAliasKey(nameExpression:Table)) .AND. ;
                   parentQuery:TableAliases:ContainsKey(nameExpression:Table)
                    resolvedReference := nameExpression:ToResolvedString(parentQuery:TableAliases)
                ENDIF
            ELSEIF (!allowInnerSelectAliases .OR. !IsInnerSelectAlias(nameExpression:Name, innerQuery)) .AND. ;
                   !FieldExistsInAliases(innerAliases, nameExpression:Name) .AND. ;
                   (localShadow == NULL .OR. !localShadow:HasField(nameExpression:Name)) .AND. ;
                   FieldExistsInAliases(parentQuery:TableAliases, nameExpression:Name)
                resolvedReference := nameExpression:ToResolvedString(parentQuery:TableAliases)
            ENDIF
            IF resolvedReference != NULL
                FOREACH VAR groupItem IN parentQuery:GroupByItems
                    VAR resolvedGroupExpression := ResolveGroupItem(groupItem, parentQuery)
                    VAR resolvedGroup := resolvedGroupExpression:ToResolvedString(parentQuery:TableAliases)
                    IF resolvedReference:Equals(resolvedGroup, StringComparison.OrdinalIgnoreCase)
                        RETURN FALSE
                    ENDIF
                NEXT
                RETURN TRUE
            ENDIF
            RETURN FALSE
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. ;
            HasUngroupedOuterReference(child, innerAliases, parentQuery, parentScope, localShadow, allowInnerSelectAliases, innerQuery) })
        RETURN found

    PRIVATE STATIC METHOD HasExternalSubqueryReference(selectCtx AS FoxSelectContext, ;
        outerScope := NULL AS SqlCorrelationScope, localShadow := NULL AS SqlAliasScope) AS LOGIC
        IF selectCtx == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR expression IN selectCtx:SelectList
            IF HasExternalSubqueryDependency(expression, selectCtx:TableAliases, outerScope, localShadow, FALSE, selectCtx)
                RETURN TRUE
            ENDIF
        NEXT
        IF HasExternalSubqueryDependency(selectCtx:WhereClause, selectCtx:TableAliases, outerScope, localShadow, FALSE, selectCtx) .OR. ;
           HasExternalSubqueryDependency(selectCtx:HavingClause, selectCtx:TableAliases, outerScope, localShadow, TRUE, selectCtx) .OR. ;
           HasExternalSubqueryDependency(selectCtx:TopExpression, selectCtx:TableAliases, outerScope, localShadow, FALSE, selectCtx)
            RETURN TRUE
        ENDIF
        FOREACH VAR expression IN selectCtx:GroupByItems
            IF HasExternalSubqueryDependency(expression, selectCtx:TableAliases, outerScope, localShadow, TRUE, selectCtx)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR joinContext IN selectCtx:Joins
            IF HasExternalSubqueryDependency(joinContext:OnClause, selectCtx:TableAliases, outerScope, localShadow, FALSE, selectCtx)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            IF HasExternalSubqueryDependency(orderItem:Expression, selectCtx:TableAliases, outerScope, localShadow, TRUE, selectCtx)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR branch IN selectCtx:UnionBranches
            IF HasExternalSubqueryReference(branch, outerScope, localShadow)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD IsLocalSubqueryQualifier(qualifier AS STRING, ;
            innerAliases AS IDictionary<STRING,STRING>, ;
            localShadow AS SqlAliasScope, ;
            outerScope AS SqlCorrelationScope) AS LOGIC
        IF innerAliases != NULL .AND. innerAliases:ContainsKey(qualifier)
            RETURN TRUE
        ENDIF
        IF localShadow != NULL .AND. localShadow:ContainsAliasKey(qualifier)
            RETURN TRUE
        ENDIF
        IF IsUnboundMemoryVariableDependency(qualifier, innerAliases, localShadow, outerScope)
            RETURN TRUE
        ENDIF
        // When an enclosing query explicitly owns the qualifier (e.g., outer FROM emp
        // vs inner FROM emp m referencing emp.Id), treat it as correlated rather
        // than matching the inner table's backing name.
        IF outerScope != NULL .AND. outerScope:AliasScope:ContainsAliasKey(qualifier)
            RETURN FALSE
        ENDIF
        IF ContainsTableValue(innerAliases, qualifier)
            RETURN TRUE
        ENDIF
        RETURN localShadow != NULL .AND. ContainsTableValueInScope(localShadow, qualifier)

    PRIVATE STATIC METHOD HasExternalSubqueryDependency(expression AS SqlExpressionContext, ;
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
            IF allowInnerSelectAliases .AND. IsInnerSelectAlias(nameExpression:Name, innerQuery)
                RETURN FALSE
            ENDIF
            IF FieldExistsInAliases(aliases, nameExpression:Name) .OR. ;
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
