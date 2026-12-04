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
        tableAliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF HasExternalSubqueryReference(subqueryExpression:Subquery, tableAliases)
                IF HasUnsupportedSubqueryCorrelation(subqueryExpression:Subquery, tableAliases)
                    LOCAL subqueryKind := DescribeSubqueryKind(subqueryExpression) AS STRING
                    THROW Error{"Only references to the immediate outer query in a " + subqueryKind + " WHERE clause are supported"}
                ENDIF
                RETURN TRUE
            ENDIF
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. HasCorrelatedInSubquery(child, tableAliases) })
        RETURN found

    PRIVATE STATIC METHOD DescribeSubqueryKind(subqueryExpression AS SqlSubqueryExpressionContext) AS STRING
        IF subqueryExpression:IsScalar()
            RETURN "scalar subquery"
        ELSEIF subqueryExpression:IsExists()
            RETURN "EXISTS subquery"
        ELSEIF subqueryExpression:IsIn()
            RETURN "IN subquery"
        ELSEIF subqueryExpression:IsQuantified()
            RETURN "quantified subquery"
        ENDIF
        RETURN "subquery"

    PRIVATE STATIC METHOD ContainsTableValue(aliases AS Dictionary<STRING,STRING>, tableName AS STRING) AS LOGIC
        IF aliases == NULL .OR. String.IsNullOrEmpty(tableName)
            RETURN FALSE
        ENDIF
        FOREACH VAR candidate IN aliases:Values
            IF candidate:Equals(tableName, StringComparison.OrdinalIgnoreCase)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD IsUnboundMemoryVariableDependency(dependency AS STRING, ;
        innerAliases AS Dictionary<STRING,STRING>, ;
        outerAliases := NULL AS Dictionary<STRING,STRING>) AS LOGIC
        IF !String.Equals(dependency, "m", StringComparison.OrdinalIgnoreCase)
            RETURN FALSE
        ENDIF
        IF innerAliases != NULL .AND. ;
           (innerAliases:ContainsKey(dependency) .OR. ContainsTableValue(innerAliases, dependency))
            RETURN FALSE
        ENDIF
        IF outerAliases != NULL .AND. ;
           (outerAliases:ContainsKey(dependency) .OR. ContainsTableValue(outerAliases, dependency))
            RETURN FALSE
        ENDIF
        RETURN !Used(dependency)

    PRIVATE STATIC METHOD HasUnsupportedSubqueryCorrelation(subquery AS FoxSelectContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>) AS LOGIC
        // This incremental implementation supports correlation only from the
        // subquery WHERE clause to aliases in its immediate parent SELECT.
        FOREACH VAR expression IN subquery:SelectList
            IF HasExternalSubqueryDependency(expression, subquery:TableAliases, outerTableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        IF HasExternalSubqueryDependency(subquery:HavingClause, subquery:TableAliases, outerTableAliases)
            RETURN TRUE
        ENDIF
        FOREACH VAR expression IN subquery:GroupByItems
            IF HasExternalSubqueryDependency(expression, subquery:TableAliases, outerTableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR join IN subquery:Joins
            IF HasExternalSubqueryDependency(join:OnClause, subquery:TableAliases, outerTableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN subquery:OrderByClause
            IF HasExternalSubqueryDependency(orderItem:Expression, subquery:TableAliases, outerTableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        IF subquery:UnionBranches:Count > 0 .OR. subquery:WhereClause == NULL
            RETURN TRUE
        ENDIF
        VAR qualifiers := List<STRING>{}
        CollectQualifiedTableReferences(subquery:WhereClause, qualifiers)
        FOREACH VAR qualifier IN qualifiers
            IF IsLocalSubqueryQualifier(qualifier, subquery:TableAliases, outerTableAliases)
                LOOP
            ENDIF
            IF !outerTableAliases:ContainsKey(qualifier) .AND. ;
               !ContainsTableValue(outerTableAliases, qualifier)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    // Validate lexical scopes before correlation aliases are temporarily added
    // to a subquery. Otherwise a grandparent can appear to be its parent.
    PRIVATE STATIC METHOD ContainsScalarSubquery(expression AS SqlExpressionContext) AS LOGIC
        RETURN SqlExpressionAnalysis.Analyze(expression):ContainsScalarOrQuantifiedSubquery

    PRIVATE STATIC METHOD ValidateNestedSubqueries(expression AS SqlExpressionContext, ;
        parentAliases AS Dictionary<STRING,STRING>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        expression:ForEachChild({ child => ValidateNestedSubqueries(child, parentAliases) })
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. ;
           subqueryExpression:Subquery != NULL
            VAR child := subqueryExpression:Subquery
            IF HasExternalSubqueryReference(child, parentAliases) .AND. HasUnsupportedSubqueryCorrelation(child, parentAliases)
                THROW Error{"Only references to the immediate outer query in a subquery WHERE clause are supported"}
            ENDIF
            ValidateSelectSubqueries(child)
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

    PRIVATE STATIC METHOD ValidateSelectSubqueries(query AS FoxSelectContext) AS VOID
        ValidateSpecialFunctionArithmetic(query)
        FOREACH VAR derivedEntry IN query:DerivedTables
            IF HasExternalSubqueryReference(derivedEntry:Value)
                THROW Error{"Derived table subqueries cannot be correlated"}
            ENDIF
            ValidateSelectSubqueries(derivedEntry:Value)
        NEXT
        FOREACH VAR expression IN query:SelectList
            IF HasCorrelatedProjectionSubquery(expression, query:TableAliases) .AND. IsAggregateSelect(query)
                ValidateCorrelatedProjectionGrouping(expression, query)
            ENDIF
            ValidateNestedSubqueries(expression, query:TableAliases)
        NEXT
        ValidateNestedSubqueries(query:WhereClause, query:TableAliases)
        ValidateNestedSubqueries(query:HavingClause, query:TableAliases)
        FOREACH VAR orderItem IN query:OrderByClause
            ValidateNestedSubqueries(orderItem:Expression, query:TableAliases)
        NEXT
        FOREACH VAR joinContext IN query:Joins
            ValidateNestedSubqueries(joinContext:OnClause, query:TableAliases)
        NEXT
        FOREACH VAR branch IN query:UnionBranches
            ValidateSelectSubqueries(branch)
        NEXT
        RETURN

    PRIVATE STATIC METHOD HasCorrelatedProjectionSubquery(expression AS SqlExpressionContext, ;
        outerAliases := NULL AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. subqueryExpression:Subquery != NULL
            IF HasExternalSubqueryReference(subqueryExpression:Subquery, outerAliases)
                RETURN TRUE
            ENDIF
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. HasCorrelatedProjectionSubquery(child, outerAliases) })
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
            parentQuery AS FoxSelectContext) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            VAR subquery := scalarExpression:Subquery
            IF HasExternalSubqueryReference(subquery, parentQuery:TableAliases) .AND. ;
               HasUngroupedOuterReference(subquery:WhereClause, subquery:TableAliases, parentQuery)
                THROW Error{"Correlated scalar projection references must appear in GROUP BY"}
            ENDIF
        ENDIF
        expression:ForEachChild({ child => ValidateCorrelatedProjectionGrouping(child, parentQuery) })
        RETURN

    PRIVATE STATIC METHOD HasUngroupedOuterReference(expression AS SqlExpressionContext, ;
            innerAliases AS Dictionary<STRING,STRING>, parentQuery AS FoxSelectContext) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpression
            IF !String.IsNullOrEmpty(nameExpression:Table) .AND. ;
               !innerAliases:ContainsKey(nameExpression:Table) .AND. ;
               parentQuery:TableAliases:ContainsKey(nameExpression:Table)
                VAR resolvedReference := nameExpression:ToResolvedString(parentQuery:TableAliases)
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
        expression:ForEachChild({ child => found := found .OR. HasUngroupedOuterReference(child, innerAliases, parentQuery) })
        RETURN found

    PRIVATE STATIC METHOD HasExternalSubqueryReference(selectCtx AS FoxSelectContext, ;
        outerAliases := NULL AS Dictionary<STRING,STRING>) AS LOGIC
        FOREACH VAR expression IN selectCtx:SelectList
            IF HasExternalSubqueryDependency(expression, selectCtx:TableAliases, outerAliases)
                RETURN TRUE
            ENDIF
        NEXT
        IF HasExternalSubqueryDependency(selectCtx:WhereClause, selectCtx:TableAliases, outerAliases) .OR. ;
           HasExternalSubqueryDependency(selectCtx:HavingClause, selectCtx:TableAliases, outerAliases)
            RETURN TRUE
        ENDIF
        FOREACH VAR expression IN selectCtx:GroupByItems
            IF HasExternalSubqueryDependency(expression, selectCtx:TableAliases, outerAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR join IN selectCtx:Joins
            IF HasExternalSubqueryDependency(join:OnClause, selectCtx:TableAliases, outerAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            IF HasExternalSubqueryDependency(orderItem:Expression, selectCtx:TableAliases, outerAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR branch IN selectCtx:UnionBranches
            IF HasExternalSubqueryReference(branch, outerAliases)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD IsLocalSubqueryQualifier(qualifier AS STRING, ;
            innerAliases AS Dictionary<STRING,STRING>, ;
            outerAliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF innerAliases != NULL .AND. innerAliases:ContainsKey(qualifier)
            RETURN TRUE
        ENDIF
        IF IsUnboundMemoryVariableDependency(qualifier, innerAliases, outerAliases)
            RETURN TRUE
        ENDIF
        // When an outer query explicitly owns the qualifier (e.g., outer FROM emp
        // vs inner FROM emp m referencing emp.Id), treat it as correlated rather
        // than matching the inner table's backing name.
        IF outerAliases != NULL .AND. outerAliases:ContainsKey(qualifier)
            RETURN FALSE
        ENDIF
        RETURN ContainsTableValue(innerAliases, qualifier)

    PRIVATE STATIC METHOD CollectQualifiedTableReferences(expression AS SqlExpressionContext, ;
            qualifiers AS IList<STRING>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpression
            IF !String.IsNullOrEmpty(nameExpression:Table)
                qualifiers:Add(nameExpression:Table)
            ENDIF
            RETURN
        ELSEIF expression IS SqlWildcardExpressionContext VAR wildcardExpression
            IF !String.IsNullOrEmpty(wildcardExpression:Table)
                qualifiers:Add(wildcardExpression:Table)
            ENDIF
            RETURN
        ENDIF
        expression:ForEachChild({ child => CollectQualifiedTableReferences(child, qualifiers) })
        RETURN

    PRIVATE STATIC METHOD HasExternalSubqueryDependency(expression AS SqlExpressionContext, ;
            aliases AS Dictionary<STRING,STRING>, ;
            outerAliases := NULL AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        VAR qualifiers := List<STRING>{}
        CollectQualifiedTableReferences(expression, qualifiers)
        FOREACH VAR qualifier IN qualifiers
            IF !IsLocalSubqueryQualifier(qualifier, aliases, outerAliases)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

END CLASS
END NAMESPACE
