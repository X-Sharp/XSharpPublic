//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using XSharp.Data.Query
using XSharp.Parsers
using System.Collections.Generic

BEGIN NAMESPACE XSharp.VFP

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD HasCorrelatedInSubquery(expression AS SqlExpressionContext, ;
        tableAliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF HasExternalSubqueryReference(subqueryExpression:Subquery)
                IF HasUnsupportedSubqueryCorrelation(subqueryExpression:Subquery, tableAliases)
                    LOCAL subqueryKind := "subquery" AS STRING
                    IF subqueryExpression:IsScalar()
                        subqueryKind := "scalar subquery"
                    ELSEIF subqueryExpression:IsExists()
                        subqueryKind := "EXISTS subquery"
                    ELSEIF subqueryExpression:IsIn()
                        subqueryKind := "IN subquery"
                    ELSEIF subqueryExpression:IsQuantified()
                        subqueryKind := "quantified subquery"
                    ENDIF
                    THROW Error{"Only references to the immediate outer query in a " + subqueryKind + " WHERE clause are supported"}
                ENDIF
                RETURN TRUE
            ENDIF
            RETURN FALSE
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN HasCorrelatedInSubquery(parenExpression:Expr, tableAliases)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN HasCorrelatedInSubquery(prefixExpression:Expr, tableAliases)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN HasCorrelatedInSubquery(binaryExpression:Left, tableAliases) .OR. ;
                   HasCorrelatedInSubquery(binaryExpression:Right, tableAliases)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF HasCorrelatedInSubquery(child, tableAliases)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD HasUnsupportedSubqueryCorrelation(subquery AS FoxSelectContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>) AS LOGIC
        // This incremental implementation supports correlation only from the
        // subquery WHERE clause to aliases in its immediate parent SELECT.
        FOREACH VAR expression IN subquery:SelectList
            IF HasExternalSubqueryDependency(expression, subquery:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        IF HasExternalSubqueryDependency(subquery:HavingClause, subquery:TableAliases)
            RETURN TRUE
        ENDIF
        FOREACH VAR expression IN subquery:GroupByItems
            IF HasExternalSubqueryDependency(expression, subquery:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR join IN subquery:Joins
            IF HasExternalSubqueryDependency(join:OnClause, subquery:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN subquery:OrderByClause
            IF HasExternalSubqueryDependency(orderItem:Expression, subquery:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        IF subquery:UnionBranches:Count > 0
            RETURN TRUE
        ENDIF
        IF subquery:WhereClause == NULL
            RETURN TRUE
        ENDIF
        FOREACH VAR dependency IN subquery:WhereClause:GetTableDependencies(subquery:TableAliases)
            LOCAL isInnerTable := FALSE AS LOGIC
            FOREACH VAR innerTable IN subquery:TableAliases:Values
                IF innerTable:Equals(dependency, StringComparison.OrdinalIgnoreCase)
                    isInnerTable := TRUE
                    EXIT
                ENDIF
            NEXT
            IF isInnerTable
                LOOP
            ENDIF
            IF !outerTableAliases:ContainsKey(dependency)
                LOCAL isOuterTable := FALSE AS LOGIC
                FOREACH VAR outerTable IN outerTableAliases:Values
                    IF outerTable:Equals(dependency, StringComparison.OrdinalIgnoreCase)
                        isOuterTable := TRUE
                        EXIT
                    ENDIF
                NEXT
                IF !isOuterTable
                    RETURN TRUE
                ENDIF
            ENDIF
        NEXT
        RETURN FALSE

    // Validate lexical scopes before correlation aliases are temporarily added
    // to a subquery. Otherwise a grandparent can appear to be its parent.
    PRIVATE STATIC METHOD ContainsScalarSubquery(expression AS SqlExpressionContext) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. ;
           (subqueryExpression:IsScalar() .OR. subqueryExpression:IsQuantified())
            RETURN TRUE
        ELSEIF expression IS SqlParenExpressionContext VAR paren
            RETURN ContainsScalarSubquery(paren:Expr)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN ContainsScalarSubquery(prefix:Expr)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            RETURN ContainsScalarSubquery(binary:Left) .OR. ContainsScalarSubquery(binary:Right)
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR item IN composite:Exprs
                IF ContainsScalarSubquery(item)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    // The direct IN renderer produces a WHERE-safe Boolean, where UNKNOWN is
    // false. Applying NOT to that value would incorrectly turn UNKNOWN into
    // true, so wrapped membership predicates must use the three-value evaluator.
    PRIVATE STATIC METHOD ContainsNegatedMembership(expression AS SqlExpressionContext, ;
        negated := FALSE AS LOGIC) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ELSEIF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. subqueryExpression:IsIn()
            RETURN negated
        ELSEIF expression IS SqlInListExpressionContext
            RETURN negated
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN ContainsNegatedMembership(prefix:Expr, negated .OR. prefix:Op:Type == XTokenType.NOT)
        ELSEIF expression IS SqlParenExpressionContext VAR paren
            RETURN ContainsNegatedMembership(paren:Expr, negated)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            RETURN ContainsNegatedMembership(binary:Left, negated) .OR. ;
                   ContainsNegatedMembership(binary:Right, negated)
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR child IN composite:Exprs
                IF ContainsNegatedMembership(child, negated)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD ValidateNestedSubqueries(expression AS SqlExpressionContext, ;
        parentAliases AS Dictionary<STRING,STRING>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        LOCAL child := NULL AS FoxSelectContext
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF subqueryExpression:IsIn() .OR. subqueryExpression:IsQuantified()
                ValidateNestedSubqueries(subqueryExpression:ValueExpression, parentAliases)
            ENDIF
            child := subqueryExpression:Subquery
        ELSEIF expression IS SqlParenExpressionContext VAR paren
            ValidateNestedSubqueries(paren:Expr, parentAliases)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            ValidateNestedSubqueries(prefix:Expr, parentAliases)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            ValidateNestedSubqueries(binary:Left, parentAliases)
            ValidateNestedSubqueries(binary:Right, parentAliases)
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR item IN composite:Exprs
                ValidateNestedSubqueries(item, parentAliases)
            NEXT
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            FOREACH VAR argument IN functionCall:Exprs
                ValidateNestedSubqueries(argument, parentAliases)
            NEXT
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregate
            ValidateNestedSubqueries(aggregate:Argument, parentAliases)
        ELSEIF expression IS SqlInListExpressionContext VAR inList
            ValidateNestedSubqueries(inList:ValueExpression, parentAliases)
            FOREACH VAR item IN inList:Items
                ValidateNestedSubqueries(item, parentAliases)
            NEXT
        ENDIF
        IF child != NULL
            IF HasExternalSubqueryReference(child) .AND. HasUnsupportedSubqueryCorrelation(child, parentAliases)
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
            IF IsArithmeticOperator(binaryExpression:Op:Type) .AND. ;
               (IsSpecialFunctionValue(binaryExpression:Left) .OR. ;
                IsSpecialFunctionValue(binaryExpression:Right))
                THROW Error{Gencode.EG_DATATYPE, "SQL", "Operator/operand type mismatch"}
            ENDIF
            ValidateSpecialFunctionArithmeticExpression(binaryExpression:Left)
            ValidateSpecialFunctionArithmeticExpression(binaryExpression:Right)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            IF (prefixExpression:Op:Type == XTokenType.PLUS .OR. ;
                prefixExpression:Op:Type == XTokenType.MINUS) .AND. ;
               IsSpecialFunctionValue(prefixExpression:Expr)
                THROW Error{Gencode.EG_DATATYPE, "SQL", "Operator/operand type mismatch"}
            ENDIF
            ValidateSpecialFunctionArithmeticExpression(prefixExpression:Expr)
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            ValidateSpecialFunctionArithmeticExpression(parenExpression:Expr)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            FOREACH VAR argument IN functionCall:Exprs
                ValidateSpecialFunctionArithmeticExpression(argument)
            NEXT
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            ValidateSpecialFunctionArithmeticExpression(aggregateExpression:Argument)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            ValidateSpecialFunctionArithmeticExpression(subqueryExpression:ValueExpression)
            ValidateSpecialFunctionArithmetic(subqueryExpression:Subquery)
        ELSEIF expression IS SqlInListExpressionContext VAR inListExpression
            ValidateSpecialFunctionArithmeticExpression(inListExpression:ValueExpression)
            FOREACH VAR item IN inListExpression:Items
                ValidateSpecialFunctionArithmeticExpression(item)
            NEXT
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                ValidateSpecialFunctionArithmeticExpression(child)
            NEXT
        ENDIF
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

    PRIVATE STATIC METHOD IsArithmeticOperator(operatorType AS XTokenType) AS LOGIC
        RETURN operatorType == XTokenType.PLUS .OR. operatorType == XTokenType.MINUS .OR. ;
               operatorType == XTokenType.MULT .OR. operatorType == XTokenType.DIV .OR. ;
               operatorType == XTokenType.MOD .OR. operatorType == XTokenType.EXP

    PRIVATE STATIC METHOD ValidateSelectSubqueries(query AS FoxSelectContext) AS VOID
        ValidateSpecialFunctionArithmetic(query)
        FOREACH VAR derivedEntry IN query:DerivedTables
            IF HasExternalSubqueryReference(derivedEntry:Value)
                THROW Error{"Derived table subqueries cannot be correlated"}
            ENDIF
            ValidateSelectSubqueries(derivedEntry:Value)
        NEXT
        FOREACH VAR expression IN query:SelectList
            IF HasCorrelatedProjectionSubquery(expression) .AND. IsAggregateSelect(query)
                ValidateCorrelatedProjectionGrouping(expression, query)
            ENDIF
            ValidateNestedSubqueries(expression, query:TableAliases)
        NEXT
        ValidateNestedSubqueries(query:WhereClause, query:TableAliases)
        FOREACH VAR branch IN query:UnionBranches
            ValidateSelectSubqueries(branch)
        NEXT
        RETURN

    PRIVATE STATIC METHOD HasCorrelatedProjectionSubquery(expression AS SqlExpressionContext) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            RETURN HasExternalSubqueryReference(scalarExpression:Subquery)
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN HasCorrelatedProjectionSubquery(parenExpression:Expr)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN HasCorrelatedProjectionSubquery(prefixExpression:Expr)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN HasCorrelatedProjectionSubquery(binaryExpression:Left) .OR. ;
                   HasCorrelatedProjectionSubquery(binaryExpression:Right)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF HasCorrelatedProjectionSubquery(child)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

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
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            VAR subquery := scalarExpression:Subquery
            IF HasExternalSubqueryReference(subquery) .AND. ;
               HasUngroupedOuterReference(subquery:WhereClause, subquery:TableAliases, parentQuery)
                THROW Error{"Correlated scalar projection references must appear in GROUP BY"}
            ENDIF
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            ValidateCorrelatedProjectionGrouping(parenExpression:Expr, parentQuery)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            ValidateCorrelatedProjectionGrouping(prefixExpression:Expr, parentQuery)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            ValidateCorrelatedProjectionGrouping(binaryExpression:Left, parentQuery)
            ValidateCorrelatedProjectionGrouping(binaryExpression:Right, parentQuery)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                ValidateCorrelatedProjectionGrouping(child, parentQuery)
            NEXT
        ENDIF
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
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN HasUngroupedOuterReference(parenExpression:Expr, innerAliases, parentQuery)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN HasUngroupedOuterReference(prefixExpression:Expr, innerAliases, parentQuery)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN HasUngroupedOuterReference(binaryExpression:Left, innerAliases, parentQuery) .OR. ;
                   HasUngroupedOuterReference(binaryExpression:Right, innerAliases, parentQuery)
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN HasUngroupedOuterReference(aggregateExpression:Argument, innerAliases, parentQuery)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF HasUngroupedOuterReference(child, innerAliases, parentQuery)
                    RETURN TRUE
                ENDIF
            NEXT
        ELSEIF expression IS SqlInListExpressionContext VAR inListExpression
            IF HasUngroupedOuterReference(inListExpression:ValueExpression, innerAliases, parentQuery)
                RETURN TRUE
            ENDIF
            FOREACH VAR item IN inListExpression:Items
                IF HasUngroupedOuterReference(item, innerAliases, parentQuery)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD HasExternalSubqueryReference(selectCtx AS FoxSelectContext) AS LOGIC
        FOREACH VAR expression IN selectCtx:SelectList
            IF HasExternalSubqueryDependency(expression, selectCtx:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        IF HasExternalSubqueryDependency(selectCtx:WhereClause, selectCtx:TableAliases) .OR. ;
           HasExternalSubqueryDependency(selectCtx:HavingClause, selectCtx:TableAliases)
            RETURN TRUE
        ENDIF
        FOREACH VAR expression IN selectCtx:GroupByItems
            IF HasExternalSubqueryDependency(expression, selectCtx:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR join IN selectCtx:Joins
            IF HasExternalSubqueryDependency(join:OnClause, selectCtx:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            IF HasExternalSubqueryDependency(orderItem:Expression, selectCtx:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR branch IN selectCtx:UnionBranches
            IF HasExternalSubqueryReference(branch)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD HasExternalSubqueryDependency(expression AS SqlExpressionContext, ;
            aliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR dependency IN expression:GetTableDependencies(aliases)
            LOCAL found := FALSE AS LOGIC
            FOREACH VAR tableName IN aliases:Values
                IF tableName:Equals(dependency, StringComparison.OrdinalIgnoreCase)
                    found := TRUE
                    EXIT
                ENDIF
            NEXT
            IF !found
                RETURN TRUE
            ENDIF
        NEXT
        IF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN HasExternalSubqueryDependency(parenExpression:Expr, aliases)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN HasExternalSubqueryDependency(prefixExpression:Expr, aliases)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN HasExternalSubqueryDependency(binaryExpression:Left, aliases) .OR. ;
                   HasExternalSubqueryDependency(binaryExpression:Right, aliases)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF HasExternalSubqueryDependency(child, aliases)
                    RETURN TRUE
                ENDIF
            NEXT
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN HasExternalSubqueryDependency(aggregateExpression:Argument, aliases)
        ELSEIF expression IS SqlInListExpressionContext VAR inListExpression
            IF HasExternalSubqueryDependency(inListExpression:ValueExpression, aliases)
                RETURN TRUE
            ENDIF
            FOREACH VAR item IN inListExpression:Items
                IF HasExternalSubqueryDependency(item, aliases)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

END CLASS
END NAMESPACE
