//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

/// Holds the active aggregate group during single-compile grouped expression evaluation.
INTERNAL CLASS SqlGroupEvaluationScope
    INTERNAL SelectContext AS FoxSelectContext
    INTERNAL AggregationContext AS SqlAggregateExecution
    INTERNAL CurrentGroup AS SqlAggregateGroup
    INTERNAL ResolvingAliases AS HashSet<STRING>

    INTERNAL ChildCorrelationScope AS SqlCorrelationScope
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL TableNames AS IList<STRING>
    INTERNAL OuterJoinState AS SqlOuterJoinRuntimeState

    INTERNAL CONSTRUCTOR(selectContext AS FoxSelectContext, aggregationContext AS SqlAggregateExecution)
        SELF:SelectContext := selectContext
        SELF:AggregationContext := aggregationContext
        RETURN

    INTERNAL METHOD BindCorrelations(scope AS SqlCorrelationScope, results AS SqlSubqueryResultStore, ;
        tables AS IList<STRING>, outer AS SqlOuterJoinRuntimeState) AS VOID
        SELF:ChildCorrelationScope := scope
        SELF:SubqueryResults := results
        SELF:TableNames := tables
        SELF:OuterJoinState := outer
        VAR query := SELF:SelectContext
        FOREACH VAR expression IN query:SelectList
            SELF:RegisterGroupSubqueries(expression)
        NEXT
        SELF:RegisterGroupSubqueries(query:HavingClause)
        FOREACH VAR item IN query:OrderByClause
            SELF:RegisterGroupSubqueries(item:Expression)
        NEXT
        RETURN

    PRIVATE METHOD RegisterGroupSubqueries(expression AS SqlExpressionContext, ;
        inputRow := FALSE AS LOGIC) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        VAR rowScope := inputRow .OR. expression IS SqlAggregateExpressionContext
        expression:ForEachChild({ child => SELF:RegisterGroupSubqueries(child, rowScope) })
        IF expression IS SqlSubqueryExpressionContext VAR node .AND. SqlSubqueryAnalysis.HasExternalSubqueryReference(node:Subquery, SELF:ChildCorrelationScope)
            IF !rowScope
                // Duplicate and derived sources have distinct work areas only after binding.
                VAR query := SELF:SelectContext
                IF (query:GroupByItems:Count > 0 .OR. node:IsScalar()) .AND. ;
                   SqlSubqueryAnalysis.HasUngroupedOuterReferenceInQuery(node:Subquery, query, SELF:ChildCorrelationScope:AliasScope)
                    THROW SqlColumnValidation.UngroupedCorrelationError()
                ENDIF
                SELF:AggregationContext:Grouping:NeedsSourcePositions := TRUE
            ENDIF
            SELF:SubqueryResults:GetOrCreate(node):Execution:GroupState := SELF
        ENDIF
        RETURN
END CLASS

END NAMESPACE
