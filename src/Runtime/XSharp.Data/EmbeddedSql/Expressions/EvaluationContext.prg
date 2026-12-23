//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

/// Supplies expression rendering details and per-execution subquery results to
/// the SQL expression executor.
INTERNAL CLASS SqlExpressionEvaluationContext
    INTERNAL CheckTarget AS IRdd
    INTERNAL UseSqlComparison := TRUE AS LOGIC
    INTERNAL ReuseValues AS LOGIC
    INTERNAL TableAliases AS IDictionary<STRING,STRING>
    INTERNAL DirectFieldScope AS SqlAliasScope
    INTERNAL GroupExpressionSourceResolver AS Func<SqlExpressionContext,STRING>
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL GroupScope AS SqlGroupEvaluationScope
    INTERNAL NullExtendedTables AS Dictionary<STRING,LOGIC>

    INTERNAL CONSTRUCTOR(tableAliases AS IDictionary<STRING,STRING>, ;
        groupExpressionSourceResolver := NULL AS Func<SqlExpressionContext,STRING>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore, ;
        groupScope := NULL AS SqlGroupEvaluationScope, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>, selectPlan := FALSE AS LOGIC)
        SELF:TableAliases := tableAliases
        SELF:ReuseValues := selectPlan .AND. RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
        SELF:GroupExpressionSourceResolver := groupExpressionSourceResolver
        SELF:SubqueryResults := subqueryResults
        SELF:GroupScope := groupScope
        SELF:NullExtendedTables := nullExtendedTables
        RETURN

    INTERNAL METHOD ResolveExpressionSource(expression AS SqlExpressionContext) AS STRING
        IF SELF:GroupExpressionSourceResolver != NULL
            RETURN SELF:GroupExpressionSourceResolver:Invoke(expression)
        ENDIF
        RETURN expression:ToResolvedString(SELF:TableAliases)
END CLASS

END NAMESPACE
