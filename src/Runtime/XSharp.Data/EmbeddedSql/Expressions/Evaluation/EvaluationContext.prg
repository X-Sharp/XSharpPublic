//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

/// Supplies expression rendering details and per-execution subquery results to
/// the SQL expression executor.
INTERNAL CLASS SqlExpressionEvaluationContext
    INTERNAL INITONLY Dialect AS SqlDialectEvaluator
    INTERNAL CheckTarget AS IRdd
    INTERNAL UseSqlComparison := TRUE AS LOGIC
    INTERNAL ReuseValues AS LOGIC
    INTERNAL TableAliases AS IDictionary<STRING,STRING>
    INTERNAL DirectFieldScope AS SqlAliasScope
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL GroupScope AS SqlGroupEvaluationScope
    INTERNAL GroupColumnError := SqlErrorCode.InvalidGroupByClause AS SqlErrorCode
    INTERNAL NullExtendedTables AS Dictionary<STRING,LOGIC>

    INTERNAL CONSTRUCTOR(tableAliases AS IDictionary<STRING,STRING>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore, ;
        groupScope := NULL AS SqlGroupEvaluationScope, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>, selectPlan := FALSE AS LOGIC, ;
        evaluator := NULL AS SqlDialectEvaluator)
        SELF:Dialect := evaluator ?? SqlDialectEvaluator.Current
        SELF:TableAliases := tableAliases
        SELF:ReuseValues := selectPlan .AND. RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
        SELF:SubqueryResults := subqueryResults
        SELF:GroupScope := groupScope
        SELF:NullExtendedTables := nullExtendedTables
        RETURN
END CLASS

END NAMESPACE
