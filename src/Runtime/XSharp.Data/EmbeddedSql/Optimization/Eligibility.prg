//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlOptimizationEligibility
    INTERNAL STATIC METHOD CanOptimize(outerScope := NULL AS SqlCorrelationScope) AS LOGIC
        RETURN RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. ;
            (outerScope == NULL .OR. !outerScope:HasVolatileExpressions)

    INTERNAL STATIC METHOD CanBindSelectFields(query AS FoxSelectContext, tableNames AS IList<STRING>, ;
        aliases AS SqlAliasScope, plan := NULL AS SqlSelectWherePlan) AS LOGIC
        IF !CanOptimize() .OR. ;
           !SqlQueryFacts.HasStableJoinExpressions(query, plan) .OR. SqlQueryFacts.HasVolatileTop(query, plan)
            RETURN FALSE
        ENDIF
        // A comma group can read the original position of an out-of-scope source.
        IF tableNames:Count > 2 .AND. (query:FromRoot == NULL .OR. ;
           !SqlJoinTreeAnalysis.OperandsInScope(query:FromRoot, query, aliases, OUT VAR _, OUT VAR _))
            RETURN FALSE
        ENDIF
        FOREACH VAR tableName IN tableNames
            VAR rdd := SqlWorkarea.TryGetRdd(tableName)
            IF !SqlSourceStability.IsStableFieldSource(rdd, FALSE)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    INTERNAL STATIC METHOD CanUseSubqueryOutput(query AS FoxSelectContext, kind AS SqlInMemorySubqueryKind) AS LOGIC
        IF !SqlQueryFacts.HasSimpleSubqueryOutput(query)
            RETURN FALSE
        ENDIF
        IF kind == SqlInMemorySubqueryKind.Exists
            RETURN !query:IsDistinct .AND. !SqlQueryFacts.HasNestedProjection(query)
        ENDIF
        RETURN query:TableList:Count > 1 .AND. CanOptimize() .AND. ;
            SqlExpressionContext.Unwrap(query:SelectList[0]) IS SqlNameExpressionContext .AND. SqlQueryFacts.HasStableJoinExpressions(query)
END CLASS

END NAMESPACE
