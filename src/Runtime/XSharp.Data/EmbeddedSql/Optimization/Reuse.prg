//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL ENUM SqlReuseScope
    MEMBER Statement
    MEMBER Correlated
    MEMBER Nested
END ENUM


INTERNAL STATIC CLASS SqlExpressionReuse
    INTERNAL STATIC METHOD HasStableDmlExpressions(source AS FoxSelectContext, whereClause AS SqlExpressionContext, ;
        update AS FoxUpdateContext) AS LOGIC
        IF !IsStableForReuse(whereClause, TRUE, TRUE) .OR. ;
           (source != NULL .AND. !HasStableQueryExpressions(source, SqlReuseScope.Statement))
            RETURN FALSE
        ENDIF
        IF update != NULL
            FOREACH VAR value IN update:ValueList
                IF !IsStableForReuse(value, TRUE)
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        RETURN TRUE

    // Inspect siblings before preparing any one of them. A correlated cache key
    // cannot account for an additional nested dependency in the same scope.
    INTERNAL STATIC METHOD HasStableQueryExpressions(query AS FoxSelectContext, ;
        scope := SqlReuseScope.Correlated AS SqlReuseScope, existsOnly := FALSE AS LOGIC) AS LOGIC
        VAR skipProjection := existsOnly .AND. SqlQueryFacts.CanSkipExistsOutput(query)
        IF SqlBranchExpressions.Any(query, query:WhereClause, { expr, allowAliases => ;
            !IsStableForReuse(expr, scope != SqlReuseScope.Correlated, ;
                scope == SqlReuseScope.Statement .AND. expr == query:WhereClause) .AND. ;
            !(scope == SqlReuseScope.Statement .AND. expr == query:WhereClause .AND. query:TableList:Count == 1 .AND. ;
              RuntimeState.SqlOptimizeExpressionIndexes .AND. SqlExpressionSafety.CanProbeExpression(expr, SqlAliasScope{query:TableAliases})) }, skipProjection)
            RETURN FALSE
        ENDIF
        FOREACH VAR buffering IN query:SourceBufferingExpressions
            IF buffering != NULL .AND. SqlExpressionSafety.ContainsPotentiallyVolatileExpression(buffering)
                RETURN FALSE
            ENDIF
        NEXT
        FOREACH VAR source IN query:DerivedTables:Values
            IF !HasStableQueryExpressions(source, SqlReuseScope.Nested)
                RETURN FALSE
            ENDIF
        NEXT
        FOREACH VAR branch IN query:UnionBranches
            IF !HasStableQueryExpressions(branch, scope)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    INTERNAL STATIC METHOD IsStableForReuse(expression AS SqlExpressionContext, inspectNested AS LOGIC, ;
        allowDeleted := FALSE AS LOGIC) AS LOGIC
        IF expression == NULL
            RETURN TRUE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR nested
            RETURN inspectNested .AND. IsStableForReuse(nested:ValueExpression, TRUE) .AND. ;
                HasStableQueryExpressions(nested:Subquery, SqlReuseScope.Nested, nested:IsExists())
        ENDIF
        IF expression IS SqlSimpleExpressionContext .OR. ;
           (expression IS SqlFunctionCallExpressionContext VAR callExpr .AND. !SqlFunctionClassification.IsPureFunction(callExpr) .AND. ;
            !(allowDeleted .AND. SqlExpressionSafety.IsZeroArgDeleted(callExpr)))
            RETURN FALSE
        ENDIF
        LOCAL stable := TRUE AS LOGIC
        expression:ForEachChild({ child => stable := stable .AND. IsStableForReuse(child, inspectNested, allowDeleted) })
        RETURN stable

END CLASS

END NAMESPACE
