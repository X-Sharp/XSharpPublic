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
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

// Only structural checks are retained, and only for the current branch.
INTERNAL SEALED CLASS SqlQueryFacts
    INTERNAL INITONLY WhereFacts AS SqlExpressionFacts
    PRIVATE _stableExpressions AS Nullable<LOGIC>
    PRIVATE _volatileOutput AS Nullable<LOGIC>
    PRIVATE _volatileTop AS Nullable<LOGIC>

    INTERNAL CONSTRUCTOR(predicate AS SqlExpressionContext)
        IF predicate != NULL
            SELF:WhereFacts := SqlExpressionAnalysis.Analyze(predicate)
        ENDIF

    INTERNAL STATIC METHOD HasVolatileTop(query AS FoxSelectContext, cache := NULL AS SqlQueryFacts) AS LOGIC
        IF cache == NULL
            RETURN SqlExpressionSafety.ContainsPotentiallyVolatileExpression(query:TopExpression)
        ENDIF
        cache:_volatileTop ??= SqlExpressionSafety.ContainsPotentiallyVolatileExpression(query:TopExpression)
        RETURN cache:_volatileTop:Value

    INTERNAL STATIC METHOD HasUnorderedTop(selectCtx AS FoxSelectContext) AS LOGIC
        RETURN (selectCtx:TopExpression != NULL .OR. !String.IsNullOrEmpty(selectCtx:TopCount)) .AND. ;
            selectCtx:OrderByClause:Count == 0

    INTERNAL STATIC METHOD HasOuterJoin(selectCtx AS FoxSelectContext) AS LOGIC
        FOREACH VAR joinContext IN selectCtx:Joins
            IF joinContext:Kind == FoxSelectJoinKind.Left .OR. ;
               joinContext:Kind == FoxSelectJoinKind.Right .OR. ;
               joinContext:Kind == FoxSelectJoinKind.Full
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    INTERNAL STATIC METHOD ContainsWildcardSelection(selectList AS IList<SqlExpressionContext>) AS LOGIC
        FOR LOCAL idx := 0 AS INT TO selectList:Count - 1
            IF selectList[idx] IS SqlWildcardExpressionContext
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    INTERNAL STATIC METHOD HasVolatileOutput(selectCtx AS FoxSelectContext, cache := NULL AS SqlQueryFacts) AS LOGIC
        IF cache == NULL
            RETURN CheckOutput(selectCtx)
        ENDIF
        cache:_volatileOutput ??= CheckOutput(selectCtx)
        RETURN cache:_volatileOutput:Value

    PRIVATE STATIC METHOD CheckOutput(selectCtx AS FoxSelectContext) AS LOGIC
        // Expressions executed between rows can invalidate future bitmap entries.
        IF SqlExpressionSafety.ContainsPotentiallyVolatileExpression(selectCtx:HavingClause)
            RETURN TRUE
        ENDIF
        FOREACH VAR projection IN selectCtx:SelectList
            IF SqlExpressionSafety.ContainsPotentiallyVolatileExpression(projection)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            IF SqlExpressionSafety.ContainsPotentiallyVolatileExpression(orderItem:Expression)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR groupItem IN selectCtx:GroupByItems
            IF SqlExpressionSafety.ContainsPotentiallyVolatileExpression(groupItem)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    INTERNAL STATIC METHOD HasStableJoinExpressions(selectCtx AS FoxSelectContext, cache := NULL AS SqlQueryFacts) AS LOGIC
        IF cache == NULL
            RETURN CheckJoinExpressions(selectCtx, NULL)
        ENDIF
        cache:_stableExpressions ??= CheckJoinExpressions(selectCtx, cache)
        RETURN cache:_stableExpressions:Value

    PRIVATE STATIC METHOD CheckJoinExpressions(selectCtx AS FoxSelectContext, cache AS SqlQueryFacts) AS LOGIC
        VAR whereAnalysis := cache?:WhereFacts ?? SqlExpressionAnalysis.Analyze(selectCtx:WhereClause)
        IF !whereAnalysis:StableForJoin
            RETURN FALSE
        ENDIF
        FOREACH VAR joinContext IN selectCtx:Joins
            VAR onAnalysis := SqlExpressionAnalysis.Analyze(joinContext:OnClause)
            IF !onAnalysis:StableForJoin
                RETURN FALSE
            ENDIF
        NEXT
        RETURN !HasVolatileOutput(selectCtx, cache)

    INTERNAL STATIC METHOD CanSkipExistsOutput(query AS FoxSelectContext) AS LOGIC
        RETURN HasSimpleSubqueryOutput(query) .AND. !query:IsDistinct .AND. !HasNestedProjection(query)

    // A branch of a UNION may execute independently once its caller owns the merge.
    INTERNAL STATIC METHOD HasSimpleSubqueryOutput(query AS FoxSelectContext, ignoreUnionBranches := FALSE AS LOGIC) AS LOGIC
        RETURN query:DerivedTables:Count == 0 .AND. query:GroupByItems:Count == 0 .AND. query:HavingClause == NULL .AND. ;
            query:OrderByClause:Count == 0 .AND. (ignoreUnionBranches .OR. query:UnionBranches:Count == 0) .AND. ;
            query:TopExpression == NULL .AND. String.IsNullOrEmpty(query:TopCount)

    INTERNAL STATIC METHOD HasNestedProjection(query AS FoxSelectContext) AS LOGIC
        RETURN query:SelectList:Any({ item => SqlExpressionAnalysis.Analyze(item):ContainsSubquery })
END CLASS

END NAMESPACE
