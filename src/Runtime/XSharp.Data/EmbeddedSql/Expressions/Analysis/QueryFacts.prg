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
INTERNAL STRUCTURE SqlQueryFacts
    INTERNAL StableExpressions AS Nullable<LOGIC>
    INTERNAL VolatileOutput AS Nullable<LOGIC>
    INTERNAL VolatileTop AS Nullable<LOGIC>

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

    INTERNAL STATIC METHOD HasVolatileOutput(selectCtx AS FoxSelectContext) AS LOGIC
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

    INTERNAL STATIC METHOD HasStableJoinExpressions(selectCtx AS FoxSelectContext, ;
        facts := NULL AS SqlExpressionFacts, volatileOutput := NULL AS Nullable<LOGIC>) AS LOGIC
        VAR whereAnalysis := facts ?? SqlExpressionAnalysis.Analyze(selectCtx:WhereClause)
        IF !whereAnalysis:StableForJoin
            RETURN FALSE
        ENDIF
        FOREACH VAR joinContext IN selectCtx:Joins
            VAR onAnalysis := SqlExpressionAnalysis.Analyze(joinContext:OnClause)
            IF !onAnalysis:StableForJoin
                RETURN FALSE
            ENDIF
        NEXT
        RETURN !(volatileOutput ?? HasVolatileOutput(selectCtx))

    INTERNAL STATIC METHOD CanSkipExistsOutput(query AS FoxSelectContext) AS LOGIC
        RETURN HasSimpleSubqueryOutput(query) .AND. !query:IsDistinct .AND. !HasNestedProjection(query)

    // A branch of a UNION may execute independently once its caller owns the merge.
    INTERNAL STATIC METHOD HasSimpleSubqueryOutput(query AS FoxSelectContext, ignoreUnionBranches := FALSE AS LOGIC) AS LOGIC
        RETURN query:DerivedTables:Count == 0 .AND. query:GroupByItems:Count == 0 .AND. query:HavingClause == NULL .AND. ;
            query:OrderByClause:Count == 0 .AND. (ignoreUnionBranches .OR. query:UnionBranches:Count == 0) .AND. ;
            query:TopExpression == NULL .AND. String.IsNullOrEmpty(query:TopCount)

    INTERNAL STATIC METHOD HasNestedProjection(query AS FoxSelectContext) AS LOGIC
        RETURN query:SelectList:Any({ item => SqlExpressionAnalysis.Analyze(item):ContainsSubquery })
END STRUCTURE

END NAMESPACE
