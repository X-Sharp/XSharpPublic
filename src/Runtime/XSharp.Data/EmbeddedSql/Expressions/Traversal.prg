//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD AnyBranchExpression(branch AS FoxSelectContext, whereClause AS SqlExpressionContext, ;
        matches AS Func<SqlExpressionContext, LOGIC, LOGIC>, skipProjection := FALSE AS LOGIC) AS LOGIC
        // The second argument indicates whether the clause can reference a SELECT alias.
        IF !skipProjection
            FOREACH VAR item IN branch:SelectList
                IF matches(item, FALSE)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        IF matches(whereClause, FALSE) .OR. matches(branch:HavingClause, TRUE) .OR. matches(branch:TopExpression, FALSE)
            RETURN TRUE
        ENDIF
        FOREACH VAR item IN branch:GroupByItems
            IF matches(item, TRUE)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR joinContext IN branch:Joins
            IF matches(joinContext:OnClause, FALSE)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR item IN branch:OrderByClause
            IF matches(item:Expression, TRUE)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    // Arithmetic and nested-query checks visit ORDER BY before ON and skip TOP.
    PRIVATE STATIC METHOD VisitValidationClauses(query AS FoxSelectContext, visit AS Action<SqlExpressionContext>) AS VOID
        visit(query:WhereClause)
        visit(query:HavingClause)
        FOREACH VAR item IN query:GroupByItems
            visit(item)
        NEXT
        FOREACH VAR item IN query:OrderByClause
            visit(item:Expression)
        NEXT
        FOREACH VAR joinContext IN query:Joins
            visit(joinContext:OnClause)
        NEXT
        RETURN
END CLASS

END NAMESPACE
