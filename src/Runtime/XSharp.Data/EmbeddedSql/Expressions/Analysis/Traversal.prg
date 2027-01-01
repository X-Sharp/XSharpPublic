//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL ENUM SqlBranchPass
    MEMBER Analysis
    MEMBER Validation
    MEMBER ColumnBinding
    MEMBER ViewExpansion
END ENUM

// Visit one SELECT branch. Each caller owns recursion into subqueries, derived
// tables and UNION branches, which may change the lexical scope.
INTERNAL STATIC CLASS SqlBranchExpressions
    INTERNAL STATIC METHOD Any(branch AS FoxSelectContext, whereClause AS SqlExpressionContext, ;
        matches AS Func<SqlExpressionContext, LOGIC, LOGIC>, skipProjection := FALSE AS LOGIC, ;
        pass := SqlBranchPass.Analysis AS SqlBranchPass) AS LOGIC
        // The second argument indicates whether the clause can reference a SELECT alias.
        IF !skipProjection
            FOREACH VAR item IN branch:SelectList
                IF matches(item, FALSE)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        // Correlation analysis may supply a residual WHERE, including NULL.
        IF matches(whereClause, FALSE) .OR. matches(branch:HavingClause, TRUE) .OR. ;
           (pass == SqlBranchPass.Analysis .AND. matches(branch:TopExpression, FALSE))
            RETURN TRUE
        ENDIF
        // SELECT does not prepare subquery results for TOP or GROUP BY keys.
        IF pass != SqlBranchPass.ViewExpansion
            FOREACH VAR item IN branch:GroupByItems
                IF matches(item, TRUE)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        // Validation checks ORDER BY before ON. Preserve the first reported error.
        IF pass == SqlBranchPass.Validation .AND. AnyOrderBy(branch, matches)
            RETURN TRUE
        ENDIF
        FOREACH VAR joinContext IN branch:Joins
            IF matches(joinContext:OnClause, FALSE)
                RETURN TRUE
            ENDIF
        NEXT
        // Column binding defers ORDER BY until generated projection names are available.
        RETURN pass != SqlBranchPass.Validation .AND. pass != SqlBranchPass.ColumnBinding .AND. AnyOrderBy(branch, matches)

    PRIVATE STATIC METHOD AnyOrderBy(branch AS FoxSelectContext, matches AS Func<SqlExpressionContext, LOGIC, LOGIC>) AS LOGIC
        FOREACH VAR item IN branch:OrderByClause
            IF matches(item:Expression, TRUE)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE
END CLASS

END NAMESPACE
