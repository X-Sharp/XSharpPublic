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

// Shared storage is explicit. Destination SELECTs and INSERT SELECT open their own statement.
INTERNAL STRUCTURE SqlNestedSelectOptions
    INTERNAL Subquery AS SqlSubqueryCursorExecution
    INTERNAL OuterScope AS SqlCorrelationScope
    INTERNAL LongNames AS List<STRING>
    INTERNAL UnionOutput AS SqlSelectOutputPlan
    INTERNAL Nested AS LOGIC
END STRUCTURE

// A parsed branch may be executed again after a callback or a failed read.
INTERNAL STRUCTURE SqlSelectTargetScope IMPLEMENTS IDisposable
    PRIVATE INITONLY _query AS FoxSelectContext
    PRIVATE INITONLY _previous AS STRING

    INTERNAL CONSTRUCTOR(query AS FoxSelectContext, target AS STRING)
        SELF:_query := query
        SELF:_previous := query:TargetCursor
        query:TargetCursor := target

    PUBLIC METHOD Dispose() AS VOID
        SELF:_query:TargetCursor := SELF:_previous
        RETURN
END STRUCTURE

INTERNAL STATIC CLASS SqlNestedSelectExecution
    // Ownership transfers to the caller. A joined subquery can finish without a cursor.
    INTERNAL STATIC METHOD Execute(query AS FoxSelectContext, target AS STRING, options AS SqlNestedSelectOptions, ;
        missingCursorError := NULL AS STRING) AS SqlOwnedCursor
        SqlEngine.ExecuteSelect(query, options)
        IF options:Subquery != NULL .AND. options:Subquery:Result:Execution:IsPrepared
            RETURN SqlOwnedCursor{}
        ENDIF
        IF options:Subquery == NULL .AND. missingCursorError == NULL
            RETURN SqlOwnedCursor{SqlWorkarea.GetRddRequired(target, "UNION branch cursor")}
        ENDIF
        VAR rdd := SqlWorkarea.TryGetRdd(target)
        IF rdd == NULL .AND. missingCursorError != NULL
            THROW Error{missingCursorError}
        ENDIF
        RETURN SqlOwnedCursor{rdd}
END CLASS

END NAMESPACE
