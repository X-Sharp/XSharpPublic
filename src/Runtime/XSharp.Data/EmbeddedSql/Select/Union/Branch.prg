//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STRUCTURE SqlUnionPlan
    INTERNAL Query AS FoxSelectContext
    INTERNAL ResultAlias AS STRING
    INTERNAL Original AS SqlOwnedCursor
    INTERNAL LastDistinct AS INT
    INTERNAL Optimize AS LOGIC
    INTERNAL StreamAll AS LOGIC
    INTERNAL Capture AS LOGIC

    INTERNAL CONSTRUCTOR(query AS FoxSelectContext, subquery AS SqlSubqueryCursorExecution)
        SELF:Query := query
        SELF:ResultAlias := SqlEngine.SelectResultAlias(query)
        SELF:Original := SqlOwnedCursor{SqlWorkarea.TryGetRdd(SELF:ResultAlias)}
        SELF:LastDistinct := query:UnionAll:LastIndexOf(FALSE) + 1
        SELF:Optimize := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
        // Finish reading all branches before closing an existing destination.
        SELF:StreamAll := SELF:Original:Rdd == NULL .AND. query:OrderByClause:Count == 0 .AND. ;
            SELF:LastDistinct == 0 .AND. SELF:Optimize
        SELF:Capture := subquery != NULL .AND. subquery:Kind != SqlInMemorySubqueryKind.Exists .AND. ;
            RuntimeState.Dialect == XSharpDialect.FoxPro

    // The root SELECT is branch zero. Subsequent branches use the same order as UnionAll.
    INTERNAL STATIC METHOD UnionBranchAt(query AS FoxSelectContext, index AS INT) AS FoxSelectContext
        RETURN IIF(index == 0, query, query:UnionBranches[index - 1])
END STRUCTURE

INTERNAL STRUCTURE SqlUnionBranch
    INTERNAL Cursor AS SqlOwnedCursor
    INTERNAL Raw AS SqlScalarRows

    INTERNAL METHOD Execute(plan AS SqlUnionPlan, index AS INT, outerScope AS SqlCorrelationScope, ;
        longNames AS List<STRING>) AS VOID
        VAR name := SqlTemporaryNames.NewAlias("UNION")
        // The outer SELECT already materialized the first branch's derived tables.
        VAR query := SqlSelectBranch.CopySelectBranch(SqlUnionPlan.UnionBranchAt(plan:Query, index), name, FALSE, index > 0)
        IF index == 0
            query:TargetDatabase := plan:Query:TargetDatabase
        ENDIF
        VAR output := IIF(plan:Capture, SqlSelectOutputPlan{}, NULL)
        IF output != NULL
            output:Writer:Capture := SqlSubqueryValueCapture{TRUE}
        ENDIF
        VAR options := SqlNestedSelectOptions{}{ OuterScope := outerScope, Nested := TRUE, ;
            LongNames := IIF(index == 0, longNames, NULL), UnionOutput := output }
        TRY
            SELF:Cursor := SqlNestedSelectExecution.Execute(query, name, options)
        FINALLY
            SELF:Raw := output?:Writer:Capture:RawValues
        END TRY
        RETURN

    INTERNAL METHOD ReleaseValues() AS VOID
        VAR values := SELF:Raw
        SELF:Raw := NULL
        values?:Dispose()
        RETURN

    INTERNAL METHOD Close(failures REF List<Exception>) AS VOID
        TRY
            SELF:ReleaseValues()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        SELF:Cursor:TryClose(REF failures)
        RETURN
END STRUCTURE

END NAMESPACE
