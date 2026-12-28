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

INTERNAL STATIC CLASS SqlUnionExecution
    INTERNAL STATIC METHOD Execute(selectCtx AS FoxSelectContext, subquery AS SqlSubqueryCursorExecution, ;
        outerScope AS SqlCorrelationScope, longNames AS List<STRING>) AS VOID
        VAR plan := SqlUnionPlan{selectCtx, subquery}
        VAR branches := SqlUnionBranch[]{selectCtx:UnionBranches:Count + 1}
        VAR collector := SqlUnionCollector{plan}
        VAR result := SqlOwnedCursor{}
        LOCAL statementFailure := NULL AS Exception
        LOCAL failures := NULL AS List<Exception>
        TRY
            FOR VAR index := 0 TO selectCtx:UnionBranches:Count
                branches[index + 1]:Execute(plan, index, outerScope, longNames)
                collector:Collect(REF branches[index + 1], index)
            NEXT
            VAR writer := SqlResultWriter{}
            writer:Schema := SqlResultSchema{collector:Fields}
            writer:Destination:Bind(plan:ResultAlias, plan:Original, FALSE)
            writer:Create()
            result := writer:Destination:WriteCursor
            VAR rdd := writer:WriteRdd
            SqlCursorSchema.ApplyFieldNames(rdd, collector:Fields)
            IF plan:Capture
                writer:Capture:Bind(collector:Fields, subquery)
            ENDIF
            collector:WriteRows(writer, branches, longNames)
            SqlWorkarea.SelectAreaFast(rdd:Area)
            SqlWorkarea.GoTopChecked(rdd)
            SqlEngine.SetSqlTally(writer:WrittenRowCount)
        CATCH failure AS Exception
            statementFailure := failure
            result:TryClose(REF failures)
            THROW
        FINALLY
            FOR VAR i := branches:Length DOWNTO 1
                branches[i]:Close(REF failures)
            NEXT
            collector:Close(REF failures)
            IF statementFailure == NULL .AND. failures != NULL
                result:TryClose(REF failures)
            ENDIF
            SqlCleanup.ThrowFailures(failures, statementFailure, TRUE)
        END TRY
        RETURN
END CLASS

END NAMESPACE
