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

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine

    INTERNAL STATIC METHOD ExecuteDelete(sCommand AS STRING) AS LOGIC
        VAR parser := SQLParser.FromCommand(sCommand)
        IF !parser:ParseDeleteStatement(OUT VAR deleteContext)
            THROW Error{"Could not parse DELETE command: " + parser:Error}
        ENDIF
        RETURN SqlDmlExecution.Execute(NULL, deleteContext)

END CLASS

INTERNAL STATIC CLASS SqlDeleteExecution
    INTERNAL STATIC METHOD ExecuteDeletePlan(whereClause AS SqlExpressionContext, targetInfo AS SqlDmlTargetInfo, ;
        sources AS SqlDmlSources, aliases AS Dictionary<STRING,STRING>, hasVolatileExpressions AS LOGIC) AS LONG
        VAR plan := SqlDmlPlan{aliases, hasVolatileExpressions, whereClause}
        SqlDmlPredicate.PrepareDmlWhere(whereClause, plan, SqlDmlPredicate.DmlEvaluationContext(plan, IIF(sources == NULL, targetInfo:Target, NULL)))
        SqlWriteTarget.Check(targetInfo:Target)
        RETURN ApplyDeleteRows(whereClause, targetInfo, sources, aliases, plan)

    PRIVATE STATIC METHOD ApplyDeleteRows(whereClause AS SqlExpressionContext, targetInfo AS SqlDmlTargetInfo, ;
        sources AS SqlDmlSources, aliases AS Dictionary<STRING,STRING>, plan AS SqlDmlPlan) AS LONG
        VAR matcher := SqlDmlTargetMatcher.Prepare(whereClause, targetInfo, sources, aliases, plan)
        IF matcher:Count == 0
            RETURN 0
        ENDIF
        VAR targetRdd := matcher:Target
        // Self-joins and correlated subqueries must see the rows as they were before deletion.
        VAR defer := sources != NULL .OR. plan:HasCorrelatedSubquery
        VAR pending := IIF(defer, SqlDeleteBuffer{matcher:Count}, SqlDeleteBuffer{})
        LOCAL deletedCount := 0 AS LONG
        TRY
            DO WHILE matcher:MoveNext()
                deletedCount++
                IF defer
                    pending:Add(matcher:Record)
                ELSE
                    DeleteSqlRecord(targetRdd, matcher:Record)
                ENDIF
            ENDDO
            IF defer
                FOR VAR index := 0 TO deletedCount - 1
                    DeleteSqlRecord(targetRdd, pending:At(index))
                NEXT
            ENDIF
        FINALLY
            pending:Dispose()
        END TRY
        matcher:Finish()
        RETURN deletedCount

    PRIVATE STATIC METHOD DeleteSqlRecord(targetRdd AS IRdd, recordNumber AS LONG) AS VOID
        SqlWriteTarget.Position(targetRdd, recordNumber)
        SqlWriteTarget.WriteRecord(targetRdd, NULL)
        RETURN

END CLASS

END NAMESPACE
