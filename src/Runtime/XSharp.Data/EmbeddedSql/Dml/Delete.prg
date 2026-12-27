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

INTERNAL SEALED CLASS SqlDeleteMatches INHERIT SqlStoredRows<LONG>
    PROTECTED OVERRIDE METHOD Encode(item AS LONG) AS USUAL[]
        RETURN <USUAL>{item}
    PROTECTED OVERRIDE METHOD Decode(values AS USUAL[]) AS LONG
        RETURN (LONG)values[1]
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

    INTERNAL STATIC METHOD ExecuteDelete(sCommand AS STRING) AS LOGIC
        VAR parser := SQLParser.FromCommand(sCommand)
        IF !parser:ParseDeleteStatement(OUT VAR deleteContext)
            THROW Error{"Could not parse DELETE command: " + parser:Error}
        ENDIF
        RETURN ExecuteDml(NULL, deleteContext)

    PRIVATE STATIC METHOD ExecuteDeletePlan(whereClause AS SqlExpressionContext, targetInfo AS SqlDmlTargetInfo, ;
        sources AS SqlDmlSources, aliases AS Dictionary<STRING,STRING>, hasVolatileExpressions AS LOGIC) AS LONG
        VAR plan := SqlDmlPlan{aliases, hasVolatileExpressions, whereClause}
        PrepareDmlWhere(whereClause, plan, DmlEvaluationContext(plan, IIF(sources == NULL, targetInfo:Target, NULL)))
        SqlWriteTarget.Check(targetInfo:Target)
        RETURN ApplyDeleteRows(whereClause, targetInfo, sources, aliases, plan)

    PRIVATE STATIC METHOD ApplyDeleteRows(whereClause AS SqlExpressionContext, targetInfo AS SqlDmlTargetInfo, ;
        sources AS SqlDmlSources, aliases AS Dictionary<STRING,STRING>, plan AS SqlDmlPlan) AS LONG
        VAR targetRdd := SqlWorkarea.GetRddRequired(targetInfo:TargetArea, "DELETE target")
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        LOCAL recordCount := (LONG)targetRdd:RecCount AS LONG
        IF recordCount <= 0
            RETURN 0
        ENDIF

        LOCAL candidates AS RecordBitmap
        IF sources == NULL
            candidates := DmlCandidates(targetRdd, whereClause, recordCount, aliases, plan)
        ELSE
            candidates := JoinedDmlCandidates(sources, targetInfo, whereClause, aliases, plan, recordCount)
            IF sources:Count == 0 .AND. candidates == NULL
                SqlWriteTarget.Position(targetRdd, recordCount)
                RETURN 0
            ENDIF
            respectDeleted := SetDeleted()
        ENDIF

        // Self-joins and correlated subqueries must see the rows as they were before deletion.
        VAR defer := sources != NULL .OR. plan:HasCorrelatedSubquery
        VAR pending := IIF(defer .AND. SqlTemporaryStorage.HashStorage != NULL, SqlDeleteMatches{}, NULL)
        VAR matches := IIF(defer .AND. pending == NULL, List<LONG>{}, NULL)
        LOCAL dense := NULL AS RecordBitmap
        // At one match per word, a bitmap fits in the space already used by the list.
        VAR threshold := IIF(defer .AND. RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), ;
            System.Math.Max(256, ((recordCount - 1) >> 5) + 1), System.Int32.MaxValue)
        LOCAL deletedCount := 0 AS LONG
        LOCAL recordNumber := 0 AS LONG
        DO WHILE NextVisibleTarget(targetRdd, candidates, recordCount, respectDeleted, REF recordNumber)
            VAR matched := IIF(sources == NULL, EvaluateDmlWhere(targetRdd, recordNumber, whereClause, plan), ;
                MatchDmlSource(sources, targetRdd, recordNumber, whereClause, plan))
            IF !matched
                LOOP
            ENDIF
            deletedCount++
            IF !defer
                DeleteSqlRecord(targetRdd, recordNumber)
                LOOP
            ENDIF
            IF pending != NULL
                pending:Add(recordNumber)
                LOOP
            ENDIF
            IF matches != NULL .AND. matches:Count == matches:Capacity .AND. matches:Count >= threshold
                dense := RecordBitmap{}{Length := recordCount}
                FOREACH VAR rec IN matches
                    dense:SetMatchState(rec, RecordBitmap.RecordMatchState.Match)
                NEXT
                matches := NULL
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.DeferredDeleteBitmaps)
            ENDIF
            IF dense != NULL
                dense:SetMatchState(recordNumber, RecordBitmap.RecordMatchState.Match)
            ELSE
                matches:Add(recordNumber)
            ENDIF
        ENDDO

        IF dense != NULL
            LOCAL rec := 0 AS LONG
            FOR VAR i := 1 TO deletedCount
                rec := dense:NextMatch(rec + 1)
                DeleteSqlRecord(targetRdd, rec)
            NEXT
        ELSEIF pending != NULL
            FOREACH VAR rec IN pending
                DeleteSqlRecord(targetRdd, rec)
            NEXT
        ELSEIF matches != NULL
            FOREACH VAR rec IN matches
                DeleteSqlRecord(targetRdd, rec)
            NEXT
        ENDIF
        IF recordNumber > 0
            SqlWriteTarget.Position(targetRdd, recordNumber)
        ENDIF
        RETURN deletedCount

    PRIVATE STATIC METHOD DeleteSqlRecord(targetRdd AS IRdd, recordNumber AS LONG) AS VOID
        SqlWriteTarget.Position(targetRdd, recordNumber)
        SqlWriteTarget.WriteRecord(targetRdd, NULL)
        RETURN

END CLASS

END NAMESPACE
