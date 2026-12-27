// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlDmlTargetInfo
    INTERNAL TargetAlias AS STRING
    INTERNAL TargetArea AS STRING
    INTERNAL Target AS IRdd
    INTERNAL TargetSourceIndex AS INT
END CLASS

INTERNAL CLASS SqlDmlPlan
    INTERNAL WherePlan AS SqlExpressionPlan
    INTERNAL Qualification AS SqlExpressionPlan
    INTERNAL WhereNeedsSubqueryRefresh AS LOGIC
    INTERNAL HasCorrelatedSubquery AS LOGIC
    INTERNAL CandidateClause AS SqlExpressionContext
    INTERNAL INITONLY SubqueryResults := SqlSubqueryResultStore{} AS SqlSubqueryResultStore
    INTERNAL INITONLY OuterScope AS SqlCorrelationScope
    INTERNAL INITONLY WhereFacts AS SqlExpressionFacts

    INTERNAL CONSTRUCTOR(aliases AS Dictionary<STRING,STRING>, hasVolatileExpressions AS LOGIC, ;
        whereClause AS SqlExpressionContext, nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>)
        SELF:OuterScope := SqlCorrelationScope.Create(aliases, nullExtendedTables)
        SELF:OuterScope:IsDml := TRUE
        SELF:OuterScope:HasVolatileExpressions := hasVolatileExpressions
        SELF:WhereFacts := SqlExpressionAnalysis.Analyze(whereClause)
END CLASS

INTERNAL CLASS SqlDmlSources IMPLEMENTS IDisposable
    INTERNAL Context AS FoxSelectContext
    INTERNAL TargetIndex AS INT
    INTERNAL Adaptive AS LOGIC
    INTERNAL SourceBitmap AS RecordBitmap
    INTERNAL Records AS List<LONG>
    INTERNAL Rows AS SqlTupleRows
    INTERNAL MatchedRow AS LONG[]
    INTERNAL ByTarget AS Dictionary<LONG, SqlTupleRows>
    INTERNAL Compacted AS LOGIC
    INTERNAL Rdds AS IRdd[]
    INTERNAL Lookup AS ISqlCandidateLookup
    INTERNAL TargetRecord AS LONG
    INTERNAL OuterState AS SqlOuterJoinRuntimeState

    INTERNAL PROPERTY Count AS INT GET IIF(SELF:Records != NULL, SELF:Records:Count, ;
        IIF(SELF:ByTarget != NULL, SELF:ByTarget:Count, SELF:Rows?:Count ?? ((ISqlKeySource)SELF:Lookup):KeyCount))

    PUBLIC METHOD Dispose() AS VOID
        (SELF:Lookup ASTYPE IDisposable)?:Dispose()
        SELF:Rows?:Dispose()
        IF SELF:ByTarget != NULL
            FOREACH VAR rows IN SELF:ByTarget:Values
                rows:Dispose()
            NEXT
        ENDIF
        RETURN

    INTERNAL METHOD AddRow(row AS LONG[], firstOnly AS LOGIC, keys := NULL AS List<SqlExpressionPlan>) AS VOID
        VAR rows := SELF:Rows
        IF SELF:ByTarget != NULL
            VAR record := row[SELF:TargetIndex + 1]
            IF !SELF:ByTarget:TryGetValue(record, OUT rows)
                rows := SqlTupleRows{}
                SELF:ByTarget:Add(record, rows)
            ENDIF
        ENDIF
        VAR keep := !firstOnly .OR. rows:Count == 0
        IF SELF:ByTarget == NULL .AND. (SELF:TargetIndex >= 0 .OR. keys != NULL)
            // Earlier compacted tuples already contain the first qualifying
            // match. Continue collecting in source order if the index fails.
            keep := TRUE
            IF SELF:Lookup IS SqlJoinHashLookup VAR builder
                TRY
                    keep := IIF(SELF:TargetIndex >= 0, builder:AddTarget(row[SELF:TargetIndex + 1], rows:Count, firstOnly), ;
                        builder:AddGroupedRow(keys, rows:Count, TRUE))
                CATCH AS SqlSpillException
                    builder:Discard()
                    SELF:Lookup := NULL
                END TRY
            ENDIF
        ENDIF
        IF keep
            rows:Add(IIF(SELF:Adaptive, (LONG[])row:Clone(), row))
        ELSE
            SELF:Compacted := TRUE
        ENDIF
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

    PRIVATE STATIC METHOD ExecuteDml(updateContext AS FoxUpdateContext, deleteContext AS FoxDeleteContext) AS LOGIC
        USING VAR checkedReads := DbStatementReads.BeginCheckedReads()
        VAR areaScope := SqlWorkAreaScope.Capture()
        VAR updating := updateContext != NULL
        VAR sourceContext := IIF(updating, updateContext:FromContext, deleteContext:FromContext)
        VAR derivedScope := SqlDerivedTableScope{sourceContext}
        VAR sourceWorkAreaScope := SqlSourceWorkAreaScope{sourceContext, TRUE}
        VAR previousTally := RuntimeState.Tally
        VAR storage := SqlTemporaryStorage.BeginStatement()
        LOCAL statementFailure := NULL AS Exception
        TRY
            IF !updating .AND. deleteContext:JoinList:Count != 0
                THROW Error{"DELETE requires comma-separated sources"}
            ENDIF
            VAR commandName := IIF(updating, "UPDATE", "DELETE")
            VAR targetName := IIF(updating, updateContext:TableName, deleteContext:TableName)
            VAR whereClause := IIF(updating, updateContext:WhereClause, deleteContext:WhereClause)
            VAR targetInfo := ResolveDmlTarget(targetName, sourceContext, commandName, updating)
            USING VAR sources := PrepareDmlSources(sourceContext, targetInfo, commandName, IIF(updating, "UPD", "DEL"), ;
                whereClause, derivedScope, sourceWorkAreaScope, OUT VAR aliases, OUT VAR hasVolatileExpressions, updateContext)
            LOCAL affected AS LONG
            IF updating
                affected := ExecuteUpdatePlan(updateContext, targetInfo, sources, aliases, hasVolatileExpressions)
            ELSE
                affected := ExecuteDeletePlan(whereClause, targetInfo, sources, aliases, hasVolatileExpressions)
            ENDIF
            SetSqlTally(affected)
            RETURN TRUE
        CATCH failure AS Exception
            RuntimeState.Tally := previousTally
            statementFailure := failure
            THROW
        FINALLY
            ReleaseSqlSources(statementFailure, sourceWorkAreaScope, derivedScope, areaScope, TRUE, NULL, NULL, storage)
        END TRY
END CLASS
END NAMESPACE
