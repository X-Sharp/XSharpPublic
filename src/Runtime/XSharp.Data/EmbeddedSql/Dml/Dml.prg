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

INTERNAL CLASS SqlDmlSources
    INTERNAL Context AS FoxSelectContext
    INTERNAL TargetIndex AS INT
    INTERNAL Adaptive AS LOGIC
    INTERNAL SourceBitmap AS RecordBitmap
    INTERNAL Records AS List<LONG>
    INTERNAL Rows AS List<LONG[]>
    INTERNAL MatchedRow AS LONG[]
    INTERNAL ByTarget AS Dictionary<LONG, List<LONG[]>>
    INTERNAL Compacted AS LOGIC
    INTERNAL Rdds AS IRdd[]
    INTERNAL Lookup AS SqlJoinHashLookup
    INTERNAL Temporary AS SqlTemporaryLookup
    INTERNAL OuterState AS SqlOuterJoinRuntimeState

    INTERNAL PROPERTY Count AS INT GET IIF(SELF:Records != NULL, SELF:Records:Count, ;
        IIF(SELF:ByTarget != NULL, SELF:ByTarget:Count, SELF:Rows?:Count ?? SELF:Lookup:KeyCount))

    INTERNAL METHOD AddRow(row AS LONG[], firstOnly AS LOGIC, keys := NULL AS List<SqlExpressionPlan>) AS VOID
        VAR rows := SELF:Rows
        IF SELF:ByTarget != NULL
            VAR record := row[SELF:TargetIndex + 1]
            IF !SELF:ByTarget:TryGetValue(record, OUT rows)
                rows := List<LONG[]>{1}
                SELF:ByTarget:Add(record, rows)
            ENDIF
        ENDIF
        IF IIF(keys != NULL, SELF:Lookup:AddGroupedRow(keys, rows:Count, TRUE), !firstOnly .OR. rows:Count == 0)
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
        VAR storage := SqlTemporaryStorage.BeginStatement(FALSE, TRUE)
        LOCAL statementFailure := NULL AS Exception
        TRY
            IF !updating .AND. deleteContext:JoinList:Count != 0
                THROW Error{"DELETE requires comma-separated sources"}
            ENDIF
            VAR commandName := IIF(updating, "UPDATE", "DELETE")
            VAR targetName := IIF(updating, updateContext:TableName, deleteContext:TableName)
            VAR whereClause := IIF(updating, updateContext:WhereClause, deleteContext:WhereClause)
            VAR targetInfo := ResolveDmlTarget(targetName, sourceContext, commandName, updating)
            VAR sources := PrepareDmlSources(sourceContext, targetInfo, commandName, IIF(updating, "UPD", "DEL"), ;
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
