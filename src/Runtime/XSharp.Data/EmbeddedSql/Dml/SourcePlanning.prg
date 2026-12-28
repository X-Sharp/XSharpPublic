//
// Copyright (c) XSharp B.V. All Rights Reserved.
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
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD ResolveDmlTarget(targetName AS STRING, sourceContext AS FoxSelectContext, ;
        commandName AS STRING, validateOuterJoinRules AS LOGIC) AS SqlDmlTargetInfo
        VAR info := SqlDmlTargetInfo{}
        info:TargetAlias := AllTrim(targetName)
        info:TargetArea := info:TargetAlias
        info:TargetSourceIndex := -1

        IF sourceContext == NULL
            RETURN info
        ENDIF
        IF String.IsNullOrEmpty(info:TargetAlias)
            IF sourceContext:TableList:Count != 1
                THROW Error{commandName + " without an explicit target requires exactly one source"}
            ENDIF
            VAR singleAlias := SqlSourceBinding.SourceAlias(sourceContext, 0)
            IF sourceContext:DerivedTables:ContainsKey(singleAlias)
                THROW Error{"VFP " + commandName + " cannot target a derived table result"}
            ENDIF
            info:TargetAlias := singleAlias
            info:TargetArea := (STRING)sourceContext:TableList[0]
            info:TargetSourceIndex := 0
            RETURN info
        ENDIF
        IF !sourceContext:TableAliases:TryGetValue(info:TargetAlias, OUT VAR targetSourceName)
            RETURN info
        ENDIF
        IF sourceContext:DerivedTables:ContainsKey(info:TargetAlias)
            THROW Error{"VFP " + commandName + " cannot target a derived table result"}
        ENDIF

        info:TargetArea := targetSourceName
        FOR LOCAL sourceIndex := 0 AS INT TO sourceContext:TableList:Count - 1
            IF String.Equals(SqlSourceBinding.SourceAlias(sourceContext, sourceIndex), info:TargetAlias, StringComparison.OrdinalIgnoreCase)
                info:TargetSourceIndex := sourceIndex
                EXIT
            ENDIF
        NEXT
        IF info:TargetSourceIndex < 0
            THROW Error{commandName + " target alias was not found in its FROM source list"}
        ENDIF

        IF validateOuterJoinRules
            ValidateUpdateTargetOuterJoinRules(sourceContext, info:TargetSourceIndex)
        ENDIF
        RETURN info

    PRIVATE STATIC METHOD CanOptimizeDmlSources(query AS FoxSelectContext, target AS IRdd, ;
        aliases AS Dictionary<STRING,STRING>, update AS FoxUpdateContext) AS LOGIC
        IF !SqlOptimizationEligibility.CanOptimize() .OR. query:HasNestedJoinGroups .OR. SqlQueryFacts.HasOuterJoin(query) .OR. ;
           !SqlSourceStability.IsStableProbeSource(target) .OR. ;
           !SqlSourceStability.AreStableProbeSources(query:TableList) .OR. (target IS IDbWriteRules VAR rules .AND. rules:HasWriteRules)
            RETURN FALSE
        ENDIF
        IF update != NULL
            FOREACH VAR value IN update:ValueList
                IF SqlExpressionAnalysis.Analyze(value):ContainsSubquery
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        // DELETE has only comma sources. Its parser does not build an ON expression tree.
        RETURN update == NULL .OR. SqlJoinEligibility.HasSafeJoinPredicates(query, SqlAliasScope{aliases}, query:TableList:Count > 2)

    // Bind before a join moves any source off its starting record.
    PRIVATE STATIC METHOD ValidateDmlColumns(aliases AS Dictionary<STRING,STRING>, update AS FoxUpdateContext, ;
        whereClause AS SqlExpressionContext, source AS FoxSelectContext) AS VOID
        VAR scope := SqlAliasScope{aliases}
        IF source != NULL
            FOREACH VAR joinContext IN source:Joins
                SqlColumnValidation.ValidateColumns(joinContext:OnClause, scope)
            NEXT
        ENDIF
        IF update != NULL
            FOREACH VAR value IN update:ValueList
                SqlColumnValidation.ValidateColumns(value, scope)
            NEXT
        ENDIF
        SqlColumnValidation.ValidateColumns(whereClause, scope)
        IF aliases:Count > 1
            CheckInitialPredicate(whereClause, scope)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD PrepareDmlSources(sourceContext AS FoxSelectContext, ;
        targetInfo AS SqlDmlTargetInfo, commandName AS STRING, derivedPrefix AS STRING, ;
        whereClause AS SqlExpressionContext, derivedScope AS SqlDerivedTableScope, ;
        sourceWorkAreaScope AS SqlSourceWorkAreaScope, aliases OUT Dictionary<STRING,STRING>, ;
        hasVolatileExpressions OUT LOGIC, update AS FoxUpdateContext) AS SqlDmlSources
        aliases := SqlBoundSourceAliases{sourceWorkAreaScope}
        hasVolatileExpressions := !SqlExpressionSafety.HasStableDmlExpressions(sourceContext, whereClause, update)

        targetInfo:Target := SqlWriteTarget.Open(targetInfo:TargetArea, commandName)
        IF targetInfo:Target == NULL
            THROW Error{"Could not open " + commandName + " target table: " + targetInfo:TargetArea}
        ENDIF
        VAR actualTarget := targetInfo:Target:Alias
        sourceWorkAreaScope:DmlTarget := actualTarget
        targetInfo:TargetArea := actualTarget
        aliases[targetInfo:TargetAlias] := actualTarget

        IF sourceContext == NULL
            IF hasVolatileExpressions .AND. RuntimeState.SqlOptimizeExpressionIndexes .AND. ;
               SqlExpressionSafety.HasStableDmlExpressions(NULL, NULL, update) .AND. SqlExpressionSafety.CanProbeExpression(whereClause, SqlAliasScope{aliases})
                hasVolatileExpressions := FALSE
            ENDIF
            ValidateDmlColumns(aliases, update, whereClause, NULL)
            RETURN NULL
        ENDIF

        IF targetInfo:TargetSourceIndex >= 0
            sourceContext:TableList[targetInfo:TargetSourceIndex] := actualTarget
            sourceContext:TableAliases[targetInfo:TargetAlias] := actualTarget
        ENDIF
        derivedScope:Materialize(derivedPrefix, FALSE, ;
            { query => SqlEngine.ExpandDatabaseViews(query, HashSet<STRING>{StringComparer.OrdinalIgnoreCase}) }, ;
            commandName + " derived table did not produce a result cursor")

        LOCAL reservedWorkAreas := IIF(targetInfo:TargetSourceIndex < 0, <STRING>{targetInfo:TargetArea}, NULL) AS IEnumerable<STRING>
        VAR updateStorage := IIF(update != NULL, SqlCursor.GetStorage(targetInfo:Target), NULL)
        sourceWorkAreaScope:OpenDuplicateSources(reservedWorkAreas, FALSE, targetInfo:TargetSourceIndex, updateStorage)

        FOR LOCAL sourceIndex := 0 AS INT TO sourceContext:TableList:Count - 1
            VAR sourceName := (STRING)sourceContext:TableList[sourceIndex]
            IF sourceIndex != targetInfo:TargetSourceIndex
                sourceWorkAreaScope:OpenDmlSource(sourceName)
            ENDIF
        NEXT

        FOREACH VAR aliasEntry IN sourceContext:TableAliases
            aliases[aliasEntry:Key] := aliasEntry:Value
        NEXT
        IF targetInfo:TargetSourceIndex >= 0
            targetInfo:TargetArea := sourceContext:TableAliases[targetInfo:TargetAlias]
            aliases[targetInfo:TargetAlias] := targetInfo:TargetArea
        ENDIF

        ValidateDmlColumns(aliases, update, whereClause, sourceContext)
        hasVolatileExpressions := hasVolatileExpressions .OR. sourceWorkAreaScope:WorkAreaFields != NULL

        // Single-table statements (including aliased single-table FROM target t) use the fast single-table path.
        IF sourceContext:TableList:Count == 1 .AND. targetInfo:TargetSourceIndex == 0
            RETURN NULL
        ENDIF

        VAR sources := SqlDmlSources{}
        sources:Context := sourceContext
        sources:TargetIndex := targetInfo:TargetSourceIndex
        sources:Rdds := SqlWorkarea.ResolveRdds(sourceContext:TableList)
        IF SqlQueryFacts.HasOuterJoin(sourceContext)
            sources:OuterState := SqlOuterJoinRuntimeState.Create(sourceContext, sources:TargetIndex, NULL)
        ENDIF

        VAR previousWhere := sourceContext:WhereClause
        TRY
            // SET expressions can change the rows that qualify for a later target.
            sourceContext:WhereClause := NULL
            IF !hasVolatileExpressions .AND. whereClause != NULL .AND. !SqlExpressionAnalysis.Analyze(whereClause):ContainsSubquery
                VAR candidate := SqlExpressionSafety.CandidatePredicate(whereClause, SqlAliasScope{aliases})
                IF sources:OuterState == NULL .OR. candidate == whereClause
                    sourceContext:WhereClause := candidate
                ENDIF
            ENDIF
            sources:Adaptive := !hasVolatileExpressions .AND. sourceContext:WhereClause == whereClause .AND. ;
                CanOptimizeDmlSources(sourceContext, targetInfo:Target, aliases, update)
            IF sourceContext:TableList:Count == 1
                // The target may supply a much smaller set of source keys.
                IF sources:Adaptive .AND. whereClause != NULL
                    RETURN sources
                ENDIF
                VAR table := sourceContext:TableList[0]
                VAR scope := SqlCorrelationScope.Create(sourceContext:TableAliases)
                scope:HasVolatileExpressions := hasVolatileExpressions
                VAR bitmaps := SqlJoinCandidates.CollectJoinWhereBitmaps(sourceContext, TRUE, scope, OUT VAR _)
                sources:Records := SqlCandidateRecords.Collect(table, SqlCandidateBitmaps.ForTable(bitmaps, table), TRUE)
            ELSEIF sources:TargetIndex >= 0
                // Keep FROM order. A right-only UPDATE target may have to be skipped.
                VAR firstOnly := whereClause == NULL .AND. !SqlJoinCandidates.HasRightOrFullJoin(sourceContext)
                IF sources:Adaptive .AND. whereClause != NULL
                    // A target-only predicate gives the same answer for every matching source.
                    VAR tables := whereClause:GetTableDependencies(aliases)
                    firstOnly := tables:Count == 1 .AND. String.Equals(tables[0], actualTarget, StringComparison.OrdinalIgnoreCase)
                ENDIF
                IF SqlTemporaryStorage.SpillEnabled
                    sources:Lookup := SqlHashLookup{NULL}{TargetRecord := { => sources:TargetRecord }}
                    sources:Rows := SqlTupleRows{}
                ELSE
                    sources:ByTarget := Dictionary<LONG, SqlTupleRows>{}
                ENDIF
                SqlJoinExecution.ForDml(sourceContext, sources:OuterState, ;
                    { row => sources:AddRow(row, firstOnly) }, sources:Adaptive, hasVolatileExpressions)
            ELSE
                LOCAL emit := NULL AS System.Action<LONG[]>
                IF sources:Adaptive
                    // Without residuals the first tuple for a key wins for every target sharing it.
                    sources:Lookup := SqlJoinLookupPlanner.TryBindGroupedJoinKeys(whereClause, aliases, <STRING>{actualTarget}, ;
                        sourceContext:TableList, NULL, OUT VAR keys, TRUE)
                    IF whereClause == NULL .OR. sources:Lookup != NULL
                        sources:Rows := SqlTupleRows{}
                        emit := { row => sources:AddRow(row, TRUE, keys) }
                    ENDIF
                ENDIF
                VAR rows := SqlJoinExecution.ForDml(sourceContext, sources:OuterState, emit, ;
                    sources:Adaptive, hasVolatileExpressions)
                sources:Rows ??= rows
            ENDIF
            IF sources:Adaptive .AND. sources:Compacted
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CompactDmlRows)
            ENDIF
        FINALLY
            sourceContext:WhereClause := previousWhere
        END TRY
        RETURN sources
END CLASS

END NAMESPACE
