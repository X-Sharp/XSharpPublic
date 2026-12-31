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

INTERNAL STATIC CLASS SqlDmlSourcePlanner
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
            SqlDmlPredicate.CheckInitialPredicate(whereClause, scope)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD Prepare(sourceContext AS FoxSelectContext, ;
        targetInfo AS SqlDmlTargetInfo, commandName AS STRING, derivedPrefix AS STRING, ;
        whereClause AS SqlExpressionContext, derivedScope AS SqlDerivedTableScope, ;
        sourceWorkAreaScope AS SqlSourceWorkAreaScope, aliases OUT Dictionary<STRING,STRING>, ;
        hasVolatileExpressions OUT LOGIC, update AS FoxUpdateContext) AS SqlDmlSources
        aliases := SqlBoundSourceAliases{sourceWorkAreaScope}
        hasVolatileExpressions := !SqlExpressionReuse.HasStableDmlExpressions(sourceContext, whereClause, update)

        targetInfo:Target := SqlWriteTarget.Open(targetInfo:TargetArea, commandName)
        IF targetInfo:Target == NULL
            THROW Error{"Could not open " + commandName + " target table: " + targetInfo:TargetArea}
        ENDIF
        VAR actualTarget := targetInfo:Target:Alias
        sourceWorkAreaScope:DmlTarget := actualTarget
        targetInfo:TargetArea := actualTarget
        aliases[targetInfo:TargetAlias] := actualTarget

        // An aliased FROM target t also uses the single-table path.
        VAR singleTarget := sourceContext == NULL .OR. (sourceContext:TableList:Count == 1 .AND. targetInfo:TargetSourceIndex == 0)
        IF singleTarget
            // VFP submits a preexisting row before validation and any SET or WHERE subquery,
            // even if the statement finds no candidates.
            VAR buffer := SqlDmlPredicate.BufferedTarget(targetInfo:Target)
            IF buffer != NULL .AND. buffer:BufferMode < 4
                RuntimeState.LastRddError := NULL
                IF !buffer:SubmitRows(0, FALSE, NULL)
                    SqlWorkarea.ThrowRddError("Submit buffered SQL target", actualTarget)
                ENDIF
                SqlWriteTarget.Check(targetInfo:Target)
            ENDIF
        ENDIF
        IF sourceContext == NULL
            IF hasVolatileExpressions .AND. RuntimeState.SqlOptimizeExpressionIndexes .AND. ;
               SqlExpressionReuse.HasStableDmlExpressions(NULL, NULL, update) .AND. SqlExpressionSafety.CanProbeExpression(whereClause, SqlAliasScope{aliases})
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

        IF singleTarget
            RETURN NULL
        ENDIF

        VAR sources := SqlDmlSources{}
        sources:Context := sourceContext
        sources:TargetIndex := targetInfo:TargetSourceIndex
        sources:Rdds := SqlWorkarea.ResolveRdds(sourceContext:TableList)
        IF SqlQueryFacts.HasOuterJoin(sourceContext)
            sources:OuterState := SqlOuterJoinRuntimeState.Create(sourceContext, sources:TargetIndex, NULL)
        ENDIF

        TRY
            PlanMatches(sources, targetInfo:Target, actualTarget, aliases, update, whereClause, hasVolatileExpressions)
            RETURN sources
        CATCH
            sources:Dispose()
            THROW
        END TRY

    PRIVATE STATIC METHOD PlanMatches(sources AS SqlDmlSources, target AS IRdd, actualTarget AS STRING, aliases AS Dictionary<STRING,STRING>, ;
        update AS FoxUpdateContext, whereClause AS SqlExpressionContext, hasVolatileExpressions AS LOGIC) AS VOID
        // SET expressions can change the rows that qualify for a later target.
        VAR sourceContext := sources:Context
        LOCAL restriction := NULL AS SqlExpressionContext
        IF !hasVolatileExpressions .AND. whereClause != NULL .AND. !SqlExpressionAnalysis.Analyze(whereClause):ContainsSubquery
            VAR candidate := SqlExpressionSafety.CandidatePredicate(whereClause, SqlAliasScope{aliases})
            IF sources:OuterState == NULL .OR. candidate == whereClause
                restriction := candidate
            ENDIF
        ENDIF
        IF restriction != sourceContext:WhereClause
            // Share the bound inputs. Only the join planner sees this restriction.
            sourceContext := SqlSelectBranch.CopySelectBranch(sourceContext, sourceContext:TargetCursor, TRUE)
            sourceContext:WhereClause := restriction
        ENDIF
        sources:Adaptive := !hasVolatileExpressions .AND. restriction == whereClause .AND. ;
            CanOptimizeDmlSources(sourceContext, target, aliases, update)
        IF sourceContext:TableList:Count == 1
            // The target may supply a much smaller set of source keys.
            IF sources:Adaptive .AND. whereClause != NULL
                RETURN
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
            sources:GroupByTarget()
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
        RETURN
END CLASS

END NAMESPACE
