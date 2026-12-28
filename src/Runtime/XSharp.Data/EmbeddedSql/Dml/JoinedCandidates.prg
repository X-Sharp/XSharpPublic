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
    // Leave the first match positioned for UPDATE assignments. DELETE only
    // needs existence and records its matches before applying deletions.
    INTERNAL STATIC METHOD MatchDmlSource(sources AS SqlDmlSources, targetRdd AS IRdd, ;
        targetRecord AS LONG, whereClause AS SqlExpressionContext, plan AS SqlDmlPlan) AS LOGIC
        sources:TargetRecord := targetRecord
        VAR rows := sources:Rows
        IF sources:ByTarget != NULL .AND. !sources:ByTarget:TryGetValue(targetRecord, OUT rows)
            RETURN FALSE
        ENDIF
        VAR matches := SqlCandidates{sources:Lookup, sources:Records, rows?:Count ?? 0}
        VAR singleSource := sources:Rdds:Length == 1
        VAR scanTarget := !singleSource .AND. sources:TargetIndex >= 0 .AND. sources:ByTarget == NULL .AND. !matches:Probed
        IF !scanTarget .AND. whereClause == NULL .AND. !(plan IS SqlUpdatePlan)
            RETURN matches:Count > 0
        ENDIF
        FOR LOCAL i := 0 AS INT TO matches:Count - 1
            VAR record := matches:At(i)
            LOCAL row := NULL AS LONG[]
            IF singleSource
                SqlWorkarea.GoToChecked(sources:Rdds[1], (DWORD)record)
            ELSE
                row := rows[record]
                IF scanTarget .AND. row[sources:TargetIndex + 1] != targetRecord
                    LOOP
                ENDIF
                IF sources:TargetIndex >= 0 .AND. plan IS SqlUpdatePlan .AND. ;
                   IsUnmatchedRightJoinTarget(sources:Context, sources:TargetIndex, row)
                    LOOP
                ENDIF
                SqlRowPosition.Restore(sources:Context:TableList, sources:Rdds, row, sources:OuterState)
            ENDIF
            IF EvaluateDmlWhere(targetRdd, targetRecord, whereClause, plan)
                sources:MatchedRow := row
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    // A join can skip unmatched targets, but successful DML stops at the last
    // physical WHERE candidate, even when that record is deleted or unmatched.
    PRIVATE STATIC METHOD LimitDmlTargets(records AS LONG, candidates AS RecordBitmap, matches AS IEnumerable<LONG>) AS RecordBitmap
        VAR last := candidates?:LastMatch() ?? records
        IF last == 0
            RETURN candidates
        ENDIF
        VAR result := RecordBitmap{}{Length := records}
        FOREACH VAR rec IN matches
            IF candidates == NULL .OR. candidates:GetMatchState(rec) == RecordBitmap.RecordMatchState.Match
                result:SetMatchState(rec, RecordBitmap.RecordMatchState.Match)
            ENDIF
        NEXT
        result:SetMatchState(last, RecordBitmap.RecordMatchState.Match)
        RETURN result

    PRIVATE STATIC METHOD DmlSourceRecords(sources AS SqlDmlSources, target AS IRdd, scope AS SqlAliasScope, ;
        lookup AS ISqlKeySource, pair AS SqlEqualityKeyFieldPair, sourceCount AS LONG) AS IList<LONG>
        VAR bitmap := sources:SourceBitmap
        IF pair != NULL
            VAR rows := SqlJoinLookupPlanner.TryFilterJoinKeys(scope, lookup, sources:Rdds[1], target, sourceCount, bitmap, ;
                SqlEqualityKeyFieldPair{pair:InnerField, pair:OuterField})
            IF rows != NULL
                RETURN rows
            ENDIF
        ENDIF
        // Without a selective bitmap the hash builder can scan the source once.
        RETURN IIF(bitmap == NULL, NULL, SqlCandidateRecords.Collect(sources:Context:TableList[0], bitmap, TRUE))

    PRIVATE STATIC METHOD JoinedDmlCandidates(sources AS SqlDmlSources, target AS SqlDmlTargetInfo, ;
        whereClause AS SqlExpressionContext, aliases AS Dictionary<STRING,STRING>, plan AS SqlDmlPlan, records AS LONG) AS RecordBitmap
        VAR rdd := target:Target
        IF sources:TargetIndex >= 0 .AND. sources:Rdds:Length > 1
            IF sources:ByTarget != NULL .AND. sources:Adaptive .AND. sources:ByTarget:Count < (records >> 1)
                RETURN LimitDmlTargets(records, NULL, sources:ByTarget:Keys)
            ENDIF
            RETURN NULL
        ENDIF

        VAR candidates := DmlCandidates(rdd, whereClause, records, aliases, plan, target, sources)
        VAR firstOnly := sources:Adaptive .AND. whereClause == plan:CandidateClause
        whereClause := plan:CandidateClause
        IF sources:Rdds:Length == 1 .AND. sources:Records == NULL
            VAR targetCount := candidates?:CountMatches() ?? records
            VAR sourceCount := sources:SourceBitmap?:CountMatches() ?? (LONG)sources:Rdds[1]:RecCount
            VAR table := sources:Context:TableList[0]
            IF targetCount == 0 .OR. sourceCount == 0
                sources:Records := List<LONG>{}
                RETURN candidates
            ENDIF
            IF whereClause != NULL .AND. SqlKeyProbe.IsSparse(sourceCount, targetCount)
                // Finish all reads of the small target key set and source probes before any writes.
                VAR input := SqlJoinLookupInput{NULL, whereClause, aliases, <STRING>{target:TargetArea}, table}
                input:FirstOnly := firstOnly
                VAR lookup := SqlJoinLookupPlanner.TryCreateJoinHashLookup(input, NULL, TRUE, ;
                    { => SqlCandidateRecords.Collect(target:TargetArea, candidates, TRUE) }, ;
                    { keys, pair => DmlSourceRecords(sources, rdd, plan:OuterScope:AliasScope, keys, pair, sourceCount) })
                IF lookup != NULL
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
                    sources:Lookup := lookup
                    RETURN candidates
                ENDIF
            ENDIF
            sources:Records := SqlCandidateRecords.Collect(table, sources:SourceBitmap, TRUE)
            IF sources:Records:Count == 0 .OR. targetCount <= SqlJoinPlanner.MaxNestedLoopPairs / sources:Records:Count
                RETURN candidates
            ENDIF
        ENDIF

        sources:Lookup := TryCreateDmlSourceLookup(sources, target, whereClause, aliases, plan, candidates, firstOnly)
        IF sources:Lookup == NULL .AND. sources:Adaptive .AND. SqlTemporaryIndexStore.Enabled .AND. ;
           whereClause != NULL .AND. sources:TargetIndex < 0 .AND. sources:Count > 0 .AND. StableDmlTarget(rdd)
            // Build only over independent, read-only inputs. The target key is evaluated
            // anew for each target row and the original predicate selects the first match.
            FOREACH VAR source IN sources:Rdds
                IF !SqlCorrelationBinding.StableCorrelationSources(rdd, source)
                    RETURN candidates
                ENDIF
            NEXT
            VAR context := sources:Context
            VAR probes := candidates?:CountMatches() ?? records
            IF sources:Rows == NULL
                sources:Lookup := SqlTemporaryBinding.Records(plan:OuterScope, context, whereClause, ;
                    <STRING>{target:TargetArea}, context:TableList, probes, sources:Records, NULL)
            ELSE
                sources:Lookup := SqlTemporaryBinding.Tuples(plan:OuterScope, context, whereClause, ;
                    <STRING>{target:TargetArea}, context:TableList, probes, sources:Rows, NULL, ;
                    { slot => SqlRowPosition.Restore(context:TableList, sources:Rdds, sources:Rows[slot - 1], sources:OuterState) })
            ENDIF
        ENDIF
        IF sources:Adaptive .AND. sources:Lookup IS ISqlKeySource VAR keySource .AND. keySource:SingleKey != NULL
            VAR matches := SqlJoinLookupPlanner.TryFilterJoinKeys(plan:OuterScope:AliasScope, keySource, rdd, sources:Rdds[1], ;
                candidates?:CountMatches() ?? records)
            IF matches != NULL
                RETURN LimitDmlTargets(records, candidates, matches)
            ENDIF
        ENDIF
        RETURN candidates

    PRIVATE STATIC METHOD TryCreateDmlSourceLookup(sources AS SqlDmlSources, target AS SqlDmlTargetInfo, ;
        whereClause AS SqlExpressionContext, aliases AS Dictionary<STRING,STRING>, plan AS SqlDmlPlan, ;
        candidates AS RecordBitmap, firstOnly AS LOGIC) AS ISqlCandidateLookup
        IF whereClause == NULL .OR. sources:TargetIndex >= 0 .OR. sources:Count == 0
            RETURN NULL
        ENDIF
        VAR outerTables := List<STRING>{1}
        outerTables:Add(target:TargetArea)
        IF sources:Records != NULL
            IF sources:Rdds[1] == target:Target
                RETURN NULL
            ENDIF
            VAR input := SqlJoinLookupInput{NULL, whereClause, aliases, outerTables, sources:Context:TableList[0]}
            input:FirstOnly := firstOnly
            VAR lookup := SqlJoinLookupPlanner.TryCreateJoinHashLookup(input, sources:Records)
            IF lookup != NULL
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
            ENDIF
            RETURN lookup
        ENDIF

        IF sources:Lookup != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinedDmlHashLookups)
            RETURN sources:Lookup
        ENDIF
        // Index the combinations by ordinal, preserving duplicates and first-match order.
        VAR targetCount := IIF(candidates != NULL, candidates:CountMatches(), (LONG)target:Target:RecCount)
        IF targetCount <= 1 .OR. targetCount <= SqlJoinPlanner.MaxNestedLoopPairs / sources:Count .OR. ;
           !SqlExpressionSafety.IsSafeEarlyExitPredicate(whereClause, plan:OuterScope:AliasScope) .OR. ;
           !(target:Target IS Workarea VAR targetArea) .OR. targetArea:HasRelations
            RETURN NULL
        ENDIF
        FOREACH VAR source IN sources:Rdds
            IF source == target:Target .OR. !(source IS Workarea VAR area) .OR. area:HasRelations
                RETURN NULL
            ENDIF
        NEXT
        VAR joined := SqlJoinLookupPlanner.TryCreateGroupedJoinHashLookup(whereClause, aliases, sources:Context, sources:Rdds, ;
            outerTables, sources:Context:TableList, NULL, sources:Rows, sources:OuterState)
        IF joined != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinedDmlHashLookups)
        ENDIF
        RETURN joined
END CLASS

END NAMESPACE
