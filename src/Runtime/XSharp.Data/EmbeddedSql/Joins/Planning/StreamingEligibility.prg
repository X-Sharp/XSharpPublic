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
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlJoinEligibility
    INTERNAL STATIC METHOD IsStableJoinSource(rdd AS IRdd) AS LOGIC
        RETURN rdd IS Workarea VAR area .AND. !area:HasRelations .AND. SqlWorkarea.IsWorkareaUnfilteredUnordered(rdd)

    INTERNAL STATIC METHOD CanStreamJoin(query AS FoxSelectContext, rdds AS IRdd[], scope AS SqlCorrelationScope) AS LOGIC
        // Finish ON checks before replacing an existing target or applying unordered TOP.
        IF rdds:Length < 2 .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .OR. SqlQueryFacts.HasUnorderedTop(query) .OR. scope == NULL .OR. ;
           SqlWorkarea.TryGetRdd(SqlEngine.SelectResultAlias(query)) != NULL .OR. ;
           !SqlQueryFacts.HasStableJoinExpressions(query) .OR. SqlExpressionSafety.ContainsPotentiallyVolatileExpression(query:TopExpression)
            RETURN FALSE
        ENDIF
        FOREACH VAR rdd IN rdds
            IF !IsStableJoinSource(rdd)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN HasSafeJoinPredicates(query, scope:AliasScope, rdds:Length > 2)

    INTERNAL STATIC METHOD HasSafeJoinPredicates(query AS FoxSelectContext, aliases AS SqlAliasScope, ;
        checkOperands AS LOGIC, purpose := SqlPredicateUse.EarlyExit AS SqlPredicateUse) AS LOGIC
        FOREACH VAR joinContext IN query:Joins
            IF !SqlExpressionSafety.CanSkipPredicate(joinContext:OnClause, aliases, purpose)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN !checkOperands .OR. (query:FromRoot != NULL .AND. ;
            SqlJoinTreeAnalysis.OperandsInScope(query:FromRoot, query, aliases, OUT VAR _, OUT VAR _))

    INTERNAL STATIC METHOD MayUseJoinIndex(query AS FoxSelectContext, onClause AS SqlExpressionContext, ;
        leftTables AS IList<STRING>, rightTable AS STRING, whereKeys AS SqlExpressionContext, ;
        streamable OUT LOGIC, scope := NULL AS SqlAliasScope) AS LOGIC
        streamable := FALSE
        VAR input := SqlJoinLookupInput{onClause, whereKeys, query:TableAliases, leftTables, rightTable}
        VAR keys := SqlJoinLookupPlanner.CollectJoinEquiKeys(input, OUT VAR _)
        FOREACH VAR pair IN keys
            VAR order := SqlJoinIndexEligibility.FindJoinOrder(pair)
            IF order <= 0
                LOOP
            ENDIF
            // Switching to physical-order buckets is safe only for ascending exact keys.
            VAR rdd := IIF(scope == NULL, NULL, SqlWorkarea.TryGetRdd(rightTable))
            IF rdd == NULL .OR. ;
               SqlJoinIndexEligibility.JoinProbeField(pair, scope, rdd, rdd:FieldIndex(pair:InnerField:Name), order, NULL) == NULL
                streamable := FALSE
                RETURN TRUE
            ENDIF
            streamable := TRUE
        NEXT
        RETURN streamable

    INTERNAL STATIC METHOD FirstStreamingStep(query AS FoxSelectContext, whereKeys AS SqlExpressionContext, ;
        scope AS SqlAliasScope, indexed OUT LOGIC[]) AS INT
        indexed := NULL
        FOR LOCAL i := query:Joins:Count - 1 AS INT DOWNTO 1
            IF MayUseJoinIndex(query, query:Joins[i]:OnClause, query:TableList:GetRange(0, i + 1), ;
                query:TableList[i + 1], whereKeys, OUT VAR streamable, scope)
                IF !streamable
                    RETURN i
                ENDIF
                indexed ??= LOGIC[]{query:Joins:Count}
                indexed[i + 1] := TRUE
            ENDIF
        NEXT
        RETURN 0
END CLASS

END NAMESPACE
