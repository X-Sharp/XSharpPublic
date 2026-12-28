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

INTERNAL STATIC CLASS SqlDmlSourceMatches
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
            IF SqlDmlPredicate.EvaluateDmlWhere(targetRdd, targetRecord, whereClause, plan)
                sources:MatchedRow := row
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD IsUnmatchedRightJoinTarget(source AS FoxSelectContext, targetSourceIndex AS INT, ;
        sourceRow AS LONG[]) AS LOGIC
        IF source:HasNestedJoinGroups
            RETURN IsUnmatchedRightJoinTargetInNode(source:FromRoot, targetSourceIndex, sourceRow)
        ENDIF
        FOR LOCAL joinIndex := 0 AS INT TO source:Joins:Count - 1
            IF source:Joins[joinIndex]:Kind != FoxSelectJoinKind.Right .OR. ;
               targetSourceIndex != joinIndex + 1
                LOOP
            ENDIF
            FOR LOCAL leftSourceIndex := 0 AS INT TO joinIndex
                IF sourceRow[leftSourceIndex + 1] != 0
                    RETURN FALSE
                ENDIF
            NEXT
            // VFP does not update a target row that was produced only by the
            // preserved side of a RIGHT JOIN with no matching source row.
            RETURN TRUE
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD IsUnmatchedRightJoinTargetInNode(node AS FoxSelectFromNode, ;
        targetSourceIndex AS INT, sourceRow AS LONG[]) AS LOGIC
        IF node == NULL .OR. node:Kind == FoxSelectFromNodeKind.Source
            RETURN FALSE
        ENDIF
        IF node:JoinKind == FoxSelectJoinKind.Right .AND. ;
           SqlJoinTreeAnalysis.ContainsSource(node:RightNode, targetSourceIndex) .AND. ;
           SqlJoinTreeAnalysis.IsNullExtended(node:LeftNode, sourceRow)
            RETURN TRUE
        ENDIF
        RETURN IsUnmatchedRightJoinTargetInNode(node:LeftNode, targetSourceIndex, sourceRow) .OR. ;
               IsUnmatchedRightJoinTargetInNode(node:RightNode, targetSourceIndex, sourceRow)
END CLASS

END NAMESPACE
