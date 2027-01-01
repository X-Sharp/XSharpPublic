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

INTERNAL PARTIAL CLASS SqlDmlSources
    INTERNAL Context AS FoxSelectContext
    INTERNAL TargetIndex AS INT
    INTERNAL Adaptive AS LOGIC
    PRIVATE MatchedRow AS LONG[]
    INTERNAL Rdds AS IRdd[]
    INTERNAL OuterState AS SqlOuterJoinRuntimeState

    INTERNAL METHOD CaptureMatch() AS LONG[]
        RETURN SELF:MatchedRow ?? <LONG>{(LONG)SELF:Rdds[1]:RecNo}

    // Leave the first match positioned for UPDATE assignments. DELETE only
    // needs existence and records its matches before applying deletions.
    INTERNAL METHOD Match(targetRdd AS IRdd, ;
        targetRecord AS LONG, whereClause AS SqlExpressionContext, plan AS SqlDmlPlan) AS LOGIC
        SELF:TargetRecord := targetRecord
        VAR rows := SELF:Rows
        IF SELF:ByTarget != NULL .AND. !SELF:ByTarget:TryGetValue(targetRecord, OUT rows)
            RETURN FALSE
        ENDIF
        VAR matches := SqlCandidates{SELF:Lookup, SELF:Records, rows?:Count ?? 0}
        VAR singleSource := SELF:Rdds:Length == 1
        VAR scanTarget := !singleSource .AND. SELF:TargetIndex >= 0 .AND. SELF:ByTarget == NULL .AND. !matches:Probed
        IF !scanTarget .AND. whereClause == NULL .AND. !(plan IS SqlUpdatePlan)
            RETURN matches:Count > 0
        ENDIF
        FOR LOCAL i := 0 AS INT TO matches:Count - 1
            VAR record := matches:At(i)
            LOCAL row := NULL AS LONG[]
            IF singleSource
                SqlWorkarea.GoToChecked(SELF:Rdds[1], (DWORD)record)
            ELSE
                row := rows[record]
                IF scanTarget .AND. row[SELF:TargetIndex + 1] != targetRecord
                    LOOP
                ENDIF
                IF SELF:TargetIndex >= 0 .AND. plan IS SqlUpdatePlan .AND. ;
                   IsUnmatchedRightJoinTarget(SELF:Context, SELF:TargetIndex, row)
                    LOOP
                ENDIF
                SqlRowPosition.Restore(SELF:Context:TableList, SELF:Rdds, row, SELF:OuterState)
            ENDIF
            IF SqlDmlPredicate.EvaluateDmlWhere(targetRdd, targetRecord, whereClause, plan)
                SELF:MatchedRow := row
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
