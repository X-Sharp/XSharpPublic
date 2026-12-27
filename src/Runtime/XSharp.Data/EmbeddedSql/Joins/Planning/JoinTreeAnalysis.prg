//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlJoinTreeAnalysis
    INTERNAL STATIC METHOD NullableSources(source AS FoxSelectContext) AS LOGIC[]
        LOCAL nullableSources := LOGIC[]{source:TableList:Count} AS LOGIC[]
        IF source:HasNestedJoinGroups
            MarkNullableJoinSources(source:FromRoot, FALSE, nullableSources)
        ELSE
            FOR LOCAL joinIndex := 0 AS INT TO source:Joins:Count - 1
                VAR joinKind := source:Joins[joinIndex]:Kind
                IF joinKind == FoxSelectJoinKind.Left
                    nullableSources[joinIndex + 2] := TRUE
                ELSEIF joinKind == FoxSelectJoinKind.Right
                    FOR LOCAL sourceIndex := 0 AS INT TO joinIndex
                        nullableSources[sourceIndex + 1] := TRUE
                    NEXT
                ELSEIF joinKind == FoxSelectJoinKind.Full
                    FOR LOCAL sourceIndex := 0 AS INT TO joinIndex + 1
                        nullableSources[sourceIndex + 1] := TRUE
                    NEXT
                ENDIF
            NEXT
        ENDIF
        RETURN nullableSources

    PRIVATE STATIC METHOD MarkNullableJoinSources(node AS FoxSelectFromNode, inheritedNullable AS LOGIC, ;
        nullableSources AS LOGIC[]) AS VOID
        IF node == NULL
            RETURN
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            IF inheritedNullable
                nullableSources[node:LeafIndex + 1] := TRUE
            ENDIF
            RETURN
        ENDIF
        NullableJoinInputs(node:JoinKind, inheritedNullable, OUT VAR leftNullable, OUT VAR rightNullable)
        MarkNullableJoinSources(node:LeftNode, leftNullable, nullableSources)
        MarkNullableJoinSources(node:RightNode, rightNullable, nullableSources)
        RETURN

    PRIVATE STATIC METHOD NullableJoinInputs(kind AS FoxSelectJoinKind, inherited AS LOGIC, ;
        leftNullable OUT LOGIC, rightNullable OUT LOGIC) AS VOID
        leftNullable := inherited .OR. kind == FoxSelectJoinKind.Right .OR. kind == FoxSelectJoinKind.Full
        rightNullable := inherited .OR. kind == FoxSelectJoinKind.Left .OR. kind == FoxSelectJoinKind.Full
        RETURN

    INTERNAL STATIC METHOD CollectLeaves(node AS FoxSelectFromNode, selectCtx AS FoxSelectContext, ;
        leafIndices AS List<INT>, tableNames AS List<STRING>) AS LOGIC
        IF node == NULL
            RETURN FALSE
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            leafIndices:Add(node:LeafIndex)
            tableNames:Add((STRING)selectCtx:TableList[node:LeafIndex])
            RETURN FALSE
        ENDIF
        VAR leftNullable := CollectLeaves(node:LeftNode, selectCtx, leafIndices, tableNames)
        VAR rightNullable := CollectLeaves(node:RightNode, selectCtx, leafIndices, tableNames)
        RETURN leftNullable .OR. rightNullable .OR. ;
            (node:JoinKind != FoxSelectJoinKind.Inner .AND. node:JoinKind != FoxSelectJoinKind.Cross)

    // A streamed parent must never reposition a different operand to evaluate ON.
    INTERNAL STATIC METHOD OperandsInScope(node AS FoxSelectFromNode, query AS FoxSelectContext, ;
        aliases AS SqlAliasScope, first OUT INT, last OUT INT) AS LOGIC
        IF node:Kind == FoxSelectFromNodeKind.Source
            first := node:LeafIndex
            last := first
            RETURN TRUE
        ENDIF
        VAR leftValid := OperandsInScope(node:LeftNode, query, aliases, OUT first, OUT VAR _)
        IF !OperandsInScope(node:RightNode, query, aliases, OUT VAR _, OUT last) .OR. !leftValid
            RETURN FALSE
        ENDIF
        IF node:OnClause != NULL
            FOREACH VAR dependency IN node:OnClause:GetTableDependencies(aliases)
                LOCAL i := first AS INT
                DO WHILE i <= last .AND. !String.Equals((STRING)query:TableList[i], dependency, StringComparison.OrdinalIgnoreCase)
                    i++
                ENDDO
                IF i > last
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        RETURN TRUE

    INTERNAL STATIC METHOD IsSourceNullable(node AS FoxSelectFromNode, targetSourceIndex AS INT, ;
        inheritedNullable AS LOGIC, targetFound OUT LOGIC, targetInFullJoin OUT LOGIC) AS LOGIC
        targetFound := FALSE
        targetInFullJoin := FALSE
        IF node == NULL
            RETURN FALSE
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            targetFound := node:LeafIndex == targetSourceIndex
            RETURN inheritedNullable .AND. targetFound
        ENDIF

        NullableJoinInputs(node:JoinKind, inheritedNullable, OUT VAR leftNullable, OUT VAR rightNullable)
        LOCAL nullableLeft := IsSourceNullable(node:LeftNode, targetSourceIndex, ;
            leftNullable, OUT VAR leftFound, OUT VAR leftFull) AS LOGIC
        LOCAL nullableRight := IsSourceNullable(node:RightNode, targetSourceIndex, ;
            rightNullable, OUT VAR rightFound, OUT VAR rightFull) AS LOGIC
        targetFound := leftFound .OR. rightFound
        targetInFullJoin := leftFull .OR. rightFull .OR. ;
            (node:JoinKind == FoxSelectJoinKind.Full .AND. targetFound)
        RETURN nullableLeft .OR. nullableRight

    INTERNAL STATIC METHOD ContainsSource(node AS FoxSelectFromNode, sourceIndex AS INT) AS LOGIC
        IF node == NULL
            RETURN FALSE
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            RETURN node:LeafIndex == sourceIndex
        ENDIF
        RETURN ContainsSource(node:LeftNode, sourceIndex) .OR. ;
               ContainsSource(node:RightNode, sourceIndex)

    INTERNAL STATIC METHOD IsNullExtended(node AS FoxSelectFromNode, sourceRow AS LONG[]) AS LOGIC
        IF node == NULL
            RETURN TRUE
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            RETURN sourceRow[node:LeafIndex + 1] == 0
        ENDIF
        RETURN IsNullExtended(node:LeftNode, sourceRow) .AND. ;
               IsNullExtended(node:RightNode, sourceRow)
END CLASS

END NAMESPACE
