//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD ComputeNullableJoinSources(source AS FoxSelectContext) AS LOGIC[]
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
END CLASS

END NAMESPACE
