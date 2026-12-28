//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Linq
USING System.Collections.Generic
USING System.Text
using XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Parsers

PARTIAL CLASS SQLParser
    PRIVATE METHOD AddSelectTableSource(stmt AS FoxSelectContext, tableName AS STRING, tableAlias AS STRING, ;
        derivedQuery AS FoxSelectContext, bufferingExpression := NULL AS SqlExpressionContext) AS VOID
        stmt:TableList:Add(tableName)
        VAR sourceAlias := tableAlias ?? tableName
        stmt:SourceAliases:Add(sourceAlias)
        stmt:SourceBufferingExpressions:Add(bufferingExpression)
        stmt:TableAliases[sourceAlias] := tableName
        IF derivedQuery != NULL
            stmt:DerivedTables[tableAlias] := derivedQuery
        ENDIF
        RETURN

    PRIVATE METHOD MergeSelectFromGroup(target AS FoxSelectContext, group AS FoxSelectContext, ;
        sourceNode OUT FoxSelectFromNode) AS LOGIC
        sourceNode := NULL
        LOCAL leafOffset := target:TableList:Count AS INT
        LOCAL joinOffset := target:Joins:Count AS INT

        FOREACH VAR aliasEntry IN group:TableAliases
            IF target:TableAliases:ContainsKey(aliasEntry:Key)
                SELF:SetError("Duplicate table alias: " + aliasEntry:Key)
                RETURN FALSE
            ENDIF
        NEXT

        FOREACH VAR tableName IN group:TableList
            target:TableList:Add(tableName)
        NEXT
        FOREACH VAR aliasName IN group:SourceAliases
            target:SourceAliases:Add(aliasName)
        NEXT
        FOREACH VAR bufferingExpr IN group:SourceBufferingExpressions
            target:SourceBufferingExpressions:Add(bufferingExpr)
        NEXT
        FOREACH VAR aliasEntry IN group:TableAliases
            target:TableAliases[aliasEntry:Key] := aliasEntry:Value
        NEXT
        FOREACH VAR derivedEntry IN group:DerivedTables
            target:DerivedTables[derivedEntry:Key] := derivedEntry:Value
        NEXT
        FOREACH VAR joinContext IN group:Joins
            VAR copy := FoxSelectJoinContext{}
            copy:TableName := joinContext:TableName
            copy:Alias := joinContext:Alias
            copy:Kind := joinContext:Kind
            copy:OnClause := joinContext:OnClause
            copy:IsCommaSource := joinContext:IsCommaSource
            target:Joins:Add(copy)
        NEXT

        sourceNode := SELF:CloneSelectFromNode(group:FromRoot, leafOffset, joinOffset)
        RETURN sourceNode != NULL

    PRIVATE METHOD CloneSelectFromNode(source AS FoxSelectFromNode, leafOffset AS INT, ;
        joinOffset AS INT) AS FoxSelectFromNode
        IF source == NULL
            RETURN NULL
        ENDIF
        VAR copy := FoxSelectFromNode{}
        copy:Kind := source:Kind
        copy:LeafIndex := source:LeafIndex + leafOffset
        copy:JoinKind := source:JoinKind
        copy:OnClause := source:OnClause
        copy:JoinIndex := source:JoinIndex + joinOffset
        copy:IsCommaSource := source:IsCommaSource
        copy:LeftNode := SELF:CloneSelectFromNode(source:LeftNode, leafOffset, joinOffset)
        copy:RightNode := SELF:CloneSelectFromNode(source:RightNode, leafOffset, joinOffset)
        RETURN copy
END CLASS

END NAMESPACE
