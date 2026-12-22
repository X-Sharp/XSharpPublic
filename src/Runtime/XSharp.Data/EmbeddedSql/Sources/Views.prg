//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    INTERNAL STATIC METHOD ExpandDatabaseViews(selectCtx AS FoxSelectContext, viewStack AS HashSet<STRING>) AS VOID
        IF SqlDatabaseAdapter.OpenSourcesOnly
            RETURN
        ENDIF
        LOCAL database := XSharp.RDD.DbcManager.ActiveDatabase AS XSharp.RDD.DbcDatabase
        IF database == NULL .OR. selectCtx == NULL
            RETURN
        ENDIF
        // Expand views in pre-existing derived tables before inserting newly expanded views.
        IF selectCtx:DerivedTables != NULL .AND. selectCtx:DerivedTables:Count > 0
            LOCAL existingDerived := List<FoxSelectContext>{selectCtx:DerivedTables:Values} AS List<FoxSelectContext>
            FOREACH VAR derived IN existingDerived
                ExpandDatabaseViews(derived, viewStack)
            NEXT
        ENDIF
        FOR LOCAL tableIndex := 0 AS INT TO selectCtx:TableList:Count - 1
            LOCAL sourceName := (STRING)selectCtx:TableList[tableIndex] AS STRING
            IF selectCtx:DerivedTables:ContainsKey(sourceName)
                LOOP
            ENDIF
            LOCAL view := database:FindView(sourceName) AS XSharp.RDD.DbcView
            IF view == NULL
                LOOP
            ENDIF
            LOCAL viewAlias := sourceName AS STRING
            IF selectCtx:SourceAliases != NULL .AND. tableIndex < selectCtx:SourceAliases:Count .AND. ;
               !String.IsNullOrEmpty(selectCtx:SourceAliases[tableIndex])
                viewAlias := selectCtx:SourceAliases[tableIndex]
            ELSE
                FOREACH VAR aliasEntry IN selectCtx:TableAliases
                    IF String.Equals(aliasEntry:Value, sourceName, StringComparison.OrdinalIgnoreCase)
                        viewAlias := aliasEntry:Key
                        EXIT
                    ENDIF
                NEXT
            ENDIF
            LOCAL viewSql := view:Properties:GetValue<STRING>(XSharp.RDD.DatabasePropertyType.SQL) AS STRING
            IF String.IsNullOrWhiteSpace(viewSql)
                THROW Error{"View has no stored SELECT definition: " + sourceName}
            ENDIF
            IF !viewStack:Add(sourceName)
                THROW Error{"Circular view reference detected: " + sourceName}
            ENDIF
            LOCAL viewContext := ParseSqlSelectDefinition(viewSql) AS FoxSelectContext
            ExpandDatabaseViews(viewContext, viewStack)
            viewStack:Remove(sourceName)
            selectCtx:TableList[tableIndex] := viewAlias
            selectCtx:TableAliases[viewAlias] := viewAlias
            selectCtx:DerivedTables[viewAlias] := viewContext
            IF tableIndex > 0 .AND. tableIndex - 1 < selectCtx:Joins:Count .AND. ;
               !selectCtx:HasNestedJoinGroups
                selectCtx:Joins[tableIndex - 1]:TableName := viewAlias
            ENDIF
        NEXT
        FOREACH VAR expression IN selectCtx:SelectList
            ExpandDatabaseViewsInExpression(expression, viewStack)
        NEXT
        ExpandDatabaseViewsInExpression(selectCtx:WhereClause, viewStack)
        ExpandDatabaseViewsInExpression(selectCtx:HavingClause, viewStack)
        FOREACH VAR joinContext IN selectCtx:Joins
            ExpandDatabaseViewsInExpression(joinContext:OnClause, viewStack)
        NEXT
        IF selectCtx:UnionBranches != NULL
            FOREACH VAR branch IN selectCtx:UnionBranches
                ExpandDatabaseViews(branch, viewStack)
            NEXT
        ENDIF
        RETURN

    PRIVATE STATIC METHOD ExpandDatabaseViewsInExpression(expression AS SqlExpressionContext, ;
        viewStack AS HashSet<STRING>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. ;
           subqueryExpression:Subquery != NULL
            ExpandDatabaseViews(subqueryExpression:Subquery, viewStack)
        ENDIF
        expression:ForEachChild({ child => ExpandDatabaseViewsInExpression(child, viewStack) })
        RETURN
END CLASS

END NAMESPACE
