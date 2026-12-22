//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Parsers
USING XSharp.Data.Query
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlFieldBinding
    /// <summary>
    /// Resolves a table alias to its backing work-area name without overwriting
    /// the original identifier when the alias map does not contain it.
    /// </summary>
    INTERNAL STATIC METHOD ResolveSourceTable(aliasOrTable AS STRING, ;
        aliases AS IDictionary<STRING,STRING>) AS STRING
        IF String.IsNullOrEmpty(aliasOrTable) .OR. aliases == NULL
            RETURN aliasOrTable
        ENDIF
        IF aliases:TryGetValue(aliasOrTable, OUT VAR resolved) .AND. !String.IsNullOrEmpty(resolved)
            RETURN resolved
        ENDIF
        RETURN aliasOrTable

    // Schema inference and GROUP BY must see memo fields even when a direct read is unsafe.
    INTERNAL STATIC METHOD ResolveFieldSource(name AS SqlNameExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        tableName OUT STRING) AS IRdd
        IF aliases IS SqlAliasScope VAR scope
            IF !scope:TryResolveField(name, OUT tableName, OUT VAR _, FALSE)
                RETURN NULL
            ENDIF
        ELSEIF String.IsNullOrEmpty(name:Table)
            RETURN SqlAliasScope.FindFieldSource(aliases, name:Name, OUT tableName)
        ELSE
            tableName := ResolveSourceTable(name:Table, aliases)
        ENDIF
        RETURN SqlWorkarea.TryGetRdd(tableName)

    INTERNAL STATIC METHOD IsSourceTableColumn(nameExpr AS SqlNameExpressionContext, ;
        selectCtx AS FoxSelectContext, context AS SqlExpressionEvaluationContext) AS LOGIC
        IF nameExpr == NULL .OR. nameExpr:IsMemoryVariable(context:TableAliases)
            RETURN FALSE
        ENDIF
        IF context:TableAliases IS SqlAliasScope VAR aliasScope
            IF aliasScope:TryResolveField(nameExpr, OUT VAR _, OUT VAR scopeDepth, FALSE)
                RETURN scopeDepth == 0
            ENDIF
            RETURN !String.IsNullOrEmpty(nameExpr:Table) .AND. ;
                   nameExpr:TryResolveQualifier(context:TableAliases, OUT VAR _)
        ENDIF
        IF !String.IsNullOrEmpty(nameExpr:Table)
            RETURN nameExpr:TryResolveQualifier(context:TableAliases, OUT VAR _)
        ENDIF
        IF selectCtx == NULL .OR. selectCtx:TableList == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR tableName IN selectCtx:TableList
            VAR rdd := SqlWorkarea.TryGetRdd((STRING)tableName)
            IF rdd != NULL .AND. rdd:FieldIndex(nameExpr:Name) > 0
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    INTERNAL STATIC METHOD TryResolveNameTable(nameExpr AS SqlNameExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, tableName OUT STRING) AS LOGIC
        tableName := NULL
        IF nameExpr == NULL .OR. nameExpr:IsMemoryVariable(tableAliases)
            RETURN FALSE
        ENDIF
        IF tableAliases IS SqlAliasScope VAR aliasScope
            RETURN aliasScope:TryResolveField(nameExpr, OUT tableName, OUT VAR _, FALSE)
        ENDIF
        IF !String.IsNullOrEmpty(nameExpr:Table)
            tableName := ResolveSourceTable(nameExpr:Table, tableAliases)
            RETURN !String.IsNullOrEmpty(tableName)
        ENDIF
        RETURN SqlAliasScope.FindFieldSource(tableAliases, nameExpr:Name, OUT tableName) != NULL

    INTERNAL STATIC METHOD TryResolveDirectField(nameExpr AS SqlNameExpressionContext, ;
        context AS SqlExpressionEvaluationContext, tableName OUT STRING, fieldRdd OUT IRdd, fieldPos OUT DWORD) AS LOGIC
        tableName := NULL
        fieldRdd := NULL
        fieldPos := 0
        IF context:CheckTarget != NULL .AND. nameExpr != NULL .AND. !nameExpr:IsMemoryVariable(context:TableAliases)
            VAR target := context:CheckTarget
            IF String.IsNullOrEmpty(nameExpr:Table) .OR. String.Equals(nameExpr:Table, target:Alias, StringComparison.OrdinalIgnoreCase)
                fieldPos := (DWORD)target:FieldIndex(nameExpr:Name)
                IF fieldPos > 0
                    fieldRdd := target
                    tableName := target:Alias
                    RETURN TRUE
                ENDIF
            ENDIF
        ENDIF
        IF nameExpr == NULL .OR. context:NullExtendedTables == NULL .OR. ;
           context:NullExtendedTables:Count == 0 .OR. nameExpr:IsMemoryVariable(context:TableAliases)
            RETURN FALSE
        ENDIF
        IF context:TableAliases IS SqlAliasScope VAR aliasScope
            RETURN aliasScope:TryResolveField(nameExpr, OUT VAR scopedTable, OUT VAR _, FALSE) .AND. ;
                context:NullExtendedTables:ContainsKey(scopedTable) .AND. ;
                TryBindField(scopedTable, nameExpr:Name, OUT tableName, OUT fieldRdd, OUT fieldPos)
        ENDIF
        IF !String.IsNullOrEmpty(nameExpr:Table)
            VAR resolved := ResolveSourceTable(nameExpr:Table, context:TableAliases)
            RETURN !String.IsNullOrEmpty(resolved) .AND. ;
                context:NullExtendedTables:ContainsKey(resolved) .AND. ;
                TryBindField(resolved, nameExpr:Name, OUT tableName, OUT fieldRdd, OUT fieldPos)
        ENDIF
        // For unqualified names, only bind to a nullable table if no non-nullable source owns the column.
        IF context:TableAliases != NULL
            FOREACH VAR candidate IN context:TableAliases:Values
                IF !context:NullExtendedTables:ContainsKey(candidate)
                    VAR candidateRdd := SqlWorkarea.TryGetRdd(candidate)
                    IF candidateRdd != NULL .AND. candidateRdd:FieldIndex(nameExpr:Name) > 0
                        RETURN FALSE
                    ENDIF
                ENDIF
            NEXT
        ENDIF
        FOREACH VAR nullableTable IN context:NullExtendedTables:Keys
            IF TryBindField(nullableTable, nameExpr:Name, OUT tableName, OUT fieldRdd, OUT fieldPos)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD TryBindField(source AS STRING, fieldName AS STRING, ;
        tableName OUT STRING, fieldRdd OUT IRdd, fieldPos OUT DWORD) AS LOGIC
        VAR rdd := SqlWorkarea.TryGetRdd(source)
        VAR pos := IIF(rdd != NULL, rdd:FieldIndex(fieldName), 0)
        fieldPos := IIF(pos > 0, (DWORD)pos, 0u)
        fieldRdd := IIF(pos > 0, rdd, NULL)
        tableName := IIF(pos > 0, source, NULL)
        RETURN pos > 0

    INTERNAL STATIC METHOD EarlyExitField(expression AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        localOnly := FALSE AS LOGIC) AS RddFieldInfo
        RETURN ResolveSelectField(expression, aliases, OUT VAR _, localOnly)

    INTERNAL STATIC METHOD ResolveSelectField(expression AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        rdd OUT IRdd, localOnly AS LOGIC) AS RddFieldInfo
        rdd := NULL
        IF !(SqlExpressionContext.Unwrap(expression) IS SqlNameExpressionContext VAR name) .OR. ;
           !aliases:TryResolveField(name, OUT VAR tableName, OUT VAR depth, FALSE) .OR. (localOnly .AND. depth != 0)
            RETURN NULL
        ENDIF
        rdd := SqlWorkarea.TryGetRdd(tableName)
        VAR pos := IIF(rdd != NULL, rdd:FieldIndex(name:Name), 0)
        VAR field := IIF(pos > 0, rdd:GetField(pos), NULL)
        // A later memo read can fail even in a simple field projection or IS NULL test.
        IF field == NULL .OR. field:IsMemo .OR. field:FieldType == DbFieldType.Blob .OR. field:FieldType == DbFieldType.Unknown
            RETURN NULL
        ENDIF
        RETURN field

    INTERNAL STATIC METHOD BindSelectField(expression AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        logicalOnly := FALSE AS LOGIC) AS SqlExpressionPlan
        VAR pos := BindSelectFieldPosition(expression, aliases, OUT VAR rdd, logicalOnly)
        RETURN IIF(pos > 0, SqlExpressionPlan.ForField(rdd, (DWORD)pos), NULL)

    INTERNAL STATIC METHOD BindSelectFieldPosition(expression AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        rdd OUT IRdd, logicalOnly := FALSE AS LOGIC) AS INT
        VAR field := ResolveSelectField(expression, aliases, OUT rdd, TRUE)
        IF field == NULL .OR. (logicalOnly .AND. field:FieldType != DbFieldType.Logic)
            RETURN 0
        ENDIF
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.DirectFieldBindings)
        RETURN (INT)field:Ordinal
END CLASS

END NAMESPACE
