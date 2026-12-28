//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlProjectionExpansion
    INTERNAL STATIC METHOD ExpandSelectWildcards(selectCtx AS FoxSelectContext, tableNames AS IList<STRING>, ;
        schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>, projectionRefresh := NULL AS LOGIC[]) AS List<SqlSelectProjection>
        VAR projections := List<SqlSelectProjection>{}
        // Expand wildcards in place so output ordering matches the SELECT list.
        FOR LOCAL itemIndex := 0 AS INT TO selectCtx:SelectList:Count - 1
            VAR selection := selectCtx:SelectList[itemIndex]
            IF selection IS SqlWildcardExpressionContext VAR wildcard
                LOCAL firstSource := 1 AS DWORD
                LOCAL lastSource := (DWORD)tableNames:Count AS DWORD
                IF !String.IsNullOrWhiteSpace(wildcard:Table)
                    IF !selectCtx:TableAliases:TryGetValue(wildcard:Table, OUT VAR wildcardSource)
                        THROW Error{"Invalid alias specification: " + wildcard:Table}
                    ENDIF
                    LOCAL foundSource := FALSE AS LOGIC
                    FOR LOCAL sourceIndex := 1 AS DWORD TO tableNames:Count
                        IF (tableNames[(INT)sourceIndex - 1]):Equals(wildcardSource, StringComparison.OrdinalIgnoreCase)
                            firstSource := sourceIndex
                            lastSource := sourceIndex
                            foundSource := TRUE
                            EXIT
                        ENDIF
                    NEXT
                    IF !foundSource
                        THROW Error{"Invalid alias specification: " + wildcard:Table}
                    ENDIF
                ENDIF
                FOR LOCAL sourceIndex := firstSource AS DWORD TO lastSource
                    LOCAL currentTable := tableNames[(INT)sourceIndex - 1] AS STRING
                    VAR sourceStruct := SqlCursorSchema.GetCachedTableStruct(currentTable, schemaCache)
                    VAR qualifier := SqlSourceBinding.SourceAlias(selectCtx, (INT)sourceIndex - 1)
                    FOR LOCAL fieldIndex := 1 AS DWORD TO sourceStruct:Length
                        LOCAL fieldInfo := sourceStruct[fieldIndex] AS SqlFieldDefinition
                        LOCAL fieldName := IIF(String.IsNullOrEmpty(fieldInfo:Alias), fieldInfo:Name, fieldInfo:Alias) AS STRING
                        LOCAL fieldExpression := SqlNameExpressionContext{} AS SqlNameExpressionContext
                        fieldExpression:Table := qualifier
                        fieldExpression:Name := fieldName
                        fieldExpression:Tokens := List<XToken>{}
                        projections:Add(SqlSelectProjection{fieldExpression, NULL, fieldInfo})
                    NEXT
                NEXT
            ELSE
                LOCAL projectionAlias := NULL AS STRING
                IF selectCtx:FieldSelectionList != NULL .AND. itemIndex < selectCtx:FieldSelectionList:Count
                    projectionAlias := selectCtx:FieldSelectionList[itemIndex]:Alias
                ENDIF
                projections:Add(SqlSelectProjection{selection, projectionAlias, NULL}{ ;
                    HasCorrelatedSubquery := projectionRefresh != NULL .AND. projectionRefresh[itemIndex + 1]})
            ENDIF
        NEXT
        RETURN projections
END CLASS

END NAMESPACE
