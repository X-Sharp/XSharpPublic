//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlFieldInference
    PRIVATE STATIC METHOD NameField(nameExpression AS SqlNameExpressionContext, inference AS SqlFunctionInference) AS SqlFieldDefinition
        IF inference:DerivedTables != NULL .AND. !String.IsNullOrEmpty(nameExpression:Table) .AND. ;
           inference:DerivedTables:TryGetValue(nameExpression:Table, OUT VAR derivedQuery)
            // During parent SELECT execution the materialized derived
            // source is open and carries the authoritative expanded schema.
            LOCAL derivedSource := SqlFieldBinding.ResolveSourceTable(nameExpression:Table, inference:Aliases) AS STRING
            VAR derivedRdd := SqlWorkarea.TryGetRdd(derivedSource)
            IF derivedRdd != NULL
                VAR derivedFieldPosition := derivedRdd:FieldIndex(nameExpression:Name)
                IF derivedFieldPosition > 0
                    RETURN SqlSchemaReader.GetTableStructField(derivedSource, derivedFieldPosition, inference:SchemaCache)
                ENDIF
            ENDIF
            RETURN InferDerivedTableFieldDefinition(derivedQuery, nameExpression:Name, inference:SubqueryResults, inference:SchemaCache)
        ENDIF
        IF nameExpression:IsMemoryVariable(inference:Aliases)
            IF XSharp.MemVar.TryGet(nameExpression:Name, OUT VAR memVal)
                RETURN InferFieldDefinitionFromRuntimeValue(memVal)
            ENDIF
            RETURN NULL
        ENDIF
        VAR sourceRdd := SqlFieldBinding.ResolveFieldSource(nameExpression, inference:Aliases, OUT VAR sourceTable)
        IF sourceRdd != NULL
            VAR fieldPosition := sourceRdd:FieldIndex(nameExpression:Name)
            IF fieldPosition > 0
                RETURN SqlSchemaReader.GetTableStructField(sourceTable, fieldPosition, inference:SchemaCache)
            ENDIF
        ELSEIF String.IsNullOrEmpty(nameExpression:Table) .AND. ;
               nameExpression:TryResolveVariableOrConstant(OUT VAR value, OUT VAR _)
            RETURN InferFieldDefinitionFromRuntimeValue(value)
        ENDIF
        RETURN NULL

    INTERNAL STATIC METHOD InferDerivedTableFieldDefinition(query AS FoxSelectContext, fieldName AS STRING, ;
        subqueryResults := NULL AS SqlSubqueryResultStore, ;
        schemaCache := NULL AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition
        IF query == NULL .OR. query:SelectList == NULL .OR. query:SelectList:Count == 0
            RETURN NULL
        ENDIF
        FOREACH VAR projection IN query:SelectList
            IF projection IS SqlWildcardExpressionContext
                // The actual derived cursor has the expanded schema. Without
                // that source context, a wildcard cannot be inferred here.
                RETURN NULL
            ENDIF
        NEXT
        LOCAL projectionAliases := List<STRING>{} AS List<STRING>
        FOR LOCAL i := 0 AS INT TO query:SelectList:Count - 1
            IF query:FieldSelectionList != NULL .AND. i < query:FieldSelectionList:Count .AND. ;
               !String.IsNullOrWhiteSpace(query:FieldSelectionList[i]:Alias)
                projectionAliases:Add(query:FieldSelectionList[i]:Alias)
            ELSE
                projectionAliases:Add(NULL)
            ENDIF
        NEXT
        VAR outputNames := SqlProjectionNames.ResolveSelectProjectionNames(query:SelectList, projectionAliases, 0)
        FOR LOCAL i := 0 AS INT TO query:SelectList:Count - 1
            VAR outputName := outputNames[i]
            IF outputName:Equals(fieldName, StringComparison.OrdinalIgnoreCase)
                RETURN InferScalarProjectionFieldDefinition(query:SelectList[i], ;
                    query:TableAliases, query:DerivedTables, subqueryResults, schemaCache)
            ENDIF
        NEXT
        RETURN NULL
END CLASS

END NAMESPACE
