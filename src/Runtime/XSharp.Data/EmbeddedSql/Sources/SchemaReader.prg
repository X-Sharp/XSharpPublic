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

INTERNAL STATIC CLASS SqlSchemaReader
    INTERNAL STATIC METHOD ReadField(rdd AS IRdd, position AS INT) AS SqlFieldDefinition
        VAR field := rdd:GetField(position)
        IF field != NULL
            RETURN SqlFieldDefinition{field:Name, field:FieldTypeStr, field:Length, field:Decimals, ;
                field:Alias ?? field:Name, (LONG)field:Flags}
        ENDIF
        VAR scope := SqlWorkAreaScope.Capture()
        TRY
            SqlWorkarea.SelectAreaFast(rdd:Area)
            RETURN SqlFieldDefinition.FromLegacy(DbStruct()[position])
        FINALLY
            scope:Restore()
        END TRY

    INTERNAL STATIC METHOD Read(rdd AS IRdd) AS SqlFieldDefinition[]
        VAR fields := SqlFieldDefinition[]{rdd:FieldCount}
        FOR LOCAL position := 1 AS INT TO fields:Length
            fields[position] := ReadField(rdd, position)
        NEXT
        RETURN fields

    INTERNAL STATIC METHOD GetCachedTableStruct(tableName AS STRING, ;
        schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition[]
        IF !schemaCache:TryGetValue(tableName, OUT VAR structure)
            structure := Read(SqlWorkarea.GetRddRequired(tableName, "schema inspection"))
            schemaCache[tableName] := structure
        ENDIF
        RETURN structure

    INTERNAL STATIC METHOD GetTableStructField(tableName AS STRING, fieldPosition AS LONG, ;
        schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition
        IF schemaCache == NULL
            VAR rdd := SqlWorkarea.TryGetRdd(tableName)
            RETURN IIF(rdd != NULL, ReadField(rdd, fieldPosition), NULL)
        ENDIF
        // Wildcards populate the whole schema before individual fields are requested.
        IF !schemaCache:TryGetValue(tableName, OUT VAR fields)
            VAR rdd := SqlWorkarea.GetRddRequired(tableName, "schema inspection")
            IF !SqlSourceStability.HasStableFields(rdd) .OR. !SqlSourceStability.IsStableRowSource(rdd, FALSE)
                RETURN GetCachedTableStruct(tableName, schemaCache)[fieldPosition]
            ENDIF
            fields := SqlFieldDefinition[]{rdd:FieldCount}
            schemaCache[tableName] := fields
        ENDIF
        fields[fieldPosition] ??= ReadField(SqlWorkarea.GetRddRequired(tableName, "schema inspection"), fieldPosition)
        RETURN fields[fieldPosition]
END CLASS

END NAMESPACE
