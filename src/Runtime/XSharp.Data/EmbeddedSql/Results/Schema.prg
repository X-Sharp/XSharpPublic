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

INTERNAL STATIC CLASS SqlCursorSchema
    INTERNAL STATIC METHOD CopyFieldNames(source AS IRdd, target AS IRdd) AS VOID
        IF source:FieldCount != target:FieldCount
            THROW ArgumentException{"Cursor field counts do not match.", NAMEOF(target)}
        ENDIF
        VAR names := List<STRING>{source:FieldCount}
        LOCAL needsMapping := FALSE AS LOGIC
        FOR LOCAL index := 1 AS INT TO source:FieldCount
            VAR name := source:FieldName(index)
            VAR targetField := target:GetField(index)
            names:Add(name)
            needsMapping := needsMapping .OR. !String.Equals(name, targetField:Name, StringComparison.OrdinalIgnoreCase)
            needsMapping := needsMapping .OR. (!String.IsNullOrEmpty(targetField:Alias) .AND. !String.Equals(name, targetField:Alias, StringComparison.OrdinalIgnoreCase))
        NEXT
        IF needsMapping
            ApplyCursorFieldAliases(target, names)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ApplyFieldNames(rdd AS IRdd, fields AS IEnumerable<SqlFieldDefinition>) AS VOID
        VAR names := List<STRING>{rdd:FieldCount}
        LOCAL needsMapping := FALSE AS LOGIC
        FOREACH VAR field IN fields
            VAR name := IIF(String.IsNullOrEmpty(field:Alias), field:Name, field:Alias)
            needsMapping := needsMapping .OR. !String.Equals(name, field:Name, StringComparison.OrdinalIgnoreCase)
            names:Add(name)
        NEXT
        IF names:Count != rdd:FieldCount
            THROW ArgumentException{"Field alias count does not match the schema.", NAMEOF(fields)}
        ENDIF
        FOR LOCAL index := 1 AS INT TO names:Count
            VAR rddField := rdd:GetField(index)
            needsMapping := needsMapping .OR. !String.Equals(names[index - 1], rddField:Name, StringComparison.OrdinalIgnoreCase)
            needsMapping := needsMapping .OR. (!String.IsNullOrEmpty(rddField:Alias) .AND. !String.Equals(names[index - 1], rddField:Alias, StringComparison.OrdinalIgnoreCase))
        NEXT
        IF needsMapping
            ApplyCursorFieldAliases(rdd, names)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD ApplyCursorFieldAliases(rdd AS IRdd, names AS IList<STRING>) AS VOID
        IF names == NULL
            THROW ArgumentNullException{NAMEOF(names)}
        ENDIF
        IF names:Count != rdd:FieldCount
            THROW ArgumentException{"Field alias count does not match the schema.", NAMEOF(names)}
        ENDIF
        VAR fieldNames := Dictionary<STRING, INT>{rdd:FieldCount * 2, StringComparer.OrdinalIgnoreCase}
        FOR LOCAL index := 1 AS INT TO rdd:FieldCount
            VAR field := rdd:GetField(index)
            VAR physicalName := field:Name:Trim()
            VAR aliasName := names[index - 1]?.Trim()
            IF String.IsNullOrEmpty(aliasName)
                aliasName := physicalName
            ENDIF
            AddCursorFieldName(fieldNames, physicalName, index)
            AddCursorFieldName(fieldNames, aliasName, index)
        NEXT

        // Clear old aliases first so replacing aliases across fields cannot collide with stale names.
        FOR LOCAL index := 1 AS INT TO rdd:FieldCount
            VAR field := rdd:GetField(index)
            IF !String.IsNullOrEmpty(field:Alias) .AND. !String.Equals(field:Alias:Trim(), field:Name:Trim(), StringComparison.OrdinalIgnoreCase)
                rdd:FieldInfo(index, DbFieldInfo.DBS_ALIAS, String.Empty)
            ENDIF
        NEXT
        FOR LOCAL index := 1 AS INT TO rdd:FieldCount
            VAR field := rdd:GetField(index)
            VAR aliasName := names[index - 1]?.Trim()
            IF !String.IsNullOrEmpty(aliasName) .AND. !String.Equals(aliasName, field:Name:Trim(), StringComparison.OrdinalIgnoreCase)
                rdd:FieldInfo(index, DbFieldInfo.DBS_ALIAS, aliasName)
            ENDIF
        NEXT
        RETURN

    PRIVATE STATIC METHOD AddCursorFieldName(names AS Dictionary<STRING, INT>, name AS STRING, position AS INT) AS VOID
        IF String.IsNullOrEmpty(name)
            RETURN
        ENDIF
        IF names:TryGetValue(name, OUT VAR existingPosition)
            IF existingPosition != position
                THROW ArgumentException{"Duplicate cursor field name: " + name, NAMEOF(name)}
            ENDIF
        ELSE
            names:Add(name, position)
        ENDIF
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD ReadLegacySchema(schema AS ARRAY) AS SqlFieldDefinition[]
        VAR fields := SqlFieldDefinition[]{ALen(schema)}
        FOR LOCAL position := 1 AS INT TO fields:Length
            fields[position] := SqlFieldDefinition.FromLegacy(schema[position])
        NEXT
        RETURN fields

    STATIC METHOD AppendSelectResult(resultTable AS STRING, fieldList AS ARRAY, sourceValues AS USUAL[]) AS VOID
        VAR resultRdd := SqlWorkarea.GetRddRequired(resultTable, "SELECT result cursor")
        SqlCursor.AppendResult(resultRdd, ReadLegacySchema(fieldList), sourceValues)
        RETURN
END CLASS

END NAMESPACE
