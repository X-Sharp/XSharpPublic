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

INTERNAL SEALED CLASS SqlFieldDefinition
    INTERNAL INITONLY Name AS STRING
    INTERNAL INITONLY Descriptor AS STRING
    INTERNAL INITONLY Width AS INT
    INTERNAL INITONLY Decimals AS INT
    INTERNAL INITONLY Alias AS STRING
    INTERNAL INITONLY Flags AS DBFFieldFlags
    INTERNAL PROPERTY TypeCode AS STRING GET IIF(String.IsNullOrEmpty(SELF:Descriptor), "", SELF:Descriptor:Substring(0, 1):ToUpperInvariant())
    INTERNAL INITONLY FieldType AS DbFieldType

    INTERNAL CONSTRUCTOR(name AS STRING, descriptor AS STRING, width AS INT, decimals AS INT, alias AS STRING, flags AS LONG)
        SELF:Name := name
        SELF:Descriptor := descriptor
        SELF:FieldType := IIF(String.IsNullOrEmpty(descriptor), DbFieldType.Unknown, (DbFieldType)(BYTE)Char.ToUpperInvariant(descriptor[0]))
        SELF:Width := width
        SELF:Decimals := decimals
        SELF:Alias := alias
        SELF:Flags := (DBFFieldFlags)flags
        RETURN

    INTERNAL STATIC METHOD ValidSize(column AS RddFieldInfo) AS LOGIC
        VAR width := column:Length
        VAR decimals := column:Decimals
        IF width < 0 .OR. decimals < 0 .OR. decimals > 18
            RETURN FALSE
        ENDIF
        SWITCH column:FieldType
        CASE DbFieldType.Character
        CASE DbFieldType.VarChar
        CASE DbFieldType.VarBinary
            RETURN width >= 1 .AND. width <= 254 .AND. decimals == 0
        CASE DbFieldType.Number
        CASE DbFieldType.Float
            RETURN width >= 1 .AND. width <= 20 .AND. (decimals == 0 .OR. decimals + 2 <= width)
        END SWITCH
        RETURN TRUE

    INTERNAL STATIC METHOD FromLegacy(field AS ARRAY) AS SqlFieldDefinition
        IF field == NULL
            RETURN NULL
        ENDIF
        RETURN SqlFieldDefinition{(STRING)field[1], (STRING)field[2], (INT)field[3], (INT)field[4], ;
            IIF(field:Length >= 5, (STRING)field[5], (STRING)field[1]), ;
            IIF(field:Length >= 6, (LONG)field[6], 0)}

    INTERNAL METHOD ToLegacy() AS ARRAY
        RETURN {SELF:Name, SELF:Descriptor, SELF:Width, SELF:Decimals, SELF:Alias, (LONG)SELF:Flags}

    INTERNAL STATIC METHOD ToRddFields(fields AS IEnumerable<SqlFieldDefinition>) AS RddFieldInfo[]
        VAR list := List<RddFieldInfo>{}
        LOCAL nullableCount := 0 AS INT
        LOCAL hasNullFlags := FALSE AS LOGIC
        FOREACH VAR field IN fields
            VAR rddField := RddFieldInfo{field:Name, field:Descriptor, field:Width, field:Decimals}
            rddField:Flags := field:Flags
            IF !String.IsNullOrEmpty(field:Alias)
                rddField:Alias := field:Alias
            ENDIF
            IF rddField:IsNullable .OR. rddField:NeedsNullColumn
                nullableCount++
            ENDIF
            IF rddField:FieldType == DbFieldType.NullFlags
                hasNullFlags := TRUE
            ENDIF
            list:Add(rddField)
        NEXT
        IF nullableCount > 0 .AND. !hasNullFlags
            list:Add(RddFieldInfo{"_NullFlags", "0", (nullableCount + 7) / 8, 0})
        ENDIF
        RETURN list:ToArray()

    INTERNAL STATIC METHOD CaptureFieldSnapshot(rdd AS IRdd) AS RddFieldInfo[]
        IF rdd == NULL
            RETURN NULL
        ENDIF
        LOCAL count := rdd:FieldCount AS INT
        VAR fields := RddFieldInfo[]{count}
        FOR LOCAL index := 1 AS INT TO count
            fields[index] := rdd:GetField(index)
        NEXT
        RETURN fields

    INTERNAL STATIC METHOD ApplyRestoredFieldMetadata(targetRdd AS IRdd, oldFields AS RddFieldInfo[], ;
        wasTemporary AS LOGIC, addedColumnName := NULL AS STRING, addedColumnCaption := NULL AS STRING, ;
        addedColumnProperties := NULL AS DatabasePropertyCollection, ;
        alteredColumnName := NULL AS STRING, alteredColumnCaption := NULL AS STRING, ;
        alteredColumnProperties := NULL AS DatabasePropertyCollection) AS VOID
        IF targetRdd == NULL
            RETURN
        ENDIF
        FOR LOCAL pos := 1 AS INT TO targetRdd:FieldCount
            VAR field := targetRdd:GetField(pos)
            IF field == NULL
                LOOP
            ENDIF
            LOCAL oldField := NULL AS RddFieldInfo
            IF oldFields != NULL
                FOREACH VAR candidate IN oldFields
                    IF candidate != NULL .AND. String.Equals(candidate:Name, field:Name, StringComparison.OrdinalIgnoreCase)
                        oldField := candidate
                        EXIT
                    ENDIF
                NEXT
            ENDIF
            IF oldField != NULL
                field:Caption := oldField:Caption
                IF wasTemporary .AND. oldField:HasProperties
                    field:Properties := oldField:Properties
                ENDIF
            ENDIF
            IF !String.IsNullOrEmpty(addedColumnName) .AND. ;
               String.Equals(field:Name, addedColumnName, StringComparison.OrdinalIgnoreCase)
                IF !String.IsNullOrEmpty(addedColumnCaption)
                    field:Caption := addedColumnCaption
                ENDIF
                IF wasTemporary .AND. addedColumnProperties != NULL
                    field:Properties := addedColumnProperties
                ENDIF
            ELSEIF !String.IsNullOrEmpty(alteredColumnName) .AND. ;
                   String.Equals(field:Name, alteredColumnName, StringComparison.OrdinalIgnoreCase)
                IF !String.IsNullOrEmpty(alteredColumnCaption)
                    field:Caption := alteredColumnCaption
                ENDIF
                IF wasTemporary .AND. alteredColumnProperties != NULL
                    field:Properties := alteredColumnProperties
                ENDIF
            ENDIF
        NEXT
        RETURN
END CLASS

INTERNAL STATIC CLASS SqlCursorSchema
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
    INTERNAL STATIC METHOD GetCachedTableStruct(tableName AS STRING, ;
        schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition[]
        IF !schemaCache:TryGetValue(tableName, OUT VAR structure)
            structure := SqlCursorSchema.Read(SqlWorkarea.GetRddRequired(tableName, "schema inspection"))
            schemaCache[tableName] := structure
        ENDIF
        RETURN structure

    INTERNAL STATIC METHOD GetTableStructField(tableName AS STRING, fieldPosition AS LONG, ;
        schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition
        IF schemaCache == NULL
            VAR rdd := SqlWorkarea.TryGetRdd(tableName)
            RETURN IIF(rdd != NULL, SqlCursorSchema.ReadField(rdd, fieldPosition), NULL)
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
        fields[fieldPosition] ??= SqlCursorSchema.ReadField(SqlWorkarea.GetRddRequired(tableName, "schema inspection"), fieldPosition)
        RETURN fields[fieldPosition]
    INTERNAL STATIC METHOD FieldTypeCode(fieldInfo AS SqlFieldDefinition) AS STRING
        RETURN IIF(fieldInfo != NULL, fieldInfo:TypeCode, "")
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

    INTERNAL STATIC METHOD TryWidenFieldDefinitions(firstField AS SqlFieldDefinition, secondField AS SqlFieldDefinition, ;
        merged OUT SqlFieldDefinition) AS LOGIC
        merged := NULL
        IF firstField == NULL .OR. secondField == NULL
            RETURN FALSE
        ENDIF
        LOCAL firstCode := SqlCursorSchema.FieldTypeCode(firstField) AS STRING
        LOCAL secondCode := SqlCursorSchema.FieldTypeCode(secondField) AS STRING
        IF String.IsNullOrEmpty(firstCode) .OR. String.IsNullOrEmpty(secondCode)
            RETURN FALSE
        ENDIF

        LOCAL firstFlags := (LONG)firstField:Flags AS LONG
        LOCAL secondFlags := (LONG)secondField:Flags AS LONG
        LOCAL mergedFlags := firstFlags | (secondFlags & (LONG)DBFFieldFlags.Nullable) AS LONG

        LOCAL firstText := firstCode == "C" .OR. firstCode == "V" .OR. firstCode == "M" AS LOGIC
        LOCAL secondText := secondCode == "C" .OR. secondCode == "V" .OR. secondCode == "M" AS LOGIC
        IF firstText .AND. secondText
            IF firstCode == "M" .OR. secondCode == "M"
                merged := SqlFieldDefinition{firstField:Name, "M", 4, 0, firstField:Name, mergedFlags}
                RETURN TRUE
            ENDIF
            LOCAL maxWidth := Math.Max((INT)firstField:Width, (INT)secondField:Width) AS INT
            VAR fox := RuntimeState.Dialect == XSharpDialect.FoxPro
            IF !fox .AND. maxWidth > 254
                merged := SqlFieldDefinition{firstField:Name, "M", 4, 0, firstField:Name, mergedFlags}
            ELSE
                LOCAL textType := IIF(firstCode == "V" .OR. secondCode == "V", "V", "C") AS STRING
                merged := SqlFieldDefinition{firstField:Name, textType, IIF(fox, maxWidth, Math.Max(1, maxWidth)), 0, firstField:Name, mergedFlags}
            ENDIF
            RETURN TRUE
        ENDIF

        LOCAL firstNumeric := SqlKeySemantics.IsNumeric(firstCode) AS LOGIC
        LOCAL secondNumeric := SqlKeySemantics.IsNumeric(secondCode) AS LOGIC
        IF firstNumeric .AND. secondNumeric
            IF firstCode == "I" .AND. secondCode == "I"
                merged := SqlFieldDefinition{firstField:Name, "I", 4, 0, firstField:Name, mergedFlags}
                RETURN TRUE
            ENDIF
            IF firstCode == "Y" .AND. secondCode == "Y"
                merged := SqlFieldDefinition{firstField:Name, "Y", 8, 4, firstField:Name, mergedFlags}
                RETURN TRUE
            ENDIF
            IF (firstCode == "B" .AND. (secondCode == "I" .OR. secondCode == "B")) .OR. ;
               (firstCode == "I" .AND. secondCode == "B")
                merged := SqlFieldDefinition{firstField:Name, "B", 8, Math.Max(firstField:Decimals, secondField:Decimals), firstField:Name, mergedFlags}
                RETURN TRUE
            ENDIF
            LOCAL w1 := IIF(firstCode == "I", 11, IIF(firstCode == "Y", 16, (INT)firstField:Width)) AS INT
            LOCAL d1 := IIF(firstCode == "I", 0, IIF(firstCode == "Y", 4, (INT)firstField:Decimals)) AS INT
            LOCAL w2 := IIF(secondCode == "I", 11, IIF(secondCode == "Y", 16, (INT)secondField:Width)) AS INT
            LOCAL d2 := IIF(secondCode == "I", 0, IIF(secondCode == "Y", 4, (INT)secondField:Decimals)) AS INT
            LOCAL int1 := w1 - IIF(d1 > 0, d1 + 1, 0) AS INT
            LOCAL int2 := w2 - IIF(d2 > 0, d2 + 1, 0) AS INT
            LOCAL mergedDec := Math.Max(d1, d2) AS INT
            LOCAL mergedInt := Math.Max(int1, int2) AS INT
            LOCAL mergedWidth := Math.Min(20, mergedInt + IIF(mergedDec > 0, mergedDec + 1, 0)) AS INT
            mergedWidth := Math.Max(mergedWidth, mergedDec + IIF(mergedDec > 0, 2, 1))
            merged := SqlFieldDefinition{firstField:Name, "N", mergedWidth, mergedDec, firstField:Name, mergedFlags}
            RETURN TRUE
        ENDIF

        IF (firstCode == "D" .OR. firstCode == "T") .AND. (secondCode == "D" .OR. secondCode == "T")
            LOCAL temporalType := IIF(firstCode == "T" .OR. secondCode == "T", "T", "D") AS STRING
            merged := SqlFieldDefinition{firstField:Name, temporalType, 8, 0, firstField:Name, mergedFlags}
            RETURN TRUE
        ENDIF

        IF (firstCode == "Q" .OR. firstCode == "W") .AND. (secondCode == "Q" .OR. secondCode == "W")
            IF firstCode == "W" .OR. secondCode == "W"
                merged := SqlFieldDefinition{firstField:Name, "W", 4, 0, firstField:Name, mergedFlags}
            ELSE
                LOCAL maxBin := Math.Max((INT)firstField:Width, (INT)secondField:Width) AS INT
                IF maxBin > 254
                    merged := SqlFieldDefinition{firstField:Name, "W", 4, 0, firstField:Name, mergedFlags}
                ELSE
                    merged := SqlFieldDefinition{firstField:Name, "Q", Math.Max(1, maxBin), 0, firstField:Name, mergedFlags}
                ENDIF
            ENDIF
            RETURN TRUE
        ENDIF

        IF firstCode == secondCode
            merged := SqlFieldDefinition{firstField:Name, firstCode, firstField:Width, firstField:Decimals, firstField:Name, mergedFlags}
            RETURN TRUE
        ENDIF
        RETURN FALSE

END CLASS

END NAMESPACE
