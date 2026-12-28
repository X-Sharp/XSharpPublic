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

    INTERNAL STATIC METHOD FieldTypeCode(fieldInfo AS SqlFieldDefinition) AS STRING
        RETURN IIF(fieldInfo != NULL, fieldInfo:TypeCode, "")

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
END CLASS

END NAMESPACE
