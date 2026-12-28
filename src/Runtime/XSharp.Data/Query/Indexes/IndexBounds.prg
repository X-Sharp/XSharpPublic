//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL CLASS SqlIndexFieldMetadata
    INTERNAL FieldName AS STRING
    INTERNAL FieldPosition AS INT
    INTERNAL FieldType AS STRING
    INTERNAL FieldLength AS INT
    INTERNAL Flags AS LONG
    INTERNAL NullableField AS LOGIC
    INTERNAL BinaryField AS LOGIC

    INTERNAL STATIC METHOD FromField(position AS INT, code AS STRING, width AS INT, flags AS LONG) AS SqlIndexFieldMetadata
        RETURN SqlIndexFieldMetadata{}{FieldPosition := position, FieldType := code, FieldLength := width, ;
            Flags := flags, NullableField := (flags & (LONG)DBFFieldFlags.Nullable) != 0, ;
            BinaryField := (flags & (LONG)DBFFieldFlags.Binary) != 0}
END CLASS

INTERNAL CLASS SqlRangeBounds
    INTERNAL TableName AS STRING
    INTERNAL FieldName AS STRING
    INTERNAL Target AS SqlOptimizableTarget
    INTERNAL OrderNumber AS LONG
    INTERNAL RangeField AS RddFieldInfo
    INTERNAL Compare AS Func<USUAL, OBJECT, INT>
    INTERNAL HasLower AS LOGIC
    INTERNAL LowerValue AS OBJECT
    INTERNAL LowerInclusive AS LOGIC
    INTERNAL HasUpper AS LOGIC
    INTERNAL UpperValue AS OBJECT
    INTERNAL UpperInclusive AS LOGIC

    INTERNAL METHOD ContainsKey(key AS USUAL) AS LOGIC
        IF SELF:Compare == NULL
            VAR value := (LONG)key
            RETURN (!SELF:HasLower .OR. IIF(SELF:LowerInclusive, value >= (LONG)SELF:LowerValue, value > (LONG)SELF:LowerValue)) .AND. ;
                (!SELF:HasUpper .OR. IIF(SELF:UpperInclusive, value <= (LONG)SELF:UpperValue, value < (LONG)SELF:UpperValue))
        ENDIF
        RETURN (!SELF:HasLower .OR. SELF:Compare(key, SELF:LowerValue) >= IIF(SELF:LowerInclusive, 0, 1)) .AND. ;
            (!SELF:HasUpper .OR. SELF:Compare(key, SELF:UpperValue) <= IIF(SELF:UpperInclusive, 0, -1))
END CLASS

END NAMESPACE
