//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Parsers
USING XSharp.Data
USING XSharp.Data.Sql
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

PUBLIC PARTIAL CLASS QueryOptimizer
    PRIVATE STATIC METHOD TryPrepareSeekValue(meta AS SqlIndexFieldMetadata, rawValue AS OBJECT, ;
        op AS XTokenType, tagOrder AS LONG, allowLogic AS LOGIC, ;
        normalizedKey OUT OBJECT, effectiveInclusive REF LOGIC, typedSeek := FALSE AS LOGIC) AS SqlSeekValueStatus
        normalizedKey := NULL
        IF meta == NULL .OR. rawValue == NULL
            RETURN SqlSeekValueStatus.Unsupported
        ENDIF

        SWITCH meta:FieldType
        CASE "L"
            IF !allowLogic .OR. !(rawValue IS LOGIC) .OR. (op != XTokenType.EQ .AND. op != XTokenType.EEQ)
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            normalizedKey := rawValue
            RETURN SqlSeekValueStatus.Valid

        CASE "I"
            // Both nullable and non-nullable 4-byte integer tags encode a 4-byte integer.
            // Reject fractional/non-LONG values so Convert.ToInt32 rounding never shifts boundaries.
            IF meta:FieldLength != 4 .OR. !(rawValue IS LONG)
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            normalizedKey := rawValue
            RETURN SqlSeekValueStatus.Valid

        CASE "N"
        CASE "B"
        CASE "F"
            RETURN PrepareNumericKey(meta, rawValue, typedSeek, OUT normalizedKey)
        CASE "D"
            RETURN PrepareDateKey(rawValue, op, OUT normalizedKey, REF effectiveInclusive)
        CASE "C"
            RETURN PrepareCharacterKey(meta, rawValue, op, tagOrder, OUT normalizedKey, REF effectiveInclusive)
        OTHERWISE
            // Leave T (DateTime drops time in CdxTag._ToString), Y, L, V, M to the SQL evaluator.
            RETURN SqlSeekValueStatus.Unsupported
        END SWITCH

    PRIVATE STATIC METHOD PrepareNumericKey(meta AS SqlIndexFieldMetadata, rawValue AS OBJECT, ;
        typedSeek AS LOGIC, normalizedKey OUT OBJECT) AS SqlSeekValueStatus
        normalizedKey := NULL
        IF RuntimeState.FloatDelta != 0 .OR. !IsNumericSeekObject(rawValue)
            RETURN SqlSeekValueStatus.Unsupported
        ENDIF
        // CDX distinguishes the two IEEE zero encodings (+0.0 / -0.0).
        IF typedSeek
            // NTX formats the bound into a fixed-width decimal string.
            // Rounding or overflow can position a range on the wrong side.
            IF !(rawValue IS LONG VAR n) .OR. Math.Abs((INT64)n) >= Math.Pow(10.0, meta:FieldLength - IIF(n < 0, 1, 0))
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
        ENDIF
        VAR number := Convert.ToDouble(rawValue)
        IF number == 0 .OR. (meta:FieldPosition == 0 .AND. !IsExactNumber(number))
            RETURN SqlSeekValueStatus.Unsupported
        ENDIF
        normalizedKey := rawValue
        RETURN SqlSeekValueStatus.Valid

    PRIVATE STATIC METHOD PrepareDateKey(rawValue AS OBJECT, op AS XTokenType, ;
        normalizedKey OUT OBJECT, effectiveInclusive REF LOGIC) AS SqlSeekValueStatus
        normalizedKey := NULL
        IF rawValue IS IDate VAR dateVal
            IF dateVal:IsEmpty
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            normalizedKey := rawValue
            RETURN SqlSeekValueStatus.Valid
        ELSEIF rawValue IS DateTime VAR dtVal
            VAR day := dtVal:Date
            IF day == DateTime.MinValue
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            IF dtVal != day
                // A stored Date represents midnight. A time later that day
                // moves the lower boundary past it and includes it in the upper boundary.
                IF op == XTokenType.EQ .OR. op == XTokenType.EEQ
                    RETURN SqlSeekValueStatus.Impossible
                ENDIF
                effectiveInclusive := op == XTokenType.LT .OR. op == XTokenType.LTE
            ENDIF
            normalizedKey := day
            RETURN SqlSeekValueStatus.Valid
        ENDIF
        RETURN SqlSeekValueStatus.Unsupported

    PRIVATE STATIC METHOD PrepareCharacterKey(meta AS SqlIndexFieldMetadata, rawValue AS OBJECT, op AS XTokenType, ;
        tagOrder AS LONG, normalizedKey OUT OBJECT, effectiveInclusive REF LOGIC) AS SqlSeekValueStatus
        normalizedKey := NULL
        IF meta:NullableField .OR. meta:BinaryField .OR. ;
           !SqlIndexHelper.IsMachineTagCollation(tagOrder) .OR. ;
           !(rawValue IS STRING VAR text) .OR. !IsPrintableAscii(text)
            RETURN SqlSeekValueStatus.Unsupported
        ENDIF
        LOCAL ansiOn := op == XTokenType.EEQ .OR. RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) AS LOGIC
        IF op == XTokenType.EQ .OR. op == XTokenType.EEQ
            RETURN PrepareCharacterEquality(text, meta:FieldLength, ansiOn, OUT normalizedKey)
        ENDIF
        // Range operators (<, <=, >, >=) on fixed-width C columns.
        IF text:Length > meta:FieldLength
            RETURN SqlSeekValueStatus.Unsupported
        ENDIF
        IF ansiOn
            normalizedKey := text:PadRight(meta:FieldLength, c' ')
            RETURN SqlSeekValueStatus.Valid
        ENDIF
        // Under SET ANSI OFF, widen to sound full-width bounds; ThreeValueWhere rechecks exact boundaries.
        IF op == XTokenType.GT .OR. op == XTokenType.GTE
            normalizedKey := text:PadRight(meta:FieldLength, c'\0')
            effectiveInclusive := TRUE
            RETURN SqlSeekValueStatus.Valid
        ELSEIF op == XTokenType.LTE .AND. text:Length < meta:FieldLength
            // The entire equal prefix belongs to the range, including later suffixes.
            IF text:Length == 0
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            normalizedKey := SqlIndexHelper.BuildNextAsciiPrefix(text):PadRight(meta:FieldLength, c'\0')
            effectiveInclusive := FALSE
            RETURN SqlSeekValueStatus.Valid
        ELSEIF op == XTokenType.LT .OR. op == XTokenType.LTE
            normalizedKey := text:PadRight(meta:FieldLength, c' ')
            effectiveInclusive := TRUE
            RETURN SqlSeekValueStatus.Valid
        ENDIF
        RETURN SqlSeekValueStatus.Unsupported

    INTERNAL STATIC METHOD PrepareCharacterEquality(text AS STRING, width AS INT, pad AS LOGIC, ;
        normalizedKey OUT OBJECT) AS SqlSeekValueStatus
        normalizedKey := NULL
        IF pad
            IF text:Length < width
                normalizedKey := text:PadRight(width, c' ')
                RETURN SqlSeekValueStatus.Valid
            ELSEIF text:Length > width
                FOR LOCAL i := width AS INT TO text:Length - 1
                    IF text[i] != c' '
                        RETURN SqlSeekValueStatus.Impossible
                    ENDIF
                NEXT
                normalizedKey := text:Substring(0, width)
                RETURN SqlSeekValueStatus.Valid
            ENDIF
            normalizedKey := text
            RETURN SqlSeekValueStatus.Valid
        ELSE
            // An empty prefix cannot narrow a seek.
            IF text:Length == 0
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            IF text:Length > width
                normalizedKey := text:Substring(0, width)
            ELSE
                normalizedKey := text
            ENDIF
            RETURN SqlSeekValueStatus.Valid
        ENDIF

    INTERNAL STATIC METHOD TryPrepareEqualitySeekForField(oRdd AS IRdd, fieldPos AS INT, rawValue AS OBJECT, ;
        orderNumber AS LONG, exactEquality AS LOGIC, normalizedKey OUT OBJECT) AS SqlSeekValueStatus
        normalizedKey := NULL
        IF oRdd == NULL .OR. fieldPos <= 0
            RETURN SqlSeekValueStatus.Unsupported
        ENDIF
        VAR typedSeek := !SqlIndexHelper.SupportsBinaryKeyOptimization(oRdd)
        IF typedSeek
            IF orderNumber <= 0 .OR. !SqlRddDrivers.Capabilities(oRdd):HasFlag(SqlRddCapabilities.TypedSeek)
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            IF rawValue IS IFloat VAR number .AND. Math.Abs(number:Value) < Int32.MaxValue .AND. number:Value == Math.Truncate(number:Value)
                rawValue := (INT)number:Value
            ENDIF
        ENDIF
        VAR fieldInfo := oRdd:GetField(fieldPos)
        IF fieldInfo == NULL
            RETURN SqlSeekValueStatus.Unsupported
        ENDIF
        VAR code := IIF(String.IsNullOrEmpty(fieldInfo:FieldTypeStr), "", fieldInfo:FieldTypeStr:Substring(0, 1):ToUpperInvariant())
        VAR meta := SqlIndexFieldMetadata.FromField(fieldPos, code, fieldInfo:Length, (LONG)fieldInfo:Flags)
        LOCAL unusedInclusive := FALSE AS LOGIC
        RETURN TryPrepareSeekValue(meta, rawValue, IIF(exactEquality, XTokenType.EEQ, XTokenType.EQ), ;
            orderNumber, FALSE, OUT normalizedKey, REF unusedInclusive, typedSeek)

END CLASS

END NAMESPACE
