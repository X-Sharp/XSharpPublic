//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING System.Globalization
USING System.Text.RegularExpressions

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    STATIC METHOD ConvertForField(fieldInfo AS RddFieldInfo, newVal AS USUAL) AS USUAL
        RETURN SqlFieldConversion.ConvertForField(fieldInfo, newVal)

    STATIC METHOD Convert(currentVal AS USUAL, newVal AS USUAL) AS USUAL
        RETURN SqlFieldConversion.Convert(currentVal, newVal)
END CLASS

INTERNAL STATIC CLASS SqlFieldConversion
    STATIC METHOD ConvertForField(fieldInfo AS RddFieldInfo, newVal AS USUAL) AS USUAL
        IF fieldInfo == NULL
            RETURN newVal
        ENDIF
        LOCAL isNullable := ((LONG)fieldInfo:Flags & (LONG)DBFFieldFlags.Nullable) != 0 AS LOGIC
        RETURN ConvertToFieldType(fieldInfo:FieldType, isNullable, newVal)

    STATIC METHOD Convert(currentVal AS USUAL, newVal AS USUAL) AS USUAL
        IF IsNil(newVal) .OR. newVal:IsNull
            RETURN SqlValue.NullValue
        ENDIF
        IF IsNil(currentVal) .OR. currentVal:IsNull .OR. UsualType(currentVal) == UsualType(newVal)
            RETURN newVal
        ENDIF
        LOCAL targetType := DbFieldType.Unknown AS DbFieldType
        SWITCH UsualType(currentVal)
        CASE __UsualType.Long
        CASE __UsualType.Int64
            targetType := DbFieldType.Integer
        CASE __UsualType.Float
        CASE __UsualType.Decimal
            targetType := DbFieldType.Double
        CASE __UsualType.Currency
            targetType := DbFieldType.Currency
        CASE __UsualType.Logic
            targetType := DbFieldType.Logic
        CASE __UsualType.Date
            targetType := DbFieldType.Date
        CASE __UsualType.DateTime
            targetType := DbFieldType.DateTime
        CASE __UsualType.String
        CASE __UsualType.Memo
            targetType := DbFieldType.Character
        CASE __UsualType.Binary
            targetType := DbFieldType.Blob
        OTHERWISE
            RETURN newVal
        END SWITCH
        RETURN ConvertToFieldType(targetType, FALSE, newVal)

    PRIVATE STATIC METHOD ConvertToFieldType(targetType AS DbFieldType, isNullable AS LOGIC, newVal AS USUAL) AS USUAL
        IF IsNil(newVal) .OR. newVal:IsNull
            IF isNullable
                RETURN SqlValue.NullValue
            ENDIF
            SWITCH targetType
            CASE DbFieldType.Integer
                RETURN 0
            CASE DbFieldType.Number
            CASE DbFieldType.Float
            CASE DbFieldType.Double
                RETURN 0.0
            CASE DbFieldType.Currency
                RETURN (CURRENCY)0
            CASE DbFieldType.Logic
                RETURN FALSE
            CASE DbFieldType.Date
                RETURN DATE{}
            CASE DbFieldType.DateTime
                RETURN System.DateTime.MinValue
            CASE DbFieldType.Character
            CASE DbFieldType.VarChar
            CASE DbFieldType.Memo
                RETURN ""
            CASE DbFieldType.Blob
            CASE DbFieldType.VarBinary
            CASE DbFieldType.General
            CASE DbFieldType.Picture
                RETURN (BINARY)""
            OTHERWISE
                RETURN NIL
            END SWITCH
        ENDIF

        SWITCH targetType
        CASE DbFieldType.Integer
            IF newVal:IsNumeric
                RETURN System.Convert.ToInt32(Math.Round( ;
                    System.Convert.ToDouble(newVal:Value, CultureInfo.InvariantCulture), ;
                    MidpointRounding.AwayFromZero))
            ENDIF
            VAR intText := newVal:ToString():Trim()
            IF Int32.TryParse(intText, NumberStyles.Integer, CultureInfo.InvariantCulture, OUT VAR parsedInt)
                RETURN parsedInt
            ENDIF
            IF Double.TryParse(intText, NumberStyles.Float, CultureInfo.InvariantCulture, OUT VAR parsedIntFloat)
                RETURN System.Convert.ToInt32(Math.Round(parsedIntFloat, MidpointRounding.AwayFromZero))
            ENDIF
            RETURN 0
        CASE DbFieldType.Number
        CASE DbFieldType.Float
        CASE DbFieldType.Double
            IF newVal:IsNumeric
                RETURN System.Convert.ToDouble(newVal:Value, CultureInfo.InvariantCulture)
            ENDIF
            IF Double.TryParse(newVal:ToString():Trim(), NumberStyles.Float, CultureInfo.InvariantCulture, OUT VAR parsedDouble)
                RETURN parsedDouble
            ENDIF
            RETURN 0.0
        CASE DbFieldType.Currency
            IF UsualType(newVal) == __UsualType.Currency
                RETURN newVal
            ENDIF
            IF newVal:IsNumeric
                RETURN SqlCurrency.FromNumber(newVal)
            ENDIF
            IF Decimal.TryParse(newVal:ToString():Trim(), NumberStyles.Number, CultureInfo.InvariantCulture, OUT VAR parsedDecimal)
                RETURN SqlCurrency.FromNumber(parsedDecimal)
            ENDIF
            RETURN (CURRENCY)0
        CASE DbFieldType.Logic
            IF UsualType(newVal) == __UsualType.Logic
                RETURN (LOGIC)newVal
            ENDIF
            IF newVal:IsNumeric
                RETURN System.Convert.ToDouble(newVal:Value, CultureInfo.InvariantCulture) != 0.0
            ENDIF
            VAR logicText := newVal:ToString():Trim():ToUpperInvariant()
            RETURN logicText == ".T." .OR. logicText == "T" .OR. logicText == "TRUE" .OR. ;
                   logicText == "Y" .OR. logicText == "YES" .OR. logicText == "1"
        CASE DbFieldType.Date
            IF UsualType(newVal) == __UsualType.Date
                RETURN (DATE)newVal
            ENDIF
            IF UsualType(newVal) == __UsualType.DateTime
                RETURN DATE{(System.DateTime)newVal}
            ENDIF
            VAR dateText := newVal:ToString():Trim()
            VAR parsedDate := CToD(dateText)
            IF !parsedDate:IsEmpty
                RETURN parsedDate
            ENDIF
            IF System.DateTime.TryParse(dateText, CultureInfo.InvariantCulture, DateTimeStyles.None, OUT VAR invariantDate)
                RETURN DATE{invariantDate}
            ENDIF
            RETURN DATE{}
        CASE DbFieldType.DateTime
            IF UsualType(newVal) == __UsualType.DateTime
                RETURN (System.DateTime)newVal
            ENDIF
            IF UsualType(newVal) == __UsualType.Date
                VAR d := (DATE)newVal
                RETURN IIF(d:IsEmpty, System.DateTime.MinValue, (System.DateTime)d)
            ENDIF
            VAR dateTimeText := newVal:ToString():Trim()
            VAR parsedDateTime := SqlDateTime.Parse(dateTimeText)
            IF parsedDateTime != System.DateTime.MinValue
                RETURN parsedDateTime
            ENDIF
            IF System.DateTime.TryParse(dateTimeText, CultureInfo.InvariantCulture, DateTimeStyles.None, OUT VAR invariantDateTime)
                RETURN invariantDateTime
            ENDIF
            RETURN System.DateTime.MinValue
        CASE DbFieldType.Character
        CASE DbFieldType.VarChar
        CASE DbFieldType.Memo
            IF UsualType(newVal) == __UsualType.String
                RETURN (STRING)newVal
            ENDIF
            RETURN System.Convert.ToString(newVal:Value, CultureInfo.InvariantCulture)
        CASE DbFieldType.Blob
        CASE DbFieldType.VarBinary
        CASE DbFieldType.General
        CASE DbFieldType.Picture
            IF UsualType(newVal) == __UsualType.Binary
                RETURN newVal
            ENDIF
            IF newVal:Value IS BYTE[] VAR rawBytes
                RETURN BINARY{rawBytes}
            ENDIF
            RETURN (BINARY)newVal:ToString()
        OTHERWISE
            RETURN newVal
        END SWITCH

END CLASS

END NAMESPACE
