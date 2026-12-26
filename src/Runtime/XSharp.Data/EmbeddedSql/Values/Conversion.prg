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

INTERNAL STATIC CLASS VfpNumericText
    INTERNAL STATIC METHOD Format(number AS REAL8, width AS INT, scale AS INT) AS STRING
        VAR point := (CHAR)RuntimeState.DecimalSep
        VAR magnitude := Math.Abs(number)
        IF magnitude < 1.0E19
            // Round the original value at each precision, since a carry can consume another digit.
            FOR LOCAL places := Math.Min(scale, width - 1) AS INT DOWNTO 0
                VAR pattern := IIF(places == 0, "0", "0." + STRING{c'0', places})
                VAR digits := magnitude:ToString(pattern, CultureInfo.InvariantCulture)
                VAR negative := number < 0 .AND. digits:Trim(c'0', c'.'):Length != 0
                VAR space := width - IIF(negative, 1, 0)
                IF digits:Length == space + 1 .AND. digits:StartsWith("0.", StringComparison.Ordinal)
                    digits := digits:Substring(1)
                ENDIF
                IF digits:Length <= space
                    RETURN (IIF(negative, "-", "") + digits:Replace(c'.', point)):PadLeft(width)
                ENDIF
            NEXT
        ENDIF

        // Scientific output reserves a sign and a point, truncating the mantissa to fit.
        VAR scientific := magnitude:ToString("E14", CultureInfo.InvariantCulture)
        VAR marker := scientific:IndexOf(c'E')
        IF marker > 0
            VAR suffix := "E+" + scientific:Substring(marker + 2):TrimStart(c'0')
            VAR placesLeft := width - suffix:Length - 3
            IF placesLeft >= 0
                RETURN IIF(number < 0, "-", " ") + scientific:Substring(0, 1) + point:ToString() + ;
                    scientific:Substring(2, Math.Min(placesLeft, 14)):PadRight(placesLeft, c'0') + suffix
            ENDIF
        ENDIF
        RETURN STRING{c'*', width}
END CLASS

// VFP converts each operand to Currency before the operation. Conversion
// rounds ties away from zero, multiplication and division round to even.
INTERNAL STATIC CLASS SqlCurrency
    INTERNAL CONST Limit := 922337203685477.5807m AS System.Decimal

    // The literal parser limits the unsigned magnitude. Stored Currency
    // and arithmetic results use the full signed 64-bit range.
    INTERNAL STATIC METHOD InRange(amount AS System.Decimal) AS LOGIC
        RETURN amount >= -922337203685477.5808m .AND. amount <= Limit

    INTERNAL STATIC METHOD OutOfRange() AS Error
        RETURN SqlErrors.Create(SqlErrorCode.CurrencyOutOfRange, "Currency value is out of range.")

    INTERNAL STATIC METHOD RoundOperand(value AS System.Decimal) AS System.Decimal
        RETURN Math.Round(value, 4, MidpointRounding.AwayFromZero)

    INTERNAL STATIC METHOD Operand(value AS USUAL) AS System.Decimal
        IF value:IsCurrency
            RETURN ((CURRENCY)value:Value):Value
        ENDIF
        RETURN RoundOperand(System.Convert.ToDecimal(value:Value, CultureInfo.InvariantCulture))

    INTERNAL STATIC METHOD FromNumber(value AS USUAL) AS CURRENCY
        TRY
            VAR amount := Operand(value)
            IF InRange(amount)
                RETURN (CURRENCY)amount
            ENDIF
        CATCH AS OverflowException
            NOP
        END TRY
        THROW SqlErrors.Create(SqlErrorCode.NumericOverflow, "Numeric overflow. Data was lost.")

    INTERNAL STATIC METHOD Calculate(left AS USUAL, right AS USUAL, op AS XTokenType) AS CURRENCY
        TRY
            VAR a := Operand(left)
            VAR b := Operand(right)
            IF InRange(a) .AND. InRange(b)
                LOCAL amount AS System.Decimal
                SWITCH op
                CASE XTokenType.PLUS
                    amount := a + b
                CASE XTokenType.MINUS
                    amount := a - b
                CASE XTokenType.MULT
                    amount := Math.Round(a * b, 4, MidpointRounding.ToEven)
                OTHERWISE
                    amount := Math.Round(a / b, 4, MidpointRounding.ToEven)
                END SWITCH
                IF InRange(amount)
                    RETURN (CURRENCY)amount
                ENDIF
            ENDIF
        CATCH AS ArithmeticException
            NOP
        END TRY
        THROW OutOfRange()
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    // CAST reads a decimal prefix. Currency accepts a leading dollar sign
    // and stops before an exponent.
    PRIVATE STATIC INITONLY castNumberPattern := Regex{ ;
        "\A\s*(?<sign>\$)?(?<amount>[+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+))(?<exponent>[Ee][+-]?[0-9]+)?"} AS Regex

    INTERNAL STATIC METHOD CastNumber(text AS STRING, money AS LOGIC) AS USUAL
        VAR parts := castNumberPattern:Match(text):Groups
        IF !parts["amount"]:Success .OR. (!money .AND. parts["sign"]:Success)
            RETURN 0
        ENDIF
        VAR amount := parts["amount"]:Value
        IF money
            IF Decimal.TryParse(amount, NumberStyles.Float, CultureInfo.InvariantCulture, OUT VAR number) .AND. ;
               SqlCurrency.InRange(SqlCurrency.RoundOperand(number))
                RETURN number
            ENDIF
            RETURN 0
        ENDIF
        RETURN Double.Parse(amount + parts["exponent"]:Value, NumberStyles.Float, CultureInfo.InvariantCulture)

    INTERNAL STATIC METHOD CastText(value AS USUAL, source AS SqlFieldDefinition, constantArithmetic AS LOGIC) AS STRING
        IF value:IsLogic
            RETURN IIF((LOGIC)value, "T", "F")
        ELSEIF value:IsDate
            RETURN DToC((DATE)value)
        ELSEIF value:IsDateTime
            VAR stamp := (DateTime)value
            VAR seconds := RuntimeState.GetValue<LOGIC>(Set.Seconds)
            VAR twelve := RuntimeState.GetValue<LONG>(Set.Hours) == 12
            VAR format := IIF(twelve, "hh:mm", "HH:mm") + IIF(seconds, ":ss", "") + IIF(twelve, " tt", "")
            VAR time := stamp:ToString(format, CultureInfo.InvariantCulture)
            IF stamp == DateTime.MinValue
                time := IIF(seconds, "  :  :  ", "  :  ") + IIF(twelve, " AM", "")
            ENDIF
            RETURN DToC(DATE{stamp}) + " " + time
        ELSEIF value:IsCurrency
            RETURN Convert.ToDecimal(value:Value, CultureInfo.InvariantCulture):ToString("F4", CultureInfo.InvariantCulture):Replace(c'.', (CHAR)RuntimeState.DecimalSep)
        ELSEIF value:IsNumeric .AND. source != NULL .AND. SqlKeySemantics.IsNumeric(source:TypeCode)
            VAR scale := IIF(constantArithmetic .AND. value:IsFloat, Math.Max((INT)RuntimeState.Decimals, (INT)source:Decimals), (INT)source:Decimals)
            RETURN VfpNumericText.Format((REAL8)value, 40, scale):TrimStart()
        ENDIF
        RETURN value:ToString()

    // INSERT and CAST use SET DATE. The general conversion helper also tries other date orders.
    PRIVATE STATIC INITONLY insertDatePattern := Regex{ ;
        "\A(?<caret>\^)?(?<first>[0-9]{1,4})[./ -](?<second>[0-9]{1,2})(?:[./ -](?<third>[0-9]{0,4}))?(?:[ T](?<time>.+))?\z"} AS Regex
    PRIVATE STATIC INITONLY insertTimePattern := Regex{ ;
        "\A(?<hour>[0-9]{1,2})(?::(?<minute>[0-9]{1,2})(?::(?<second>[0-9]{1,2})(?:\.[0-9]+)?)?)? *(?<period>[AaPp][Mm]?)?Z?\z"} AS Regex

    INTERNAL STATIC METHOD ParseSqlDate(text AS STRING, withTime AS LOGIC) AS DateTime
        IF String.IsNullOrWhiteSpace(text)
            RETURN DateTime.MinValue
        ENDIF
        text := text:Trim()
        VAR parts := insertDatePattern:Match(text)
        IF !parts:Success
            RETURN IIF(withTime, InsertTime(DateTime{1899, 12, 30}, text), DateTime.MinValue)
        ENDIF
        VAR dayValue := InsertCalendarDate(parts:Groups)
        IF !parts:Groups["time"]:Success
            RETURN dayValue
        ENDIF
        IF !withTime .OR. dayValue == DateTime.MinValue
            RETURN DateTime.MinValue
        ENDIF
        RETURN InsertTime(dayValue, parts:Groups["time"]:Value:TrimStart())

    PRIVATE STATIC METHOD InsertCalendarDate(parts AS GroupCollection) AS DateTime
        VAR first := parts["first"]:Value
        VAR second := parts["second"]:Value
        VAR third := parts["third"]:Value
        VAR order := RuntimeState.DateFormat[0]
        IF parts["caret"]:Success
            order := c'Y'
        ENDIF
        VAR yearText := IIF(order == c'Y', first, third)
        VAR dayText := IIF(order == c'D', first, IIF(order == c'Y', third, second))
        VAR monthText := IIF(order == c'M', first, second)
        IF dayText:Length == 0 .OR. dayText:Length > 2 .OR. monthText:Length > 2
            RETURN DateTime.MinValue
        ENDIF
        VAR dayNumber := Int32.Parse(dayText, CultureInfo.InvariantCulture)
        VAR monthNumber := Int32.Parse(monthText, CultureInfo.InvariantCulture)
        VAR yearNumber := IIF(yearText:Length == 0, DateTime.Today:Year, Int32.Parse(yearText, CultureInfo.InvariantCulture))
        // ConDateTime expands short years using SET EPOCH.
        IF yearText:Length <= 2
            RETURN ConDateTime((DWORD)yearNumber, (DWORD)monthNumber, (DWORD)dayNumber)
        ENDIF
        IF yearNumber == 0 .OR. monthNumber < 1 .OR. monthNumber > 12 .OR. dayNumber < 1 .OR. ;
                dayNumber > DateTime.DaysInMonth(yearNumber, monthNumber)
            RETURN DateTime.MinValue
        ENDIF
        RETURN DateTime{yearNumber, monthNumber, dayNumber}

    PRIVATE STATIC METHOD InsertTime(dayValue AS DateTime, text AS STRING) AS DateTime
        VAR match := insertTimePattern:Match(text)
        IF !match:Success
            RETURN DateTime.MinValue
        ENDIF
        VAR parts := match:Groups
        VAR hours := Int32.Parse(parts["hour"]:Value, CultureInfo.InvariantCulture)
        Int32.TryParse(parts["minute"]:Value, OUT VAR minutes)
        Int32.TryParse(parts["second"]:Value, OUT VAR seconds)
        IF parts["period"]:Success
            IF hours < 1 .OR. hours > 12
                RETURN DateTime.MinValue
            ENDIF
            VAR pm := parts["period"]:Value:StartsWith("P", StringComparison.OrdinalIgnoreCase)
            hours := hours % 12 + IIF(pm, 12, 0)
        ENDIF
        IF hours > 23 .OR. minutes > 59 .OR. seconds > 59
            RETURN DateTime.MinValue
        ENDIF
        RETURN dayValue:Add(TimeSpan{hours, minutes, seconds})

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
