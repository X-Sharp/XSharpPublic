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

END NAMESPACE
