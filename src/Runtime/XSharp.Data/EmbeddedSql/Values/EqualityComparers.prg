//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query

BEGIN NAMESPACE XSharp.Data.Sql

/// <summary>
/// Single-value equality comparer matching VFP SQL key semantics
/// (NULL == NULL, trailing-space-trimmed ordinal string comparison,
/// cross-type numeric equality/hashing).
/// </summary>
INTERNAL CLASS SqlEqualityValueComparer IMPLEMENTS IEqualityComparer<USUAL>
    PRIVATE STATIC INITONLY ordinalComparer := SqlEqualityValueComparer{FALSE} AS SqlEqualityValueComparer
    PRIVATE STATIC INITONLY generalComparer := SqlEqualityValueComparer{TRUE} AS SqlEqualityValueComparer
    PRIVATE INITONLY _ignoreCase AS LOGIC

    PRIVATE CONSTRUCTOR(ignoreCase AS LOGIC)
        SELF:_ignoreCase := ignoreCase
        RETURN

    // Hash collections must retain the same collation for their whole lifetime.
    INTERNAL STATIC PROPERTY Instance AS SqlEqualityValueComparer GET ForCollation(General)

    INTERNAL STATIC METHOD ForCollation(ignoreCase AS LOGIC) AS SqlEqualityValueComparer
        RETURN IIF(ignoreCase, generalComparer, ordinalComparer)

    INTERNAL STATIC PROPERTY General AS LOGIC GET String.Equals(RuntimeState.GetValue<STRING>(Set.CollateFox), ;
        "GENERAL", StringComparison.OrdinalIgnoreCase)

    INTERNAL METHOD EqualText(left AS STRING, right AS STRING) AS LOGIC
        IF SELF:_ignoreCase
            RETURN String.Equals(left:TrimEnd(c' '), right:TrimEnd(c' '), StringComparison.OrdinalIgnoreCase)
        ENDIF
        RETURN ExactStringHelpers.EqualsIgnoringTrailingBlanks(left, right)

    PUBLIC METHOD Equals(left AS USUAL, right AS USUAL) AS LOGIC
        LOCAL leftNull := IsNil(left) .OR. left:IsNull AS LOGIC
        LOCAL rightNull := IsNil(right) .OR. right:IsNull AS LOGIC
        IF leftNull .OR. rightNull
            RETURN leftNull == rightNull
        ENDIF
        VAR leftType := UsualType(left)
        VAR rightType := UsualType(right)
        IF (leftType == __UsualType.String .OR. leftType == __UsualType.Memo) .AND. ;
           (rightType == __UsualType.String .OR. rightType == __UsualType.Memo)
            RETURN SELF:EqualText(left:ToString(), right:ToString())
        ENDIF
        IF left:IsNumeric .AND. right:IsNumeric
            VAR leftIsDecimal := TryGetDecimalKey(left, OUT VAR leftDecimal)
            VAR rightIsDecimal := TryGetDecimalKey(right, OUT VAR rightDecimal)
            IF leftIsDecimal .AND. rightIsDecimal
                RETURN leftDecimal == rightDecimal
            ENDIF
            RETURN !leftIsDecimal .AND. !rightIsDecimal .AND. ((REAL8)left):Equals((REAL8)right)
        ENDIF
        IF (leftType == __UsualType.Date .OR. leftType == __UsualType.DateTime) .AND. ;
           (rightType == __UsualType.Date .OR. rightType == __UsualType.DateTime)
            RETURN TemporalKey(left) == TemporalKey(right)
        ENDIF
        RETURN leftType == rightType .AND. EqualityComparer<USUAL>.Default:Equals(left, right)

    PUBLIC METHOD GetHashCode(value AS USUAL) AS INT
        IF IsNil(value) .OR. value:IsNull
            RETURN 0
        ENDIF
        VAR valueType := UsualType(value)
        IF valueType == __UsualType.String .OR. valueType == __UsualType.Memo
            RETURN SELF:HashTextKey(value:ToString())
        ENDIF
        IF value:IsNumeric
            IF TryGetDecimalKey(value, OUT VAR decimalKey)
                RETURN decimalKey:GetHashCode()
            ENDIF
            RETURN ((REAL8)value):GetHashCode()
        ENDIF
        IF valueType == __UsualType.Date .OR. valueType == __UsualType.DateTime
            RETURN TemporalKey(value):GetHashCode()
        ENDIF
        RETURN EqualityComparer<USUAL>.Default:GetHashCode(value)

    PRIVATE STATIC METHOD TryGetDecimalKey(value AS USUAL, key OUT System.Decimal) AS LOGIC
        IF UsualType(value) != __UsualType.Float
            key := (System.Decimal)value
            RETURN TRUE
        ENDIF

        LOCAL number := (REAL8)value AS REAL8
        IF !(Math.Abs(number) < (REAL8)System.Decimal.MaxValue)
            key := 0
            RETURN FALSE
        ENDIF
        key := Convert.ToDecimal(number)
        RETURN Convert.ToDouble(key) == number

    PRIVATE STATIC METHOD TemporalKey(value AS USUAL) AS DateTime
        IF UsualType(value) == __UsualType.DateTime
            RETURN (DateTime)value
        ENDIF
        LOCAL day := (DATE)value AS DATE
        RETURN IIF(day:IsEmpty, DateTime.MinValue, (DateTime)day)

    PRIVATE METHOD HashTextKey(text AS STRING) AS INT
        IF SELF:_ignoreCase
            RETURN StringComparer.OrdinalIgnoreCase:GetHashCode(text:TrimEnd(c' '))
        ENDIF
        VAR length := ExactStringHelpers.LengthWithoutTrailingBlanks(text)
        LOCAL hash := 5381 AS INT
        // Mix each significant UTF-16 code unit without creating a substring.
        BEGIN UNCHECKED
            FOR LOCAL i := 0 AS INT TO length - 1
                hash := hash * 65599 + (INT)text[i]
            NEXT
            RETURN hash
        END UNCHECKED
END CLASS

INTERNAL CLASS SqlEqualityKeyComparer IMPLEMENTS IEqualityComparer<USUAL[]>
    INTERNAL INITONLY ElementComparer AS SqlEqualityValueComparer

    INTERNAL CONSTRUCTOR(comparer := NULL AS SqlEqualityValueComparer)
        SELF:ElementComparer := comparer ?? SqlEqualityValueComparer.Instance
        RETURN

    PUBLIC METHOD Equals(left AS USUAL[], right AS USUAL[]) AS LOGIC
        IF left == right
            RETURN TRUE
        ENDIF
        IF left == NULL .OR. right == NULL .OR. left:Length != right:Length
            RETURN FALSE
        ENDIF
        FOR LOCAL i := 1 AS INT TO left:Length
            IF !SELF:ElementComparer:Equals(left[i], right[i])
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PUBLIC METHOD GetHashCode(values AS USUAL[]) AS INT
        IF values == NULL
            RETURN 0
        ENDIF
        LOCAL hash := 17 AS LONG
        FOR LOCAL i := 1 AS INT TO values:Length
            LOCAL componentHash := SELF:ElementComparer:GetHashCode(values[i]) AS INT
            hash := (hash * 31 + componentHash) % 2147483647
        NEXT
        RETURN (INT)hash
END CLASS

END NAMESPACE
