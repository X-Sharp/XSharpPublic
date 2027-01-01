//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Parsers
USING XSharp.Data
USING XSharp.Data.Sql
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

PUBLIC PARTIAL CLASS QueryOptimizer
    INTERNAL STATIC METHOD TryExtractLikePrefix(pattern AS STRING, prefix OUT STRING) AS LOGIC
        prefix := ""
        IF String.IsNullOrEmpty(pattern)
            RETURN FALSE
        ENDIF
        LOCAL wildcardPos := pattern:IndexOfAny(<CHAR>{c'%', c'_'}) AS INT
        IF wildcardPos == 0
            RETURN FALSE
        ENDIF
        prefix := IIF(wildcardPos < 0, pattern, pattern:Substring(0, wildcardPos))
        RETURN prefix:Length > 0

    PRIVATE STATIC METHOD IsNumericSeekObject(val AS OBJECT) AS LOGIC
        RETURN val IS LONG .OR. val IS INT64 .OR. val IS IFloat .OR. ;
               val IS REAL8 .OR. val IS REAL4 .OR. val IS DECIMAL .OR. ;
               val IS SHORT .OR. val IS BYTE .OR. val IS WORD .OR. val IS DWORD

    PRIVATE STATIC METHOD IsDateSeekObject(val AS OBJECT) AS LOGIC
        RETURN val IS IDate .OR. val IS DateTime

    INTERNAL STATIC METHOD ToComparisonDateTime(val AS OBJECT) AS DateTime
        IF val IS IDate VAR d
            RETURN IIF(d:IsEmpty, DateTime.MinValue, DateTime{d:Year, d:Month, d:Day})
        ELSEIF val IS DateTime VAR dt
            RETURN dt
        ENDIF
        RETURN DateTime.MinValue

    INTERNAL STATIC METHOD IsPrintableAscii(text AS STRING) AS LOGIC
        FOREACH VAR ch IN text
            IF ch < c' ' .OR. ch > c'~'
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    INTERNAL STATIC METHOD TryCompareInvariantValues(leftVal AS OBJECT, rightVal AS OBJECT, cmp OUT INT) AS LOGIC
        cmp := 0
        IF IsNumericSeekObject(leftVal) .AND. IsNumericSeekObject(rightVal)
            cmp := Convert.ToDouble(leftVal):CompareTo(Convert.ToDouble(rightVal))
            RETURN TRUE
        ELSEIF IsDateSeekObject(leftVal) .AND. IsDateSeekObject(rightVal)
            cmp := ToComparisonDateTime(leftVal):CompareTo(ToComparisonDateTime(rightVal))
            RETURN TRUE
        ELSEIF leftVal IS STRING VAR leftStr .AND. rightVal IS STRING VAR rightStr
            IF RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                LOCAL maxLen := Math.Max(leftStr:Length, rightStr:Length) AS INT
                cmp := String.Compare(leftStr:PadRight(maxLen, c' '), rightStr:PadRight(maxLen, c' '), StringComparison.Ordinal)
            ELSE
                cmp := String.Compare(leftStr, rightStr, StringComparison.Ordinal)
            ENDIF
            RETURN TRUE
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD TryCompareNormalizedKeys(fieldType AS STRING, leftKey AS OBJECT, ;
        rightKey AS OBJECT, cmp OUT INT) AS LOGIC
        cmp := 0
        SWITCH fieldType
        CASE "I"
            cmp := ((LONG)leftKey):CompareTo((LONG)rightKey)
            RETURN TRUE
        CASE "N"
        CASE "B"
        CASE "F"
            cmp := Convert.ToDouble(leftKey):CompareTo(Convert.ToDouble(rightKey))
            RETURN TRUE
        CASE "D"
            cmp := ToComparisonDateTime(leftKey):CompareTo(ToComparisonDateTime(rightKey))
            RETURN TRUE
        CASE "C"
            cmp := String.Compare((STRING)leftKey, (STRING)rightKey, StringComparison.Ordinal)
            RETURN TRUE
        END SWITCH
        RETURN FALSE

    INTERNAL STATIC METHOD BuildFieldToBoundComparer(fieldType AS STRING) AS Func<USUAL, OBJECT, INT>
        SWITCH fieldType
        CASE "I"
            RETURN { currentVal, boundVal => ((LONG)currentVal):CompareTo((LONG)boundVal) }
        CASE "N"
        CASE "B"
        CASE "F"
            RETURN { currentVal, boundVal => ((REAL8)currentVal):CompareTo(Convert.ToDouble(boundVal)) }
        CASE "D"
            RETURN { currentVal, boundVal => ToComparisonDateTime((OBJECT)currentVal):CompareTo(ToComparisonDateTime(boundVal)) }
        CASE "C"
            RETURN { currentVal, boundVal => String.Compare(currentVal:ToString(), (STRING)boundVal, StringComparison.Ordinal) }
        END SWITCH
        RETURN NULL

    INTERNAL STATIC METHOD BuildCanonicalDedupeKey(fieldType AS STRING, normalizedKey AS OBJECT) AS OBJECT
        SWITCH fieldType
        CASE "I"
            RETURN (LONG)normalizedKey
        CASE "N"
        CASE "B"
        CASE "F"
            RETURN Convert.ToDouble(normalizedKey)
        CASE "D"
            RETURN ToComparisonDateTime(normalizedKey)
        CASE "C"
            RETURN (STRING)normalizedKey
        END SWITCH
        RETURN normalizedKey
END CLASS

END NAMESPACE
