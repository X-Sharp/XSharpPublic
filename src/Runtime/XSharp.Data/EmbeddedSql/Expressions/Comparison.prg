//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL CLASS SqlExpressionPlan
    PRIVATE STATIC METHOD CompareStringsSql(leftStr AS STRING, rightStr AS STRING, op AS XTokenType) AS LOGIC
        IF op == XTokenType.EEQ
            RETURN SqlEqualityValueComparer.Instance:EqualText(leftStr, rightStr)
        ENDIF
        VAR comparison := IIF(SqlEqualityValueComparer.General, StringComparison.OrdinalIgnoreCase, StringComparison.Ordinal)
        LOCAL ansiOn := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) AS LOGIC
        LOCAL cmp AS INT
        IF ansiOn
            LOCAL maxLen := Math.Max(leftStr:Length, rightStr:Length) AS INT
            IF leftStr:Length < maxLen
                leftStr := leftStr:PadRight(maxLen)
            ENDIF
            IF rightStr:Length < maxLen
                rightStr := rightStr:PadRight(maxLen)
            ENDIF
            cmp := String.Compare(leftStr, rightStr, comparison)
        ELSE
            // VFP 9 SET ANSI OFF: compare up to the shorter string's length.
            LOCAL minLen := Math.Min(leftStr:Length, rightStr:Length) AS INT
            cmp := String.Compare(leftStr, 0, rightStr, 0, minLen, comparison)
        ENDIF
        SWITCH op
        CASE XTokenType.EQ;  RETURN cmp == 0
        CASE XTokenType.NEQ; RETURN cmp != 0
        CASE XTokenType.LT;  RETURN cmp < 0
        CASE XTokenType.LTE; RETURN cmp <= 0
        CASE XTokenType.GT;  RETURN cmp > 0
        CASE XTokenType.GTE; RETURN cmp >= 0
        END SWITCH
        RETURN FALSE

    PRIVATE STATIC METHOD IsTextType(kind AS DWORD) AS LOGIC
        RETURN kind == __UsualType.String .OR. kind == __UsualType.Memo

    PRIVATE METHOD IsTextOperand(value AS USUAL) AS LOGIC
        IF !IsUnknown(value)
            RETURN IsTextType(UsualType(value))
        ENDIF
        // A NULL field or cast still has a declared type.
        RETURN SELF:NullType == NULL .OR. SELF:NullType == "X" .OR. SELF:NullType == "C"

    PRIVATE STATIC METHOD CompareRangeBound(value AS USUAL, bound AS USUAL, op AS XTokenType) AS SqlTriState
        IF IsUnknown(value) .OR. IsUnknown(bound)
            RETURN SqlTriState.Unknown
        ENDIF
        IF IsTextType(UsualType(value)) .AND. IsTextType(UsualType(bound)) .AND. !RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
            VAR text := value:ToString()
            VAR boundText := bound:ToString()
            VAR comparison := String.Compare(text, 0, boundText, 0, boundText:Length, StringComparison.Ordinal)
            VAR matches := IIF(op == XTokenType.GTE, comparison >= 0, comparison <= 0)
            RETURN IIF(matches, SqlTriState.True, SqlTriState.False)
        ENDIF
        RETURN CompareValues(value, bound, op)

    PRIVATE STATIC METHOD ToComparisonDateTime(value AS USUAL, valueType AS DWORD) AS DateTime
        IF valueType == __UsualType.Date
            VAR d := (DATE)value
            RETURN IIF(d:IsEmpty, DateTime.MinValue, DateTime{d:Year, d:Month, d:Day})
        ENDIF
        RETURN (DateTime)value

    INTERNAL STATIC METHOD CompareValues(leftValue AS USUAL, rightValue AS USUAL, op AS XTokenType, ;
        useSqlComparison := TRUE AS LOGIC, exactMembership := FALSE AS LOGIC, mixed := FALSE AS LOGIC) AS SqlTriState
        IF IsUnknown(leftValue) .OR. IsUnknown(rightValue)
            RETURN SqlTriState.Unknown
        ENDIF
        VAR leftType := UsualType(leftValue)
        VAR rightType := UsualType(rightValue)
        IF useSqlComparison .AND. IsTextType(leftType) .AND. IsTextType(rightType)
            IF exactMembership
                RETURN IIF(leftValue = rightValue, SqlTriState.True, SqlTriState.False)
            ENDIF
            RETURN IIF(CompareStringsSql(leftValue:ToString(), rightValue:ToString(), op), ;
                SqlTriState.True, SqlTriState.False)
        ENDIF
        IF (leftType == __UsualType.Date .OR. leftType == __UsualType.DateTime) .AND. ;
           (rightType == __UsualType.Date .OR. rightType == __UsualType.DateTime)
            LOCAL cmp := ToComparisonDateTime(leftValue, leftType):CompareTo( ;
                ToComparisonDateTime(rightValue, rightType)) AS INT
            LOCAL dateMatches := FALSE AS LOGIC
            SWITCH op
            CASE XTokenType.EQ
            CASE XTokenType.EEQ
                dateMatches := cmp == 0
            CASE XTokenType.NEQ
            CASE XTokenType.POUND
                dateMatches := cmp != 0
            CASE XTokenType.LT
                dateMatches := cmp < 0
            CASE XTokenType.LTE
                dateMatches := cmp <= 0
            CASE XTokenType.GT
                dateMatches := cmp > 0
            CASE XTokenType.GTE
                dateMatches := cmp >= 0
            END SWITCH
            RETURN IIF(dateMatches, SqlTriState.True, SqlTriState.False)
        ENDIF
        IF useSqlComparison .AND. leftType != rightType .AND. !(leftValue:IsNumeric .AND. rightValue:IsNumeric)
            IF mixed
                SWITCH op
                CASE XTokenType.EQ
                CASE XTokenType.EEQ
                    RETURN SqlTriState.False
                CASE XTokenType.NEQ
                CASE XTokenType.POUND
                    RETURN SqlTriState.True
                END SWITCH
                THROW LogicalError(SqlErrorCode.DataTypeMismatch)
            ENDIF
            THROW SqlErrors.Create(SqlErrorCode.OperatorOperandMismatch, "Operator/operand type mismatch")
        ENDIF
        LOCAL matches := FALSE AS LOGIC
        SWITCH op
        CASE XTokenType.EQ
            matches := leftValue = rightValue
        CASE XTokenType.EEQ
            matches := leftValue == rightValue
        CASE XTokenType.NEQ
        CASE XTokenType.POUND
            matches := leftValue != rightValue
        CASE XTokenType.LT
            matches := leftValue < rightValue
        CASE XTokenType.LTE
            matches := leftValue <= rightValue
        CASE XTokenType.GT
            matches := leftValue > rightValue
        CASE XTokenType.GTE
            matches := leftValue >= rightValue
        END SWITCH
        RETURN IIF(matches, SqlTriState.True, SqlTriState.False)

    /// Iterative two-pointer SQL LIKE matcher (% = any 0..N chars, _ = any 1 char).
    INTERNAL STATIC METHOD SqlLikeMatch(text AS STRING, pattern AS STRING, escapeChar AS CHAR) AS LOGIC
        LOCAL tIdx := 0 AS INT
        LOCAL pIdx := 0 AS INT
        LOCAL starIdx := -1 AS INT
        LOCAL matchIdx := 0 AS INT
        LOCAL tLen := text:Length AS INT
        LOCAL pLen := pattern:Length AS INT
        VAR padding := tLen
        LOCAL startRun := -1 AS INT
        LOCAL endRun := -1 AS INT
        DO WHILE tIdx < tLen
            IF pIdx == pLen
                // Only surplus input padding is optional. Cache its start across '%' retries.
                DO WHILE padding > tIdx .AND. text[padding - 1] == c' '
                    padding--
                ENDDO
                IF tIdx >= padding
                    RETURN TRUE
                ENDIF
            ENDIF
            // VFP only interprets escape runs immediately before a wildcard.
            // Each pair contributes one literal escape, an odd tail quotes the wildcard.
            LOCAL quoted := FALSE AS LOGIC
            IF escapeChar != c'\0' .AND. pIdx + 1 < pLen .AND. pattern[pIdx] == escapeChar
                IF pIdx < startRun .OR. pIdx >= endRun
                    startRun := pIdx
                    endRun := pIdx + 1
                    DO WHILE endRun < pLen .AND. pattern[endRun] == escapeChar
                        endRun++
                    ENDDO
                ENDIF
                IF endRun < pLen .AND. (pattern[endRun] == c'%' .OR. pattern[endRun] == c'_')
                    pIdx++
                    quoted := TRUE
                ENDIF
            ENDIF
            IF !quoted .AND. pIdx < pLen .AND. pattern[pIdx] == c'%'
                starIdx := pIdx
                matchIdx := tIdx
                pIdx++
            ELSEIF pIdx < pLen .AND. ((!quoted .AND. pattern[pIdx] == c'_') .OR. pattern[pIdx] == text[tIdx])
                tIdx++
                pIdx++
            ELSEIF starIdx >= 0
                pIdx := starIdx + 1
                matchIdx++
                tIdx := matchIdx
            ELSE
                RETURN FALSE
            ENDIF
        ENDDO
        DO WHILE pIdx < pLen .AND. pattern[pIdx] == c'%'
            pIdx++
        ENDDO
        RETURN pIdx == pLen
END CLASS

END NAMESPACE
