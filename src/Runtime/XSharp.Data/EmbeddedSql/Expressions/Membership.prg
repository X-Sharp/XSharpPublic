//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

// Correlated fields are checked at binding time. Prepared lists must also
// validate every value and the current probe for hashing or ordering.
INTERNAL SEALED CLASS SqlMembershipBucket
    INTERNAL HasNull AS LOGIC
    // Keep the first known value or the extremum for ordered comparisons.
    PRIVATE _value AS USUAL
    PRIVATE _values AS HashSet<USUAL>
    INTERNAL PROPERTY MultipleValues AS IEnumerable<USUAL> GET SELF:_values
    PRIVATE INITONLY _general AS LOGIC
    PRIVATE INITONLY _order AS XTokenType
    PRIVATE _type AS DWORD
    PRIVATE _width AS INT

    INTERNAL CONSTRUCTOR(order := XTokenType.EQ AS XTokenType)
        SELF:_order := order
        SELF:_general := order == XTokenType.EQ .AND. SqlEqualityValueComparer.General

    // For x < ANY only the largest value matters. ALL reverses the choice.
    INTERNAL STATIC METHOD ExtremumOperator(op AS XTokenType, isAll AS LOGIC) AS XTokenType
        SWITCH op
        CASE XTokenType.LT
        CASE XTokenType.LTE
            RETURN IIF(isAll, XTokenType.LT, XTokenType.GT)
        CASE XTokenType.GT
        CASE XTokenType.GTE
            RETURN IIF(isAll, XTokenType.GT, XTokenType.LT)
        END SWITCH
        RETURN XTokenType.EQ

    INTERNAL METHOD Add(value AS USUAL, validate := FALSE AS LOGIC) AS LOGIC
        IF SqlExpressionPlan.IsUnknown(value)
            SELF:HasNull := TRUE
            RETURN TRUE
        ENDIF
        IF validate
            IF SELF:_type == 0
                SELF:_type := UsualType(value)
                IF SELF:_type == __UsualType.String
                    SELF:_width := value:ToString():Length
                ENDIF
            ENDIF
            IF !SELF:Compatible(value)
                RETURN FALSE
            ENDIF
            IF SELF:_type == __UsualType.String .AND. SELF:_width != value:ToString():Length
                SELF:_width := -1
            ENDIF
        ENDIF
        IF SELF:_values != NULL
            SELF:_values:Add(value)
        ELSEIF SqlExpressionPlan.IsUnknown(SELF:_value)
            SELF:_value := value
        ELSEIF SELF:_order == XTokenType.EQ
            IF !SELF:MatchesSingleValue(value)
                SELF:_values := HashSet<USUAL>{SqlEqualityValueComparer.ForCollation(SELF:_general)}
                SELF:_values:Add(SELF:_value)
                SELF:_values:Add(value)
            ENDIF
        ELSEIF SqlExpressionPlan.CompareValues(value, SELF:_value, SELF:_order) == SqlTriState.True
            SELF:_value := value
        ENDIF
        RETURN TRUE

    INTERNAL METHOD Compare(candidate AS USUAL, op AS XTokenType, isAll AS LOGIC) AS SqlTriState
        VAR result := SqlExpressionPlan.CompareValues(candidate, SELF:_value, op)
        IF SELF:HasNull .AND. result == IIF(isAll, SqlTriState.True, SqlTriState.False)
            RETURN SqlTriState.Unknown
        ENDIF
        RETURN result

    PRIVATE METHOD MatchesSingleValue(candidate AS USUAL) AS LOGIC
        // Comparing two integers directly avoids decimal conversions before promotion.
        IF UsualType(SELF:_value) == __UsualType.Long .AND. UsualType(candidate) == __UsualType.Long
            RETURN (INT)SELF:_value == (INT)candidate
        ENDIF
        RETURN SqlEqualityValueComparer.ForCollation(SELF:_general):Equals(SELF:_value, candidate)

    INTERNAL METHOD Contains(candidate AS USUAL) AS LOGIC
        IF SELF:_values != NULL
            RETURN SELF:_values:Contains(candidate)
        ENDIF
        RETURN !SqlExpressionPlan.IsUnknown(SELF:_value) .AND. SELF:MatchesSingleValue(candidate)

    INTERNAL METHOD Evaluate(candidate AS USUAL, negated AS LOGIC) AS SqlTriState
        IF SqlExpressionPlan.IsUnknown(candidate)
            RETURN SqlTriState.Unknown
        ENDIF
        RETURN SqlExpressionPlan.MembershipResult(SELF:Contains(candidate), SELF:HasNull, negated)

    INTERNAL STATIC METHOD TryBuild(values AS IList<USUAL>, order := XTokenType.EQ AS XTokenType) AS SqlMembershipBucket
        VAR bucket := SqlMembershipBucket{order}
        FOREACH VAR value IN values
            IF !bucket:Add(value, TRUE)
                RETURN NULL
            ENDIF
        NEXT
        IF order == XTokenType.EQ
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.MembershipHashPlans)
        ELSE
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.QuantifiedExtrema)
        ENDIF
        RETURN bucket

    INTERNAL METHOD Compatible(value AS USUAL) AS LOGIC
        VAR kind := UsualType(value)
        IF SELF:_order != XTokenType.EQ .AND. SELF:_type != 0
            IF kind != SELF:_type .OR. (kind != __UsualType.Long .AND. kind != __UsualType.Float .AND. kind != __UsualType.Date)
                RETURN FALSE
            ENDIF
        ENDIF
        SWITCH SELF:_type
        CASE __UsualType.Long
        CASE __UsualType.Float
            IF kind == __UsualType.Long
                RETURN TRUE
            ENDIF
            RETURN kind == __UsualType.Float .AND. RuntimeState.FloatDelta == 0 .AND. ;
                Math.Abs((REAL8)value) <= Double.MaxValue
        CASE __UsualType.Int64
        CASE __UsualType.Decimal
        CASE __UsualType.Currency
            RETURN kind == SELF:_type .OR. kind == __UsualType.Long
        CASE __UsualType.Logic
            RETURN kind == SELF:_type
        CASE __UsualType.Date
        CASE __UsualType.DateTime
            RETURN kind == __UsualType.Date .OR. kind == __UsualType.DateTime
        CASE __UsualType.String
            // SET ANSI OFF compares only up to the shorter string.
            RETURN kind == SELF:_type .AND. SqlKeySemantics.IsMachineCollation() .AND. ;
                (RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) .OR. value:ToString():Length == SELF:_width)
        END SWITCH
        RETURN SELF:_type == 0 .AND. SELF:HasNull
END CLASS

END NAMESPACE
