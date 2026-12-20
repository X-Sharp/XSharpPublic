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
    INTERNAL INITONLY Values AS HashSet<USUAL>
    INTERNAL HasNull AS LOGIC
    PRIVATE _extremum AS USUAL
    PRIVATE INITONLY _order AS XTokenType
    PRIVATE _type AS DWORD
    PRIVATE _width AS INT

    INTERNAL CONSTRUCTOR(order := XTokenType.EQ AS XTokenType)
        SELF:_order := order
        IF order == XTokenType.EQ
            SELF:Values := HashSet<USUAL>{SqlEqualityValueComparer.Instance}
        ENDIF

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
        IF SELF:_order == XTokenType.EQ
            SELF:Values:Add(value)
        ELSEIF SqlExpressionPlan.IsUnknown(SELF:_extremum) .OR. ;
               SqlExpressionPlan.CompareValues(value, SELF:_extremum, SELF:_order) == SqlTriState.True
            SELF:_extremum := value
        ENDIF
        RETURN TRUE

    INTERNAL METHOD Compare(candidate AS USUAL, op AS XTokenType, isAll AS LOGIC) AS SqlTriState
        VAR result := SqlExpressionPlan.CompareValues(candidate, SELF:_extremum, op)
        IF SELF:HasNull .AND. result == IIF(isAll, SqlTriState.True, SqlTriState.False)
            RETURN SqlTriState.Unknown
        ENDIF
        RETURN result

    INTERNAL METHOD Evaluate(candidate AS USUAL, negated AS LOGIC) AS SqlTriState
        IF SqlExpressionPlan.IsUnknown(candidate)
            RETURN SqlTriState.Unknown
        ENDIF
        RETURN SqlExpressionPlan.MembershipResult(SELF:Values:Contains(candidate), SELF:HasNull, negated)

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
        IF SELF:Values == NULL .AND. SELF:_type != 0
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
            RETURN kind == SELF:_type .AND. SqlEngine.IsMachineSqlCollation() .AND. ;
                (RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) .OR. value:ToString():Length == SELF:_width)
        END SWITCH
        RETURN SELF:_type == 0 .AND. SELF:HasNull
END CLASS

END NAMESPACE
