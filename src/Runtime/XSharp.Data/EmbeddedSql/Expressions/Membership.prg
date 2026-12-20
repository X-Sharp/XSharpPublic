//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

// Correlated keys are checked at binding time. For a prepared list we must
// also prove that every value and the current probe use hashable SQL equality.
INTERNAL SEALED CLASS SqlMembershipBucket
    INTERNAL INITONLY Values := HashSet<USUAL>{SqlEqualityValueComparer.Instance} AS HashSet<USUAL>
    INTERNAL HasNull AS LOGIC
    PRIVATE _type AS DWORD
    PRIVATE _width AS INT

    INTERNAL METHOD Add(value AS USUAL, validate := FALSE AS LOGIC) AS LOGIC
        IF SqlExpressionPlan.IsUnknown(value)
            SELF:HasNull := TRUE
            RETURN TRUE
        ENDIF
        IF validate
            IF SELF:Values:Count == 0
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
        SELF:Values:Add(value)
        RETURN TRUE

    INTERNAL METHOD Evaluate(candidate AS USUAL, negated AS LOGIC) AS SqlTriState
        IF SqlExpressionPlan.IsUnknown(candidate)
            RETURN SqlTriState.Unknown
        ENDIF
        RETURN SqlExpressionPlan.MembershipResult(SELF:Values:Contains(candidate), SELF:HasNull, negated)

    INTERNAL STATIC METHOD TryBuild(values AS IList<USUAL>) AS SqlMembershipBucket
        VAR bucket := SqlMembershipBucket{}
        FOREACH VAR value IN values
            IF !bucket:Add(value, TRUE)
                RETURN NULL
            ENDIF
        NEXT
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.MembershipHashPlans)
        RETURN bucket

    INTERNAL METHOD Compatible(value AS USUAL) AS LOGIC
        VAR kind := UsualType(value)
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
