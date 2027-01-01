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
    PRIVATE STATIC METHOD IsMixedMembership(candidate AS USUAL, result AS SqlSubqueryResult) AS LOGIC
        VAR code := result?:MembershipType
        IF code == NULL .OR. IsUnknown(candidate)
            RETURN FALSE
        ENDIF
        IF (candidate:IsNumeric .AND. SqlKeySemantics.IsNumeric(code)) .OR. ;
           (SqlValue.IsTextType(UsualType(candidate)) .AND. "CVM":Contains(code)) .OR. ;
           ("DT":Contains(ValType(candidate)) .AND. "DT":Contains(code)) .OR. ValType(candidate) == code
            RETURN TRUE
        ENDIF
        THROW SqlErrors.Create(SqlErrorCode.OperatorOperandMismatch, "Operator/operand type mismatch")

    PRIVATE METHOD MembershipState(candidate AS USUAL, values AS IList<USUAL>, reusable AS LOGIC, mixed := FALSE AS LOGIC) AS SqlTriState
        // A dynamic IN list supplies each operand only when comparison reaches it.
        VAR count := IIF(values == NULL, SELF:Items:Count, values:Count)
        IF count == 0
            RETURN IIF(SELF:Negated, SqlTriState.True, SqlTriState.False)
        ENDIF
        VAR hasNull := IsUnknown(candidate)
        IF hasNull .AND. values != NULL
            RETURN SqlTriState.Unknown
        ENDIF
        IF reusable .AND. !SELF:UseExactMembership
            VAR bucket := SELF:_cache:MembershipLookup(candidate, values)
            IF bucket != NULL
                RETURN bucket:Evaluate(candidate, SELF:Negated)
            ENDIF
        ENDIF
        FOR VAR i := 0 TO count - 1
            VAR value := IIF(values == NULL, SELF:Items[i]:Value(), values[i])
            IF IsUnknown(value)
                hasNull := TRUE
            ELSEIF CompareValues(candidate, value, XTokenType.EQ, TRUE, SELF:UseExactMembership, mixed) == SqlTriState.True
                RETURN MembershipResult(TRUE, hasNull, SELF:Negated)
            ENDIF
        NEXT
        RETURN MembershipResult(FALSE, hasNull, SELF:Negated)

    INTERNAL STATIC METHOD MembershipResult(found AS LOGIC, hasNull AS LOGIC, negated AS LOGIC) AS SqlTriState
        IF found
            RETURN IIF(negated, SqlTriState.False, SqlTriState.True)
        ENDIF
        IF hasNull
            RETURN SqlTriState.Unknown
        ENDIF
        RETURN IIF(negated, SqlTriState.True, SqlTriState.False)

    PRIVATE METHOD EvaluateMembership() AS SqlTriState
        VAR candidate := SELF:Left:Value()
        IF SELF:Subquery != NULL
            VAR inResult := SELF:SubqueryResults?:GetRequired(SELF:Subquery, "IN")
            IF inResult == NULL
                RETURN SELF:MembershipState(candidate, SELF:Subquery:Values, FALSE)
            ENDIF
            IF inResult:Strategy:InEvaluator != NULL
                RETURN inResult:Strategy:InEvaluator:Evaluate(candidate, SELF:Negated)
            ENDIF
            RETURN SELF:MembershipState(candidate, inResult:Values, inResult:StaticValues, IsMixedMembership(candidate, inResult))
        ENDIF
        // INLIST evaluates its arguments eagerly. Literal-only SQL lists
        // can still share a complete buffer and the membership index.
        IF !SELF:UseExactMembership .AND. !SELF:LiteralList
            RETURN SELF:MembershipState(candidate, NULL, FALSE)
        ENDIF
        IF SELF:LiteralList
            VAR reusable := SELF:SubqueryResults?:StableSelect == TRUE
            VAR literals := SELF:_cache:LiteralValues(SELF:Items, reusable .AND. SqlTemporaryStorage.SpillEnabled)
            RETURN SELF:MembershipState(candidate, literals, reusable)
        ENDIF
        VAR values := SELF:_cache:TakeArguments(SELF:Items:Count)
        FOR LOCAL i := 0 AS INT TO SELF:Items:Count - 1
            values[i + 1] := SELF:Items[i]:Value()
        NEXT
        VAR membership := SELF:MembershipState(candidate, values, FALSE)
        IF SELF:ReuseArguments
            SELF:_cache:ReturnArguments(values)
        ENDIF
        RETURN membership

    PRIVATE METHOD EvaluateQuantified() AS SqlTriState
        VAR leftValue := SELF:Left:Value()
        LOCAL hasUnknown := FALSE AS LOGIC
        LOCAL isAll := SELF:Subquery:LeadingToken:Type == XTokenType.ALL AS LOGIC
        VAR result := SELF:SubqueryResults?:GetRequired(SELF:Subquery, "Quantified")
        VAR mixed := IsMixedMembership(leftValue, result)
        VAR membershipOp := SELF:Op == IIF(isAll, XTokenType.NEQ, XTokenType.EQ)
        LOCAL remaining := 0 AS INT
        VAR order := XTokenType.EQ
        LOCAL operands := IIF(result != NULL, result:Values, SELF:Subquery:Values) AS IEnumerable<USUAL>
        IF result?:Strategy:InEvaluator != NULL
            IF membershipOp .OR. (isAll .AND. SELF:Op == XTokenType.POUND)
                RETURN result:Strategy:InEvaluator:Evaluate(leftValue, isAll)
            ENDIF
            IF !result:Strategy:Quantified:TryGetBucket(OUT VAR bucket)
                RETURN IIF(isAll, SqlTriState.True, SqlTriState.False)
            ENDIF
            operands := bucket:MultipleValues
            IF operands == NULL
                RETURN bucket:Compare(leftValue, SELF:Op, isAll)
            ENDIF
            hasUnknown := bucket:HasNull
        ELSEIF result != NULL .AND. result:StaticValues .AND. membershipOp
            VAR lookup := SELF:_cache:MembershipLookup(leftValue, result:Values)
            IF lookup != NULL
                RETURN lookup:Evaluate(leftValue, isAll)
            ENDIF
        ELSEIF result != NULL .AND. result:StaticValues
            VAR cached := SELF:_cache:PrepareExtremum(leftValue, result:Values:Count, SELF:Op, isAll, OUT order, OUT remaining)
            IF cached != NULL
                RETURN cached:Compare(leftValue, SELF:Op, isAll)
            ENDIF
        ENDIF
        FOREACH VAR rightValue IN operands
            remaining--
            IF remaining == 0
                VAR summary := SELF:_cache:MembershipLookup(leftValue, result:Values, order)
                IF summary != NULL
                    RETURN summary:Compare(leftValue, SELF:Op, isAll)
                ENDIF
            ENDIF
            VAR comparison := CompareValues(leftValue, rightValue, SELF:Op, TRUE, FALSE, mixed)
            IF comparison == SqlTriState.Unknown
                hasUnknown := TRUE
                LOOP
            ENDIF
            IF isAll .AND. comparison == SqlTriState.False
                RETURN SqlTriState.False
            ELSEIF !isAll .AND. comparison == SqlTriState.True
                RETURN SqlTriState.True
            ENDIF
        NEXT
        IF hasUnknown
            RETURN SqlTriState.Unknown
        ENDIF
        RETURN IIF(isAll, SqlTriState.True, SqlTriState.False)
END CLASS

END NAMESPACE
