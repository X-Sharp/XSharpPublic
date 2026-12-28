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
    INTERNAL STATIC METHOD LogicalError(code AS SqlErrorCode) AS Error
        LOCAL message := "SQL: WHERE clause is invalid" AS STRING
        IF code == SqlErrorCode.InvalidFunctionArgument
            message := "Function argument value, type, or count is invalid"
        ELSEIF code == SqlErrorCode.DataTypeMismatch
            message := "Data type mismatch"
        ENDIF
        RETURN SqlErrors.Create(code, message)

    INTERNAL METHOD Matches() AS LOGIC
        RETURN SELF:Evaluate() == SqlTriState.True

    INTERNAL METHOD Evaluate(invalidCode := SqlErrorCode.InvalidWhereClause AS SqlErrorCode) AS SqlTriState
        SWITCH SELF:Kind
        CASE SqlExpressionPlanKind.NotOp
            VAR state := SELF:Left:Evaluate(SqlErrorCode.DataTypeMismatch)
            IF state == SqlTriState.Unknown
                RETURN SqlTriState.Unknown
            ENDIF
            RETURN IIF(state == SqlTriState.True, SqlTriState.False, SqlTriState.True)
        CASE SqlExpressionPlanKind.AndOp
            VAR leftState := SELF:Left:Evaluate(SqlErrorCode.InvalidFunctionArgument)
            IF leftState == SqlTriState.False
                RETURN SqlTriState.False
            ENDIF
            VAR rightState := SELF:Right:Evaluate(SqlErrorCode.InvalidFunctionArgument)
            IF rightState == SqlTriState.False
                RETURN SqlTriState.False
            ENDIF
            RETURN IIF(leftState == SqlTriState.Unknown .OR. rightState == SqlTriState.Unknown, ;
                SqlTriState.Unknown, SqlTriState.True)
        CASE SqlExpressionPlanKind.OrOp
            VAR leftOrState := SELF:Left:Evaluate(SqlErrorCode.InvalidFunctionArgument)
            IF leftOrState == SqlTriState.True
                RETURN SqlTriState.True
            ENDIF
            VAR rightOrState := SELF:Right:Evaluate(SqlErrorCode.InvalidFunctionArgument)
            IF rightOrState == SqlTriState.True
                RETURN SqlTriState.True
            ENDIF
            RETURN IIF(leftOrState == SqlTriState.Unknown .OR. rightOrState == SqlTriState.Unknown, ;
                SqlTriState.Unknown, SqlTriState.False)
        CASE SqlExpressionPlanKind.Exists
            RETURN IIF(SELF:GetExistsHasRows(), SqlTriState.True, SqlTriState.False)
        CASE SqlExpressionPlanKind.Compare
            RETURN CompareValues(SELF:Left:Value(), SELF:Right:Value(), SELF:Op, SELF:UseSqlComparison)
        CASE SqlExpressionPlanKind.InOp
            RETURN SELF:EvaluateMembership()
        CASE SqlExpressionPlanKind.ContainsOp
        CASE SqlExpressionPlanKind.LikeOp
            VAR textValue := SELF:Left:Value()
            VAR patternValue := SELF:Right:Value()
            LOCAL escapeChar := c'\0' AS CHAR
            IF SELF:Items != NULL
                VAR escapeValue := SELF:Items[0]:Value()
                IF IsUnknown(escapeValue) .OR. !SELF:Items[0]:IsTextOperand(escapeValue)
                    THROW LogicalError(SqlErrorCode.InvalidFunctionArgument)
                ENDIF
                VAR escapeText := escapeValue:ToString()
                IF escapeText:Length > 0 .AND. escapeText[0] != c'%' .AND. escapeText[0] != c'_'
                    escapeChar := escapeText[0]
                ENDIF
            ENDIF
            IF SELF:Left:Kind == SqlExpressionPlanKind.NullLiteral .OR. SELF:Right:Kind == SqlExpressionPlanKind.NullLiteral
                THROW LogicalError(invalidCode)
            ENDIF
            IF !SELF:Left:IsTextOperand(textValue) .OR. !SELF:Right:IsTextOperand(patternValue)
                THROW LogicalError(SqlErrorCode.InvalidFunctionArgument)
            ENDIF
            IF IsUnknown(textValue) .OR. IsUnknown(patternValue)
                RETURN SqlTriState.Unknown
            ENDIF
            VAR text := textValue:ToString()
            VAR pattern := patternValue:ToString()
            IF SELF:Kind == SqlExpressionPlanKind.ContainsOp
                RETURN IIF(text:Length > 0 .AND. pattern:Contains(text), SqlTriState.True, SqlTriState.False)
            ENDIF
            VAR likeMatched := SqlLikeMatch(text, pattern, escapeChar)
            IF SELF:Negated
                likeMatched := !likeMatched
            ENDIF
            RETURN IIF(likeMatched, SqlTriState.True, SqlTriState.False)
        CASE SqlExpressionPlanKind.BetweenOp
            VAR betweenVal := SELF:Left:Value()
            VAR lowerVal := SELF:Items[0]:Value()
            VAR upperVal := SELF:Items[1]:Value()
            VAR geState := CompareRangeBound(betweenVal, lowerVal, XTokenType.GTE)
            VAR leState := CompareRangeBound(betweenVal, upperVal, XTokenType.LTE)
            LOCAL inRange AS SqlTriState
            IF geState == SqlTriState.False .OR. leState == SqlTriState.False
                inRange := SqlTriState.False
            ELSEIF geState == SqlTriState.Unknown .OR. leState == SqlTriState.Unknown
                inRange := SqlTriState.Unknown
            ELSE
                inRange := SqlTriState.True
            ENDIF
            IF !SELF:Negated .OR. inRange == SqlTriState.Unknown
                RETURN inRange
            ENDIF
            RETURN IIF(inRange == SqlTriState.True, SqlTriState.False, SqlTriState.True)
        CASE SqlExpressionPlanKind.Quantified
            RETURN SELF:EvaluateQuantified()
        CASE SqlExpressionPlanKind.NullLiteral
        CASE SqlExpressionPlanKind.Bool
        CASE SqlExpressionPlanKind.CastOp
        CASE SqlExpressionPlanKind.Value
        CASE SqlExpressionPlanKind.FunctionCall
        CASE SqlExpressionPlanKind.Arithmetic
        CASE SqlExpressionPlanKind.Prefix
        CASE SqlExpressionPlanKind.GroupKey
        CASE SqlExpressionPlanKind.AggregateRef
        CASE SqlExpressionPlanKind.FieldRef
            VAR boolValue := SELF:Value()
            IF IsUnknown(boolValue)
                RETURN SqlTriState.Unknown
            ENDIF
            IF UsualType(boolValue) != __UsualType.Logic
                THROW LogicalError(invalidCode)
            ENDIF
            RETURN IIF((LOGIC)boolValue, SqlTriState.True, SqlTriState.False)
        CASE SqlExpressionPlanKind.IsNull
            LOCAL isNullResult := IsUnknown(SELF:Left:Value()) AS LOGIC
            IF SELF:Negated
                isNullResult := !isNullResult
            ENDIF
            RETURN IIF(isNullResult, SqlTriState.True, SqlTriState.False)
        END SWITCH
        THROW Error{"Unsupported SQL predicate"}
END CLASS

END NAMESPACE
