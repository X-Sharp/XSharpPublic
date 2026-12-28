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

/// Three-valued SQL logic outcome.
INTERNAL ENUM SqlTriState
    MEMBER Unknown := -1
    MEMBER False := 0
    MEMBER True := 1
END ENUM

INTERNAL ENUM SqlExpressionPlanKind
    MEMBER Value := 0
    MEMBER Bool := 1
    MEMBER NotOp := 2
    MEMBER AndOp := 3
    MEMBER OrOp := 4
    MEMBER Compare := 5
    MEMBER Exists := 6
    MEMBER InOp := 7
    MEMBER Quantified := 8
    MEMBER IsNull := 9
    MEMBER FunctionCall := 10
    MEMBER Arithmetic := 11
    MEMBER Prefix := 12
    MEMBER LikeOp := 13
    MEMBER BetweenOp := 14
    MEMBER CastOp := 15
    MEMBER ContainsOp := 16
    MEMBER GroupKey := 17
    MEMBER AggregateRef := 18
    MEMBER FieldRef := 19
    MEMBER NullLiteral := 20
END ENUM

// Per-execution scratch. Reusing the expression never shares buffers with parsed syntax.
INTERNAL STRUCTURE SqlExpressionCache
    INTERNAL ListValues AS USUAL[]
    INTERNAL LiteralValues AS SqlScalarRows
    INTERNAL Membership AS SqlMembershipBucket
    INTERNAL MembershipProbes AS INT
END STRUCTURE

INTERNAL PARTIAL CLASS SqlExpressionPlan
    PRIVATE _cache AS SqlExpressionCache
    INTERNAL Kind AS SqlExpressionPlanKind
    INTERNAL Op AS XTokenType
    INTERNAL OperatorToken AS XToken
    INTERNAL Left AS SqlExpressionPlan
    INTERNAL Right AS SqlExpressionPlan
    INTERNAL ValueBlock AS CODEBLOCK
    INTERNAL ValueEvaluator AS CODEBLOCK
    INTERNAL Subquery AS SqlSubqueryExpressionContext
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL Items AS List<SqlExpressionPlan>
    INTERNAL FunctionToken AS XToken
    INTERNAL NullType AS STRING
    INTERNAL NullSourceWidth AS INT
    INTERNAL NullMode AS SqlFunctionNullMode
    INTERNAL CastField AS SqlFieldDefinition
    INTERNAL CastInput AS SqlFieldDefinition
    INTERNAL Negated AS LOGIC
    INTERNAL UseExactMembership AS LOGIC
    INTERNAL Source AS SqlExpressionContext
    INTERNAL GroupScope AS SqlGroupEvaluationScope
    INTERNAL SlotIndex AS INT
    INTERNAL Column AS SqlBoundColumn
    INTERNAL IsLiteral AS LOGIC
    INTERNAL ConstantArithmetic AS LOGIC
    INTERNAL ReuseList AS LOGIC
    INTERNAL LiteralList AS LOGIC
    PRIVATE _literalValue AS USUAL
    INTERNAL STATIC METHOD ForLiteral(value AS USUAL) AS SqlExpressionPlan
        RETURN SqlExpressionPlan{}{Kind := SqlExpressionPlanKind.Value, IsLiteral := TRUE, _literalValue := value}

    INTERNAL STATIC METHOD ForField(rdd AS IRdd, position AS DWORD, tableName := NULL AS STRING, ;
        nulls := NULL AS Dictionary<STRING,LOGIC>) AS SqlExpressionPlan
        VAR source := SqlBoundSource{}{Rdd := rdd, Name := tableName, Nulls := nulls}
        RETURN SqlExpressionPlan{}{Kind := SqlExpressionPlanKind.FieldRef, ;
            Column := SqlBoundColumn{}{Source := source, Position := position}}

    INTERNAL UseSqlComparison := TRUE AS LOGIC

    INTERNAL METHOD Value() AS USUAL
        IF SELF:Kind == SqlExpressionPlanKind.FieldRef
            RETURN SELF:Column:Read()
        ELSEIF SELF:Kind == SqlExpressionPlanKind.GroupKey
            RETURN SELF:GroupScope:CurrentGroup:KeyValues[SELF:SlotIndex]
        ELSEIF SELF:Kind == SqlExpressionPlanKind.AggregateRef
            RETURN SELF:GroupScope:CurrentGroup:Value(SELF:SlotIndex, SELF:Op)
        ENDIF
        IF SELF:Subquery != NULL .AND. SELF:Subquery:IsScalar()
            VAR scalarValue := SELF:GetScalarValue()
            IF IsNil(scalarValue)
                RETURN SqlValue.NullValue
            ENDIF
            RETURN scalarValue
        ENDIF
        IF SELF:IsLiteral .AND. SELF:ValueBlock == NULL
            RETURN SELF:_literalValue
        ENDIF
        IF SELF:ValueBlock != NULL
            VAR result := SELF:ValueBlock:Eval()
            // Outside FoxPro the macro compiler returns NIL for database NULLs.
            IF IsNil(result) .AND. RuntimeState.Dialect != XSharpDialect.FoxPro
                result := SqlValue.NullValue
            ENDIF
            IF SELF:IsLiteral
                SELF:_literalValue := result
                SELF:ValueBlock := NULL
            ENDIF
            RETURN result
        ENDIF
        SWITCH SELF:Kind
        CASE SqlExpressionPlanKind.NullLiteral
            RETURN SqlValue.NullValue
        CASE SqlExpressionPlanKind.Compare
        CASE SqlExpressionPlanKind.InOp
        CASE SqlExpressionPlanKind.NotOp
        CASE SqlExpressionPlanKind.AndOp
        CASE SqlExpressionPlanKind.OrOp
        CASE SqlExpressionPlanKind.Exists
        CASE SqlExpressionPlanKind.Quantified
        CASE SqlExpressionPlanKind.LikeOp
        CASE SqlExpressionPlanKind.BetweenOp
        CASE SqlExpressionPlanKind.ContainsOp
            RETURN StateValue(SELF:Evaluate())
        CASE SqlExpressionPlanKind.IsNull
            LOCAL isNullVal := IsUnknown(SELF:Left:Value()) AS LOGIC
            RETURN IIF(SELF:Negated, !isNullVal, isNullVal)
        CASE SqlExpressionPlanKind.CastOp
            RETURN SELF:EvaluateCast()
        CASE SqlExpressionPlanKind.FunctionCall
            RETURN SELF:EvaluateFunction()
        CASE SqlExpressionPlanKind.Arithmetic
        CASE SqlExpressionPlanKind.Prefix
            RETURN SELF:EvaluateMacroOperation()
        END SWITCH
        RETURN NIL

    INTERNAL STATIC METHOD IsUnknown(value AS USUAL) AS LOGIC
        RETURN SqlValue.IsUnknown(value)

    INTERNAL STATIC METHOD StateValue(state AS SqlTriState) AS USUAL
        IF state == SqlTriState.Unknown
            RETURN SqlValue.NullValue
        ENDIF
        RETURN state == SqlTriState.True

    // Validate the projected value even on an empty scan. Nested casts
    // remain subject to the evaluation order of their enclosing expression.
    INTERNAL METHOD ValidateProjection() AS VOID
        IF SELF:Kind == SqlExpressionPlanKind.CastOp .AND. SELF:CastInput != NULL
            ValidateCastTypes(SELF:CastInput:TypeCode, SELF:CastField:TypeCode)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ValidateCastTypes(input AS STRING, target AS STRING) AS VOID
        IF ((input == "D" .OR. input == "T") .AND. (target == "L" .OR. SqlKeySemantics.IsNumeric(target))) .OR. ;
           ((target == "D" .OR. target == "T") .AND. (input == "L" .OR. SqlKeySemantics.IsNumeric(input)))
            THROW UnsupportedCast()
        ENDIF
        RETURN

    PRIVATE STATIC METHOD UnsupportedCast() AS Error
        RETURN SqlErrors.Create(SqlErrorCode.UnsupportedConversion, "Type conversion is not supported.")

    PRIVATE METHOD EvaluateCast() AS USUAL
        VAR rawValue := SELF:Left:Value()
        VAR spec := (SqlCastExpressionContext)SELF:Source
        IF IsUnknown(rawValue)
            SELF:ValidateProjection()
            IF spec:Nullable:HasValue .AND. !spec:Nullable:Value
                THROW SqlErrors.Create(SqlErrorCode.CastDoesNotAcceptNull, "CAST expression does not accept NULL values")
            ENDIF
            RETURN SqlValue.NullValue
        ENDIF
        SWITCH spec:TargetTypeToken
        CASE XTokenType.TYPE_CHAR
        CASE XTokenType.TYPE_VARCHAR
            VAR text := SqlCastConversion.CastText(rawValue, SELF:CastInput, SELF:ConstantArithmetic)
            VAR width := SELF:CastField:Width
            IF text:Length > width
                RETURN text:Substring(0, width)
            ELSEIF text:Length < width .AND. spec:TargetTypeToken == XTokenType.TYPE_CHAR
                RETURN text:PadRight(width)
            ENDIF
            RETURN text
        CASE XTokenType.TYPE_MEMO
            RETURN SqlCastConversion.CastText(rawValue, SELF:CastInput, SELF:ConstantArithmetic)
        CASE XTokenType.TYPE_DATE
        CASE XTokenType.TYPE_DATETIME
            VAR withTime := spec:TargetTypeToken == XTokenType.TYPE_DATETIME
            IF rawValue:IsDate
                VAR day := (DATE)rawValue
                IF !withTime
                    RETURN day
                ENDIF
                RETURN IIF(day:IsEmpty, DateTime.MinValue, (DateTime)day)
            ENDIF
            IF !rawValue:IsDateTime .AND. !IsTextType(UsualType(rawValue))
                THROW UnsupportedCast()
            ENDIF
            VAR stamp := IIF(rawValue:IsDateTime, (DateTime)rawValue, SqlDateConversion.ParseSqlDate(rawValue:ToString(), withTime))
            IF withTime
                RETURN stamp
            ENDIF
            RETURN DATE{stamp}
        END SWITCH
        IF rawValue:IsDate .OR. rawValue:IsDateTime
            THROW UnsupportedCast()
        ENDIF
        IF spec:TargetTypeToken == XTokenType.TYPE_LOGICAL
            IF rawValue:IsLogic
                RETURN rawValue
            ELSEIF rawValue:IsNumeric
                RETURN Convert.ToDouble(rawValue:Value) != 0.0
            ENDIF
            VAR flag := rawValue:ToString()
            RETURN flag:Length == 0 .OR. flag:StartsWith("T", StringComparison.OrdinalIgnoreCase) .OR. ;
                flag:StartsWith("Y", StringComparison.OrdinalIgnoreCase) .OR. flag:StartsWith(".T.", StringComparison.OrdinalIgnoreCase)
        ENDIF
        VAR money := spec:TargetTypeToken == XTokenType.TYPE_CURRENCY
        IF IsTextType(UsualType(rawValue))
            rawValue := SqlCastConversion.CastNumber(rawValue:ToString(), money)
        ENDIF
        IF money
            RETURN SqlCurrency.FromNumber(rawValue)
        ENDIF
        VAR number := Convert.ToDouble(rawValue:Value, System.Globalization.CultureInfo.InvariantCulture)
        IF spec:TargetTypeToken == XTokenType.TYPE_INTEGER
            RETURN Convert.ToInt32(Math.Truncate(number))
        ENDIF
        // N, F and B apply the target scale on projection, after arithmetic and predicates.
        RETURN number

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
