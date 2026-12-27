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

INTERNAL CLASS SqlExpressionPlan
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
    INTERNAL FieldTable AS STRING
    INTERNAL FieldRdd AS IRdd
    INTERNAL FieldPosition AS DWORD
    INTERNAL NullExtendedTables AS Dictionary<STRING,LOGIC>
    INTERNAL IsLiteral AS LOGIC
    INTERNAL ConstantArithmetic AS LOGIC
    INTERNAL ReuseList AS LOGIC
    INTERNAL LiteralList AS LOGIC
    PRIVATE _literalValue AS USUAL
    PRIVATE _listValues AS USUAL[]
    PRIVATE _literalValues AS SqlScalarRows
    PRIVATE _membership AS SqlMembershipBucket
    PRIVATE _membershipProbes AS INT

    INTERNAL STATIC METHOD ForLiteral(value AS USUAL) AS SqlExpressionPlan
        RETURN SqlExpressionPlan{}{Kind := SqlExpressionPlanKind.Value, IsLiteral := TRUE, _literalValue := value}

    INTERNAL STATIC METHOD ForField(rdd AS IRdd, position AS DWORD) AS SqlExpressionPlan
        RETURN SqlExpressionPlan{}{Kind := SqlExpressionPlanKind.FieldRef, FieldRdd := rdd, FieldPosition := position}

    INTERNAL UseSqlComparison := TRUE AS LOGIC

    INTERNAL METHOD Value() AS USUAL
        IF SELF:Kind == SqlExpressionPlanKind.FieldRef
            IF SELF:NullExtendedTables != NULL .AND. ;
               SELF:NullExtendedTables:TryGetValue(SELF:FieldTable, OUT VAR isNullExtended) .AND. isNullExtended
                RETURN SqlValue.NullValue
            ENDIF
            RETURN SqlValue.FromField(SELF:FieldRdd:GetValue((INT)SELF:FieldPosition))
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

    PRIVATE METHOD GetScalarValue() AS USUAL
        IF SELF:SubqueryResults != NULL
            VAR result := SELF:SubqueryResults:GetRequired(SELF:Subquery, "Scalar")
            IF result:ScalarEvaluator != NULL
                RETURN result:ScalarEvaluator:Evaluate()
            ENDIF
            RETURN result:Value
        ENDIF
        RETURN SELF:Subquery:Value

    PRIVATE METHOD GetExistsHasRows() AS LOGIC
        IF SELF:SubqueryResults != NULL
            VAR result := SELF:SubqueryResults:GetRequired(SELF:Subquery, "EXISTS")
            IF result:ExistsEvaluator != NULL
                RETURN result:ExistsEvaluator:HasRows()
            ENDIF
            RETURN result:HasRows
        ENDIF
        RETURN SELF:Subquery:HasRows

    // Delay allocation until the second probe. One-row and highly selective
    // queries often consume a prepared list only once.
    PRIVATE METHOD MembershipLookup(candidate AS USUAL, values AS IList<USUAL>, ;
        order := XTokenType.EQ AS XTokenType) AS SqlMembershipBucket
        IF values:Count < 16 .OR. IsUnknown(candidate)
            RETURN NULL
        ENDIF
        IF SELF:_membershipProbes < 2
            SELF:_membershipProbes++
            IF SELF:_membershipProbes == 2
                TRY
                    SELF:_membership := SqlMembershipBucket.TryBuild(values, order)
                CATCH AS SqlSpillException
                    // The complete operand list is still available for linear comparison.
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashFallbacks)
                END TRY
            ENDIF
        ENDIF
        RETURN IIF(SELF:_membership != NULL .AND. SELF:_membership:Compatible(candidate), SELF:_membership, NULL)

    INTERNAL STATIC METHOD IsUnknown(value AS USUAL) AS LOGIC
        RETURN SqlValue.IsUnknown(value)

    INTERNAL STATIC METHOD StateValue(state AS SqlTriState) AS USUAL
        IF state == SqlTriState.Unknown
            RETURN SqlValue.NullValue
        ENDIF
        RETURN state == SqlTriState.True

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

    PRIVATE STATIC METHOD IsMixedMembership(candidate AS USUAL, result AS SqlSubqueryResult) AS LOGIC
        VAR code := result?:MembershipType
        IF code == NULL .OR. IsUnknown(candidate)
            RETURN FALSE
        ENDIF
        IF (candidate:IsNumeric .AND. SqlKeySemantics.IsNumeric(code)) .OR. ;
           (IsTextType(UsualType(candidate)) .AND. "CVM":Contains(code)) .OR. ;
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
            VAR bucket := SELF:MembershipLookup(candidate, values)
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
            VAR text := SqlEngine.CastText(rawValue, SELF:CastInput, SELF:ConstantArithmetic)
            VAR width := SELF:CastField:Width
            IF text:Length > width
                RETURN text:Substring(0, width)
            ELSEIF text:Length < width .AND. spec:TargetTypeToken == XTokenType.TYPE_CHAR
                RETURN text:PadRight(width)
            ENDIF
            RETURN text
        CASE XTokenType.TYPE_MEMO
            RETURN SqlEngine.CastText(rawValue, SELF:CastInput, SELF:ConstantArithmetic)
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
            VAR stamp := IIF(rawValue:IsDateTime, (DateTime)rawValue, SqlEngine.ParseSqlDate(rawValue:ToString(), withTime))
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
            rawValue := SqlEngine.CastNumber(rawValue:ToString(), money)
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

    PRIVATE STATIC METHOD IsBlankValue(value AS USUAL) AS LOGIC
        SWITCH UsualType(value)
        CASE __UsualType.String
        CASE __UsualType.Memo
            // Unlike EMPTY, ISBLANK accepts only ordinary spaces.
            FOREACH VAR ch IN value:ToString()
                IF ch != c' '
                    RETURN FALSE
                ENDIF
            NEXT
            RETURN TRUE
        CASE __UsualType.Date
        CASE __UsualType.DateTime
            RETURN Empty(value)
        END SWITCH
        RETURN FALSE

    INTERNAL STATIC METHOD UseFallback(token AS XTokenType, value AS USUAL) AS LOGIC
        IF IsUnknown(value)
            RETURN token == XTokenType.FN_NVL
        ENDIF
        RETURN token == XTokenType.FN_EVL .AND. Empty(value)

    // Keep a reused buffer private until evaluation succeeds, even on reentry.
    PRIVATE METHOD TakeArguments() AS USUAL[]
        VAR values := SELF:_listValues
        IF values == NULL
            RETURN USUAL[]{SELF:Items:Count}
        ENDIF
        SELF:_listValues := NULL
        RETURN values

    PRIVATE METHOD EvaluateFunction() AS USUAL
        IF SELF:FunctionToken == NULL
            THROW Error{"SQL function expression has no function token"}
        ENDIF
        SWITCH SELF:FunctionToken:Type
        CASE XTokenType.FN_IIF
        CASE XTokenType.FN_ICASE
            // Only the selected result is evaluated. NULL conditions fall through.
            FOR VAR i := 0 TO SELF:Items:Count - 2 STEP 2
                IF SELF:Items[i]:Evaluate(SqlErrorCode.InvalidFunctionArgument) == SqlTriState.True
                    RETURN SELF:Items[i + 1]:Value()
                ENDIF
            NEXT
            IF SELF:Items:Count % 2 == 1
                RETURN SELF:Items[SELF:Items:Count - 1]:Value()
            ENDIF
            RETURN SqlValue.NullValue
        CASE XTokenType.FN_NVL
        CASE XTokenType.FN_EVL
            // Both arguments are evaluated once, even when the first is returned.
            VAR original := SELF:Items[0]:Value()
            VAR fallback := SELF:Items[1]:Value()
            RETURN IIF(UseFallback(SELF:FunctionToken:Type, original), fallback, original)
        CASE XTokenType.FN_ISBLANK
            RETURN IsBlankValue(SELF:Items[0]:Value())
        CASE XTokenType.FN_VARTYPE
            VAR value := SELF:Items[0]:Value()
            IF SELF:Items:Count == 2
                VAR declared := SELF:Items[1]:Value()
                IF UsualType(declared) != __UsualType.Logic
                    THROW LogicalError(SqlErrorCode.InvalidFunctionArgument)
                ENDIF
                IF (LOGIC)declared .AND. IsUnknown(value)
                    RETURN SELF:NullType
                ENDIF
            ENDIF
            IF IsUnknown(value)
                RETURN "X"
            ENDIF
            RETURN IIF(UsualType(value) == __UsualType.Memo, "C", ValType(value))
        CASE XTokenType.FN_DTOT
        CASE XTokenType.FN_TTOD
            VAR argument := SELF:Items[0]:Value()
            IF IsUnknown(argument)
                RETURN SqlValue.NullValue
            ENDIF
            IF SELF:FunctionToken:Type == XTokenType.FN_DTOT
                RETURN (System.DateTime)((DATE)argument)
            ENDIF
            RETURN (DATE)((System.DateTime)argument)
        CASE XTokenType.FN_ROUND
            VAR number := SELF:Items[0]:Value()
            VAR places := SELF:Items[1]:Value()
            IF IsUnknown(number) .OR. IsUnknown(places)
                RETURN SqlValue.NullValue
            ENDIF
            RETURN Round(number, (INT)places)
        END SWITCH
        VAR arguments := SELF:TakeArguments()
        VAR hasNull := FALSE
        FOR VAR i := 1 TO arguments:Length
            arguments[i] := SELF:Items[i - 1]:Value()
            IF SELF:NullMode != SqlFunctionNullMode.PassThrough .AND. IsUnknown(arguments[i])
                arguments[i] := SqlValue.NullValue
                hasNull := TRUE
            ENDIF
        NEXT
        IF hasNull
            IF SELF:NullMode == SqlFunctionNullMode.Propagate
                RETURN SqlValue.NullValue
            ENDIF
            SqlVfpDialectEvaluator.ValidateNullDimensions(SELF, arguments)
        ENDIF
        TRY
            IF SELF:ValueEvaluator != NULL
                VAR result := SELF:ValueEvaluator:Eval(arguments)
                IF SELF:ReuseList
                    SELF:_listValues := arguments
                ENDIF
                RETURN result
            ENDIF
            RETURN SELF:EvaluateUnboundFunction(arguments)
        CATCH failure AS Exception WHEN SELF:NullMode != SqlFunctionNullMode.Runtime .AND. ;
            RuntimeState.Dialect == XSharpDialect.FoxPro .AND. !SqlErrors.IsFatalOrStorageException(failure)
            FOR VAR i := 1 TO arguments:Length
                VAR accepted := SqlFunctionInference.ArgumentTypes(SELF:FunctionToken:Type, i - 1)
                IF accepted != NULL .AND. !IsUnknown(arguments[i])
                    SqlFunctionInference.ValidateArgument(accepted, ValType(arguments[i]))
                ENDIF
            NEXT
            THROW
        END TRY

    // SQL NULL semantics must not depend on the caller's macro compiler options.
    INTERNAL PROPERTY FunctionName AS STRING
        GET
            IF SELF:NullMode == SqlFunctionNullMode.Runtime
                SWITCH SELF:FunctionToken:Type
                CASE XTokenType.FN_STR
                    RETURN "XSharp.VFP.Functions.StrNullable"
                CASE XTokenType.FN_PADL
                    RETURN "XSharp.VFP.Functions.PadLNullable"
                CASE XTokenType.FN_PADR
                    RETURN "XSharp.VFP.Functions.PadRNullable"
                CASE XTokenType.FN_PADC
                    RETURN "XSharp.VFP.Functions.PadCNullable"
                END SWITCH
            ENDIF
            RETURN SELF:FunctionToken:Text
        END GET
    END PROPERTY

    PRIVATE METHOD EvaluateUnboundFunction(arguments AS USUAL[]) AS USUAL
        IF SELF:Items:Count == 1 .AND. SqlAggregateState.IsSupported(SELF:FunctionToken:Type)
            THROW SqlErrors.Create(SqlErrorCode.FileNotFound, "Function '" + SELF:FunctionToken:Text + "' is not found.")
        ENDIF
        VAR source := StringBuilder{}
        source:Append(SELF:FunctionName)
        source:Append("(")
        FOR LOCAL argumentIndex := 0 AS INT TO SELF:Items:Count - 1
            IF argumentIndex > 0
                source:Append(", ")
            ENDIF
            SqlExpressionContext.AppendLiteralValue(source, arguments[argumentIndex + 1])
        NEXT
        source:Append(")")
        LOCAL functionSource := source:ToString() AS STRING
        LOCAL functionEvalBlock := MCompile(functionSource) AS CODEBLOCK
        IF functionEvalBlock == NULL
            THROW Error{"Could not compile SQL function call: " + functionSource}
        ENDIF
        RETURN functionEvalBlock:Eval()

    PRIVATE METHOD EvaluateMacroOperation() AS USUAL
        VAR unary := SELF:Kind == SqlExpressionPlanKind.Prefix
        VAR arguments := USUAL[]{IIF(unary, 1, 2)}
        arguments[1] := SELF:Left:Value()
        IF !unary
            arguments[2] := SELF:Right:Value()
        ENDIF
        IF IsUnknown(arguments[1]) .OR. (!unary .AND. IsUnknown(arguments[2]))
            RETURN SqlValue.NullValue
        ENDIF
        IF !unary .AND. (arguments[1]:IsCurrency .OR. arguments[2]:IsCurrency) .AND. ;
           arguments[1]:IsNumeric .AND. arguments[2]:IsNumeric
            SWITCH SELF:OperatorToken:Type
            CASE XTokenType.PLUS
            CASE XTokenType.MINUS
            CASE XTokenType.MULT
            CASE XTokenType.DIV
                RETURN SqlCurrency.Calculate(arguments[1], arguments[2], SELF:OperatorToken:Type)
            END SWITCH
        ENDIF
        IF SELF:ValueEvaluator != NULL
            RETURN SELF:ValueEvaluator:Eval(arguments)
        ENDIF
        VAR source := StringBuilder{}
        IF !unary
            SqlExpressionContext.AppendLiteralValue(source, arguments[1])
        ENDIF
        source:Append(SELF:OperatorToken:Text)
        SqlExpressionContext.AppendLiteralValue(source, arguments[arguments:Length])
        LOCAL expressionSource := source:ToString() AS STRING
        LOCAL operationEvalBlock := MCompile(expressionSource) AS CODEBLOCK
        IF operationEvalBlock == NULL
            THROW Error{"Could not compile SQL expression: " + expressionSource}
        ENDIF
        RETURN operationEvalBlock:Eval()

    INTERNAL STATIC METHOD LogicalError(code AS SqlErrorCode) AS Error
        LOCAL message := "SQL: WHERE clause is invalid" AS STRING
        IF code == SqlErrorCode.InvalidFunctionArgument
            message := "Function argument value, type, or count is invalid"
        ELSEIF code == SqlErrorCode.DataTypeMismatch
            message := "Data type mismatch"
        ENDIF
        RETURN SqlErrors.Create(code, message)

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
            VAR candidate := SELF:Left:Value()
            IF SELF:Subquery != NULL
                VAR inResult := SELF:SubqueryResults?:GetRequired(SELF:Subquery, "IN")
                IF inResult == NULL
                    RETURN SELF:MembershipState(candidate, SELF:Subquery:Values, FALSE)
                ENDIF
                IF inResult:InEvaluator != NULL
                    RETURN inResult:InEvaluator:Evaluate(candidate, SELF:Negated)
                ENDIF
                RETURN SELF:MembershipState(candidate, inResult:Values, inResult:StaticValues, IsMixedMembership(candidate, inResult))
            ENDIF
            // INLIST evaluates its arguments eagerly. Literal-only SQL lists
            // can still share a complete buffer and the membership index.
            IF !SELF:UseExactMembership .AND. !SELF:LiteralList
                RETURN SELF:MembershipState(candidate, NULL, FALSE)
            ENDIF
            VAR reusable := SELF:LiteralList .AND. SELF:SubqueryResults?:StableSelect == TRUE
            IF reusable .AND. SELF:ReuseList .AND. SqlTemporaryStorage.SpillEnabled
                IF SELF:_literalValues == NULL
                    VAR literals := SqlScalarRows{}
                    FOREACH VAR item IN SELF:Items
                        literals:Add(item:Value())
                    NEXT
                    SELF:_literalValues := literals
                ENDIF
                RETURN SELF:MembershipState(candidate, SELF:_literalValues, TRUE)
            ENDIF
            IF SELF:LiteralList .AND. SELF:_listValues != NULL
                RETURN SELF:MembershipState(candidate, SELF:_listValues, reusable)
            ENDIF
            VAR values := SELF:TakeArguments()
            FOR LOCAL i := 0 AS INT TO SELF:Items:Count - 1
                values[i + 1] := SELF:Items[i]:Value()
            NEXT
            VAR membership := SELF:MembershipState(candidate, values, reusable)
            IF SELF:ReuseList
                SELF:_listValues := values
            ENDIF
            RETURN membership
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
            VAR leftValue := SELF:Left:Value()
            LOCAL hasUnknown := FALSE AS LOGIC
            LOCAL isAll := SELF:Subquery:LeadingToken:Type == XTokenType.ALL AS LOGIC
            VAR result := SELF:SubqueryResults?:GetRequired(SELF:Subquery, "Quantified")
            VAR mixed := IsMixedMembership(leftValue, result)
            VAR membershipOp := SELF:Op == IIF(isAll, XTokenType.NEQ, XTokenType.EQ)
            LOCAL remaining := 0 AS INT
            VAR order := XTokenType.EQ
            LOCAL operands := IIF(result != NULL, result:Values, SELF:Subquery:Values) AS IEnumerable<USUAL>
            IF result?:InEvaluator != NULL
                IF membershipOp .OR. (isAll .AND. SELF:Op == XTokenType.POUND)
                    RETURN result:InEvaluator:Evaluate(leftValue, isAll)
                ENDIF
                // Only a single correlated branch can supply quantified extrema.
                VAR correlated := (SqlCorrelatedInEvaluator)result:InEvaluator
                IF !correlated:TryGetBucket(OUT VAR bucket)
                    RETURN IIF(isAll, SqlTriState.True, SqlTriState.False)
                ENDIF
                operands := bucket:MultipleValues
                IF operands == NULL
                    RETURN bucket:Compare(leftValue, SELF:Op, isAll)
                ENDIF
                hasUnknown := bucket:HasNull
            ELSEIF result != NULL .AND. result:StaticValues .AND. membershipOp
                VAR lookup := SELF:MembershipLookup(leftValue, result:Values)
                IF lookup != NULL
                    RETURN lookup:Evaluate(leftValue, isAll)
                ENDIF
            ELSEIF result != NULL .AND. result:StaticValues .AND. result:Values:Count >= 16
                IF SELF:_membership != NULL .AND. SELF:_membership:Compatible(leftValue)
                    RETURN SELF:_membership:Compare(leftValue, SELF:Op, isAll)
                ENDIF
                // Early matches can be cheaper than inspecting the entire prepared list.
                order := SqlMembershipBucket.ExtremumOperator(SELF:Op, isAll)
                IF SELF:_membershipProbes < 2 .AND. order != XTokenType.EQ
                    remaining := Math.Max(16, result:Values:Count >> 1)
                ENDIF
            ENDIF
            FOREACH VAR rightValue IN operands
                remaining--
                IF remaining == 0
                    VAR summary := SELF:MembershipLookup(leftValue, result:Values, order)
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
