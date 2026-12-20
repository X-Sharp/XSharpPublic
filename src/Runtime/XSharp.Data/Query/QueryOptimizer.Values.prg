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
    PRIVATE STATIC METHOD TryPrepareSeekValue(meta AS SqlIndexFieldMetadata, rawValue AS OBJECT, ;
        op AS XTokenType, tagOrder AS LONG, allowDeletedLogic AS LOGIC, ;
        normalizedKey OUT OBJECT, effectiveInclusive REF LOGIC) AS SqlSeekValueStatus
        normalizedKey := NULL
        IF meta == NULL .OR. rawValue == NULL
            RETURN SqlSeekValueStatus.Unsupported
        ENDIF

        SWITCH meta:FieldType
        CASE "L"
            IF !allowDeletedLogic .OR. !(rawValue IS LOGIC) .OR. (op != XTokenType.EQ .AND. op != XTokenType.EEQ)
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            normalizedKey := rawValue
            RETURN SqlSeekValueStatus.Valid

        CASE "I"
            // Both nullable and non-nullable 4-byte integer tags encode a 4-byte integer.
            // Reject fractional/non-LONG values so Convert.ToInt32 rounding never shifts boundaries.
            IF meta:FieldLength != 4 .OR. !(rawValue IS LONG)
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            normalizedKey := rawValue
            RETURN SqlSeekValueStatus.Valid

        CASE "N"
        CASE "B"
        CASE "F"
            IF RuntimeState.FloatDelta != 0 .OR. !IsNumericSeekObject(rawValue)
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            // CDX distinguishes the two IEEE zero encodings (+0.0 / -0.0).
            IF Convert.ToDouble(rawValue) == 0
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            normalizedKey := rawValue
            RETURN SqlSeekValueStatus.Valid

        CASE "D"
            IF rawValue IS IDate VAR dateVal
                IF dateVal:IsEmpty
                    RETURN SqlSeekValueStatus.Unsupported
                ENDIF
                normalizedKey := rawValue
                RETURN SqlSeekValueStatus.Valid
            ELSEIF rawValue IS DateTime VAR dtVal
                VAR day := dtVal:Date
                IF day == DateTime.MinValue
                    RETURN SqlSeekValueStatus.Unsupported
                ENDIF
                IF dtVal != day
                    // A stored Date represents midnight. A time later that day
                    // moves the lower boundary past it and includes it in the upper boundary.
                    IF op == XTokenType.EQ .OR. op == XTokenType.EEQ
                        RETURN SqlSeekValueStatus.Impossible
                    ENDIF
                    effectiveInclusive := op == XTokenType.LT .OR. op == XTokenType.LTE
                ENDIF
                normalizedKey := day
                RETURN SqlSeekValueStatus.Valid
            ENDIF
            RETURN SqlSeekValueStatus.Unsupported

        CASE "C"
            IF meta:NullableField .OR. meta:BinaryField .OR. ;
               !SqlIndexHelper.IsMachineTagCollation(tagOrder) .OR. ;
               !(rawValue IS STRING VAR text) .OR. !IsPrintableAscii(text)
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            LOCAL ansiOn := op == XTokenType.EEQ .OR. RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) AS LOGIC
            IF op == XTokenType.EQ .OR. op == XTokenType.EEQ
                IF ansiOn
                    IF text:Length < meta:FieldLength
                        normalizedKey := text:PadRight(meta:FieldLength, c' ')
                        RETURN SqlSeekValueStatus.Valid
                    ELSEIF text:Length > meta:FieldLength
                        FOR LOCAL i := meta:FieldLength AS INT TO text:Length - 1
                            IF text[i] != c' '
                                RETURN SqlSeekValueStatus.Impossible
                            ENDIF
                        NEXT
                        normalizedKey := text:Substring(0, meta:FieldLength)
                        RETURN SqlSeekValueStatus.Valid
                    ENDIF
                    normalizedKey := text
                    RETURN SqlSeekValueStatus.Valid
                ELSE
                    // Under SET ANSI OFF, col = '' matches every non-NULL row.
                    IF text:Length == 0
                        RETURN SqlSeekValueStatus.Unsupported
                    ENDIF
                    IF text:Length > meta:FieldLength
                        normalizedKey := text:Substring(0, meta:FieldLength)
                    ELSE
                        normalizedKey := text
                    ENDIF
                    RETURN SqlSeekValueStatus.Valid
                ENDIF
            ENDIF
            // Range operators (<, <=, >, >=) on fixed-width C columns.
            IF text:Length > meta:FieldLength
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            IF ansiOn
                normalizedKey := text:PadRight(meta:FieldLength, c' ')
                RETURN SqlSeekValueStatus.Valid
            ENDIF
            // Under SET ANSI OFF, widen to sound full-width bounds; ThreeValueWhere rechecks exact boundaries.
            IF op == XTokenType.GT .OR. op == XTokenType.GTE
                normalizedKey := text:PadRight(meta:FieldLength, c'\0')
                effectiveInclusive := TRUE
                RETURN SqlSeekValueStatus.Valid
            ELSEIF op == XTokenType.LTE .AND. text:Length < meta:FieldLength
                // The entire equal prefix belongs to the range, including later suffixes.
                IF text:Length == 0
                    RETURN SqlSeekValueStatus.Unsupported
                ENDIF
                normalizedKey := SqlIndexHelper.BuildNextAsciiPrefix(text):PadRight(meta:FieldLength, c'\0')
                effectiveInclusive := FALSE
                RETURN SqlSeekValueStatus.Valid
            ELSEIF op == XTokenType.LT .OR. op == XTokenType.LTE
                normalizedKey := text:PadRight(meta:FieldLength, c' ')
                effectiveInclusive := TRUE
                RETURN SqlSeekValueStatus.Valid
            ENDIF
            RETURN SqlSeekValueStatus.Unsupported

        OTHERWISE
            // Leave T (DateTime drops time in CdxTag._ToString), Y, L, V, M to the SQL evaluator.
            RETURN SqlSeekValueStatus.Unsupported
        END SWITCH

    PRIVATE STATIC METHOD TryExtractLikePrefix(pattern AS STRING, prefix OUT STRING) AS LOGIC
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

    PRIVATE STATIC METHOD ToComparisonDateTime(val AS OBJECT) AS DateTime
        IF val IS IDate VAR d
            RETURN IIF(d:IsEmpty, DateTime.MinValue, DateTime{d:Year, d:Month, d:Day})
        ELSEIF val IS DateTime VAR dt
            RETURN dt
        ENDIF
        RETURN DateTime.MinValue

    PRIVATE STATIC METHOD IsPrintableAscii(text AS STRING) AS LOGIC
        FOREACH VAR ch IN text
            IF ch < c' ' .OR. ch > c'~'
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD TryCompareInvariantValues(leftVal AS OBJECT, rightVal AS OBJECT, cmp OUT INT) AS LOGIC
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

    PRIVATE STATIC METHOD BuildFieldToBoundComparer(fieldType AS STRING) AS Func<USUAL, OBJECT, INT>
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

    PRIVATE STATIC METHOD UnwrapParentheses(expression AS SqlExpressionContext) AS SqlExpressionContext
        DO WHILE expression IS SqlParenExpressionContext VAR paren
            expression := paren:Expr
        ENDDO
        RETURN expression

    INTERNAL STATIC METHOD TryEvaluateIndexInvariant(expression AS SqlExpressionContext) AS OBJECT
        IF TryEvaluateIndexInvariant(expression, NULL, OUT VAR value, OUT VAR isNullValue) .AND. !isNullValue
            RETURN value
        ENDIF
        RETURN NULL

    INTERNAL STATIC METHOD TryPrepareEqualitySeekForField(oRdd AS IRdd, fieldPos AS INT, rawValue AS OBJECT, ;
        orderNumber AS LONG, exactEquality AS LOGIC, normalizedKey OUT OBJECT) AS SqlSeekValueStatus
        normalizedKey := NULL
        IF oRdd == NULL .OR. fieldPos <= 0 .OR. !SqlIndexHelper.SupportsBinaryKeyOptimization(oRdd)
            RETURN SqlSeekValueStatus.Unsupported
        ENDIF
        VAR fieldInfo := oRdd:GetField(fieldPos)
        IF fieldInfo == NULL
            RETURN SqlSeekValueStatus.Unsupported
        ENDIF
        VAR meta := SqlIndexFieldMetadata{}
        meta:FieldPosition := fieldPos
        meta:FieldType := IIF(String.IsNullOrEmpty(fieldInfo:FieldTypeStr), "", fieldInfo:FieldTypeStr:Substring(0, 1):ToUpperInvariant())
        meta:FieldLength := fieldInfo:Length
        meta:NullableField := fieldInfo:Flags:HasFlag(DBFFieldFlags.Nullable)
        meta:BinaryField := fieldInfo:Flags:HasFlag(DBFFieldFlags.Binary)
        LOCAL unusedInclusive := FALSE AS LOGIC
        RETURN TryPrepareSeekValue(meta, rawValue, IIF(exactEquality, XTokenType.EEQ, XTokenType.EQ), ;
            orderNumber, FALSE, OUT normalizedKey, REF unusedInclusive)

    PRIVATE STATIC METHOD TryEvaluateLiteralFast(expression AS SqlExpressionContext, value OUT OBJECT, isNullValue OUT LOGIC) AS LOGIC
        value := NULL
        isNullValue := FALSE
        LOCAL unwrapped := UnwrapParentheses(expression) AS SqlExpressionContext
        IF unwrapped IS SqlLiteralExpressionContext VAR literal .AND. literal:Token != NULL
            VAR tok := literal:Token
            SWITCH tok:Type
            CASE XTokenType.NULL
                isNullValue := TRUE
                RETURN TRUE
            CASE XTokenType.TRUE_CONST
                value := TRUE
                RETURN TRUE
            CASE XTokenType.FALSE_CONST
                value := FALSE
                RETURN TRUE
            CASE XTokenType.NUMERIC_CONST
                VAR text := tok:Text
                IF Int32.TryParse(text, System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, OUT VAR intVal)
                    value := intVal
                    RETURN TRUE
                ENDIF
                IF Double.TryParse(text, System.Globalization.NumberStyles.Float, System.Globalization.CultureInfo.InvariantCulture, OUT VAR dblVal)
                    value := dblVal
                    RETURN TRUE
                ENDIF
                RETURN FALSE
            CASE XTokenType.STRING_CONST
                VAR raw := tok:Text
                IF raw != NULL .AND. raw:Length >= 2
                    LOCAL quoteChar := raw[0] AS CHAR
                    LOCAL startIdx := 1 AS INT
                    IF (quoteChar == c'N' .OR. quoteChar == c'n') .AND. raw:Length >= 3 .AND. raw[1] == c'\''
                        quoteChar := c'\''
                        startIdx := 2
                    ENDIF
                    IF (quoteChar == c'\'' .OR. quoteChar == c'"') .AND. raw[raw:Length - 1] == quoteChar
                        VAR inner := raw:Substring(startIdx, raw:Length - startIdx - 1)
                        IF quoteChar == c'\'' .AND. inner:IndexOf("''", StringComparison.Ordinal) >= 0
                            inner := inner:Replace("''", "'")
                        ELSEIF quoteChar == c'"' .AND. inner:IndexOf(e"\"\"", StringComparison.Ordinal) >= 0
                            inner := inner:Replace(e"\"\"", e"\"")
                        ENDIF
                        value := inner
                        RETURN TRUE
                    ENDIF
                ENDIF
                RETURN FALSE
            END SWITCH
        ELSEIF unwrapped IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op != NULL .AND. ;
               (prefix:Op:Type == XTokenType.MINUS .OR. prefix:Op:Type == XTokenType.PLUS)
            IF TryEvaluateLiteralFast(prefix:Expr, OUT VAR innerVal, OUT VAR innerNull) .AND. !innerNull
                IF innerVal IS LONG VAR iVal
                    value := IIF(prefix:Op:Type == XTokenType.MINUS, -iVal, iVal)
                    RETURN TRUE
                ELSEIF innerVal IS REAL8 VAR dVal
                    value := IIF(prefix:Op:Type == XTokenType.MINUS, -dVal, dVal)
                    RETURN TRUE
                ENDIF
            ENDIF
        ELSEIF unwrapped IS SqlNameExpressionContext VAR nameExpr .AND. ;
               String.Equals(nameExpr:Table, "M", StringComparison.OrdinalIgnoreCase) .AND. ;
               !String.IsNullOrEmpty(nameExpr:Name)
            IF XSharp.MemVar.TryGet(nameExpr:Name, OUT VAR memVal)
                IF IsNil(memVal) .OR. memVal:IsNull .OR. (OBJECT)memVal == NULL
                    isNullValue := TRUE
                    RETURN TRUE
                ENDIF
                value := (OBJECT)memVal
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN FALSE

    INTERNAL STATIC METHOD TryEvaluateIndexInvariant(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, value OUT OBJECT, isNullValue OUT LOGIC) AS LOGIC
        value := NULL
        isNullValue := FALSE
        LOCAL useSql := FALSE AS LOGIC
        IF !IsInvariantExpression(expression, tableAliases, REF useSql)
            RETURN FALSE
        ENDIF
        IF TryEvaluateLiteralFast(expression, OUT value, OUT isNullValue)
            RETURN TRUE
        ENDIF
        TRY
            // Compute seek bounds with the same function semantics as the row predicate.
            VAR evaluated := IIF(useSql, ;
                SqlExpressionExecutor.CompileValue(expression, SqlExpressionEvaluationContext{tableAliases}):Value(), ;
                Evaluate(expression:ToResolvedString(tableAliases)))
            IF IsNil(evaluated) .OR. ((USUAL)evaluated):IsNull .OR. (OBJECT)evaluated == NULL
                isNullValue := TRUE
                RETURN TRUE
            ENDIF
            value := (OBJECT)evaluated
            RETURN TRUE
        CATCH ex AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN FALSE
        END TRY

    PRIVATE STATIC METHOD IsInvariantExpression(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>) AS LOGIC
        LOCAL useSql := FALSE AS LOGIC
        RETURN IsInvariantExpression(expression, tableAliases, REF useSql)

    PRIVATE STATIC METHOD IsInvariantExpression(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, useSql REF LOGIC) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlLiteralExpressionContext
            RETURN TRUE
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpr
            IF nameExpr:IsMemoryVariable(tableAliases)
                RETURN TRUE
            ENDIF
            IF String.IsNullOrEmpty(nameExpr:Table) .AND. tableAliases != NULL
                RETURN nameExpr:GetTableDependencies(tableAliases):Count == 0
            ENDIF
            RETURN FALSE
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpr
            RETURN IsInvariantExpression(parenExpr:Expr, tableAliases, REF useSql)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpr
            IF binaryExpr:Op == NULL .OR. !binaryExpr:Op:Type:IsArithmeticOperator()
                RETURN FALSE
            ENDIF
            RETURN IsInvariantExpression(binaryExpr:Left, tableAliases, REF useSql) .AND. ;
                   IsInvariantExpression(binaryExpr:Right, tableAliases, REF useSql)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpr
            RETURN prefixExpr:Op != NULL .AND. ;
                   (prefixExpr:Op:Type == XTokenType.PLUS .OR. ;
                    prefixExpr:Op:Type == XTokenType.MINUS) .AND. ;
                   IsInvariantExpression(prefixExpr:Expr, tableAliases, REF useSql)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR fnCall
            IF !SqlFunctionClassification.IsPureFunction(fnCall)
                RETURN FALSE
            ENDIF
            useSql := useSql .OR. SqlFunctionClassification.IsSqlScalar(fnCall)
            IF fnCall:Exprs != NULL
                FOREACH VAR arg IN fnCall:Exprs
                    IF !IsInvariantExpression(arg, tableAliases, REF useSql)
                        RETURN FALSE
                    ENDIF
                NEXT
            ENDIF
            RETURN TRUE
        ENDIF
        RETURN FALSE

END CLASS

END NAMESPACE
