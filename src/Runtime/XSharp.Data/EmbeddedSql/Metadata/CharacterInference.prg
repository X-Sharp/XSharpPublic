//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

// FoxPro sizes character expressions before the scan. Use the declared field
// width through TRIM and case conversions, and sample only safe operands.
INTERNAL SEALED PARTIAL CLASS SqlVfpDialectEvaluator
    PRIVATE STATIC METHOD Dimension(inference AS SqlFunctionInference, expr AS SqlExpressionContext, amount OUT INT) AS LOGIC
        IF SqlExpressionAnalysis.TryExtractIntLiteral(expr, OUT amount)
            RETURN TRUE
        ENDIF
        // LEN of a fixed-width expression measures its declared capacity
        // during sizing, even through TRIM. Row evaluation uses the actual text.
        IF SqlExpressionContext.Unwrap(expr) IS SqlFunctionCallExpressionContext VAR fn .AND. ;
           fn:FunctionToken:Type == XTokenType.FN_LEN .AND. fn:Exprs:Count == 1
            VAR field := inference:Argument(fn:Exprs[0])
            IF field?:FieldType == DbFieldType.Character
                amount := TextWidth(inference, fn:Exprs[0], field)
                RETURN TRUE
            ENDIF
        ENDIF
        IF inference:Sampler:TrySample(expr, OUT VAR value)
            IF SqlExpressionPlan.IsUnknown(value)
                amount := 0
                RETURN TRUE
            ENDIF
            IF value:IsNumeric
                amount := (INT)Math.Max((REAL8)Int32.MinValue, Math.Min((REAL8)Int32.MaxValue, Math.Truncate((REAL8)value)))
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN FALSE

    PRIVATE CONST MaxStringLength := 16777184 AS INT

    PRIVATE STATIC METHOD ValidateFormat(index AS INT, amount AS INT) AS VOID
        IF amount < 0 .OR. amount > IIF(index == 1, 237, 18)
            THROW SqlErrors.Create(SqlErrorCode.InvalidStrFormat, "Width or decimal place argument is invalid.")
        ENDIF
        RETURN

    PRIVATE STATIC METHOD ValidateRepeat(width AS INT, count AS INT) AS VOID
        IF width != 0 .AND. (count < 0 .OR. (INT64)width * count > MaxStringLength)
            THROW SqlErrors.Create(SqlErrorCode.StringTooLong, "String is too long to fit.")
        ENDIF
        RETURN

    // A literal NULL masks later errors. A NULL from a typed operand still has dimensions.
    INTERNAL STATIC METHOD ValidateNullDimensions(plan AS SqlExpressionPlan, args AS USUAL[]) AS VOID
        SWITCH plan:FunctionToken:Type
        CASE XTokenType.FN_STR
            IF plan:Items[0]:Kind == SqlExpressionPlanKind.NullLiteral
                RETURN
            ENDIF
            FOR VAR i := 1 TO args:Length - 1
                IF plan:Items[i]:Kind == SqlExpressionPlanKind.NullLiteral
                    RETURN
                ENDIF
                VAR arg := args[i+1]
                IF arg:IsNumeric
                    ValidateFormat(i, (INT)arg)
                ELSEIF !arg:IsNull
                    THROW SqlExpressionPlan.LogicalError(SqlErrorCode.InvalidFunctionArgument)
                ENDIF
            NEXT
        CASE XTokenType.FN_REPLICATE
            IF args[1]:IsNull .AND. args[2]:IsNumeric
                ValidateRepeat(plan:NullSourceWidth, (INT)args[2])
            ENDIF
        END SWITCH
        RETURN

    // VFP uses the input width for padding when a sampled argument is NULL.
    // CAST supplies its own type. Never invoke a callback just to test for NULL.
    PRIVATE STATIC METHOD PaddingHasNull(fn AS SqlFunctionCallExpressionContext, inference AS SqlFunctionInference) AS LOGIC
        VAR aliases := (inference:Aliases ASTYPE SqlAliasScope) ?? SqlAliasScope{inference:Aliases}
        FOREACH VAR arg IN fn:Exprs
            VAR expr := SqlExpressionContext.Unwrap(arg)
            IF SqlExpressionAnalysis.IsNullLiteralExpression(expr)
                RETURN TRUE
            ENDIF
            IF !(expr IS SqlCastExpressionContext) .AND. SqlNullability.IsSelectProjectionNullable(expr, aliases, NULL) .AND. ;
                inference:Sampler:EvaluateSample(expr, OUT VAR value, FALSE, FALSE) .AND. SqlExpressionPlan.IsUnknown(value)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    INTERNAL STATIC METHOD ValidateDimension(fn AS SqlFunctionCallExpressionContext, index AS INT, inference AS SqlFunctionInference) AS VOID
        VAR kind := fn:FunctionToken:Type
        VAR arg := fn:Exprs[index]
        SWITCH kind
        CASE XTokenType.FN_STRTRAN
            IF (index == 3 .OR. index == 4) .AND. Dimension(inference, arg, OUT VAR limit) .AND. (limit == 0 .OR. limit < -1)
                THROW SqlExpressionPlan.LogicalError(SqlErrorCode.InvalidFunctionArgument)
            ENDIF
        CASE XTokenType.FN_STR
            IF index > 0 .AND. Dimension(inference, arg, OUT VAR format)
                ValidateFormat(index, format)
            ENDIF
        CASE XTokenType.FN_REPLICATE
            IF index == 1 .AND. Dimension(inference, arg, OUT VAR count)
                VAR source := fn:Exprs[0]
                ValidateRepeat(TextWidth(inference, source, inference:Argument(source)), count)
            ENDIF
        CASE XTokenType.FN_SPACE
            IF index == 0 .AND. Dimension(inference, arg, OUT VAR spaces)
                IF spaces < 0
                    THROW SqlExpressionPlan.LogicalError(SqlErrorCode.InvalidFunctionArgument)
                ELSEIF spaces > MaxStringLength
                    THROW SqlErrors.Create(SqlErrorCode.StringTooLong, "String is too long to fit.")
                ENDIF
            ENDIF
        CASE XTokenType.FN_PADR
        CASE XTokenType.FN_PADL
        CASE XTokenType.FN_PADC
            IF index != 1 .OR. PaddingHasNull(fn, inference)
                RETURN
            ENDIF
            FOR VAR i := 0 TO fn:Exprs:Count - 1
                VAR field := inference:Argument(fn:Exprs[i])
                VAR accepted := IIF(i == 0, "CVMQWINFBYDT", IIF(i == 1, "INFBY", "CVMQW"))
                SqlProjectionValidation.ValidateArgument(accepted, field?:TypeCode)
            NEXT
            IF Dimension(inference, arg, OUT VAR size) .AND. (size < 0 .OR. size > MaxStringLength)
                THROW SqlExpressionPlan.LogicalError(SqlErrorCode.InvalidFunctionArgument)
            ENDIF
            IF fn:Exprs:Count == 3 .AND. inference:Sampler:TrySample(fn:Exprs[2], OUT VAR fill) .AND. ;
                fill:IsString .AND. ((STRING)fill):Length == 0
                THROW SqlExpressionPlan.LogicalError(SqlErrorCode.InvalidFunctionArgument)
            ENDIF
        END SWITCH
        RETURN

    PRIVATE STATIC METHOD TextWidth(inference AS SqlFunctionInference, expr AS SqlExpressionContext, field AS SqlFieldDefinition) AS INT
        IF field?:FieldType == DbFieldType.Character .OR. field?:FieldType == DbFieldType.VarChar
            RETURN field:Width
        ENDIF
        IF field?:FieldType == DbFieldType.Memo .AND. inference:Sampler:TrySample(expr, OUT VAR value)
            RETURN value:ToString():Length
        ENDIF
        RETURN -1

    // Zero and over-wide operands participate in enclosing expressions.
    // The projected column is capped separately from the value length check.
    PRIVATE STATIC METHOD SizedText(width AS INT64, source := NULL AS SqlFieldDefinition) AS SqlFieldDefinition
        VAR length := (INT)Math.Max((INT64)0, Math.Min((INT64)MaxStringLength, width))
        RETURN SqlFunctionInference.Definition(IIF(source?:FieldType == DbFieldType.VarChar, "V", "C"), length)

    INTERNAL STATIC METHOD Concatenation(lhs AS SqlExpressionDefinition, rhs AS SqlExpressionDefinition, ;
        inference AS SqlFunctionInference) AS SqlFieldDefinition
        VAR leftWidth := TextWidth(inference, lhs:Expression, lhs:Field)
        VAR rightWidth := TextWidth(inference, rhs:Expression, rhs:Field)
        IF leftWidth < 0 .OR. rightWidth < 0
            RETURN NULL
        ENDIF
        RETURN SizedText((INT64)leftWidth + rightWidth, IIF(lhs:Field:FieldType == DbFieldType.VarChar, lhs:Field, rhs:Field))

    INTERNAL STATIC METHOD MemoText(expr AS SqlExpressionContext, source AS SqlFieldDefinition, ;
        inference AS SqlFunctionInference) AS SqlFieldDefinition
        VAR width := TextWidth(inference, expr, source)
        RETURN IIF(width < 0, NULL, SizedText(width))

    INTERNAL OVERRIDE METHOD CharacterField(fn AS SqlFunctionCallExpressionContext, inference AS SqlFunctionInference) AS SqlFieldDefinition
        VAR args := fn:Exprs
        VAR kind := fn:FunctionToken:Type
        SWITCH kind
        CASE XTokenType.FN_SPACE
            IF args?:Count == 1 .AND. Dimension(inference, args[0], OUT VAR spaces)
                RETURN SizedText(spaces)
            ENDIF
        CASE XTokenType.FN_PADR
        CASE XTokenType.FN_PADL
        CASE XTokenType.FN_PADC
            IF args:Count >= 2 .AND. PaddingHasNull(fn, inference)
                RETURN SizedText(TextWidth(inference, args[0], inference:Argument(args[0])))
            ENDIF
            IF args:Count >= 2 .AND. Dimension(inference, args[1], OUT VAR length)
                RETURN SizedText(length)
            ENDIF
        CASE XTokenType.FN_STR
        CASE XTokenType.FN_LEFT
        CASE XTokenType.FN_RIGHT
        CASE XTokenType.FN_REPLICATE
        CASE XTokenType.FN_SUBSTR
        CASE XTokenType.FN_STUFF
            IF args == NULL .OR. args:Count < 2 .OR. !Dimension(inference, args[1], OUT VAR size)
                RETURN NULL
            ENDIF
            IF kind == XTokenType.FN_STR
                RETURN SizedText(size)
            ENDIF
            VAR source := inference:Argument(args[0])
            IF kind == XTokenType.FN_LEFT .OR. kind == XTokenType.FN_RIGHT
                RETURN SizedText(size, source)
            ENDIF
            VAR width := TextWidth(inference, args[0], source)
            IF width < 0
                RETURN NULL
            ENDIF
            IF kind == XTokenType.FN_REPLICATE
                RETURN SizedText((INT64)width * size, source)
            ENDIF
            VAR count := width
            IF args:Count > 2 .AND. !Dimension(inference, args[2], OUT count)
                RETURN NULL
            ENDIF
            VAR available := Math.Max(0, width - (Math.Max(1, size) - 1))
            IF kind == XTokenType.FN_SUBSTR
                RETURN SizedText(IIF(size < 1, 0, Math.Min(count, available)), source)
            ENDIF
            IF args:Count == 4
                VAR inserted := TextWidth(inference, args[3], inference:Argument(args[3]))
                IF inserted >= 0
                    RETURN SizedText((INT64)width - Math.Min(available, Math.Max(0, count)) + inserted, source)
                ENDIF
            ENDIF
        CASE XTokenType.FN_STRTRAN
            IF args != NULL .AND. args:Count >= 2 .AND. args:Count <= 5
                RETURN TranslationField(fn, inference)
            ENDIF
        END SWITCH
        RETURN NULL

    PRIVATE STATIC METHOD FixedDimension(inference AS SqlFunctionInference, expr AS SqlExpressionContext, size OUT INT) AS LOGIC
        size := 0
        RETURN SqlExpressionAnalysis.IsConstantArithmetic(expr) .AND. Dimension(inference, expr, OUT size)

    // A scalar can be shorter than its projected capacity. Keep its actual
    // length when the dimension varies or a slice can run past the source.
    INTERNAL STATIC METHOD VariableText(fn AS SqlFunctionCallExpressionContext, inference AS SqlFunctionInference) AS LOGIC
        VAR args := fn:Exprs
        VAR kind := fn:FunctionToken:Type
        SWITCH kind
        CASE XTokenType.FN_LEFT
        CASE XTokenType.FN_RIGHT
        CASE XTokenType.FN_SUBSTR
            IF args:Count >= 2
                IF !FixedDimension(inference, args[1], OUT VAR size) .OR. size <= 0
                    RETURN TRUE
                ENDIF
                VAR source := inference:Argument(args[0])
                IF source == NULL .OR. source:FieldType != DbFieldType.Character .OR. size > TextWidth(inference, args[0], source)
                    RETURN TRUE
                ENDIF
                RETURN args:Count > 2 .AND. (!FixedDimension(inference, args[2], OUT VAR length) .OR. length <= 0)
            ENDIF
        CASE XTokenType.FN_STRTRAN
            IF args:Count >= 2
                VAR search := inference:Argument(args[1])
                RETURN args:Count < 3 .OR. search == NULL .OR. ;
                    TextWidth(inference, args[1], search) != TextWidth(inference, args[2], inference:Argument(args[2]))
            ENDIF
        CASE XTokenType.FN_STUFF
            RETURN args:Count == 4 .AND. (!SqlExpressionAnalysis.IsConstantArithmetic(args[1]) .OR. ;
                !SqlExpressionAnalysis.IsConstantArithmetic(args[2]) .OR. !(args[3] IS SqlLiteralExpressionContext))
        CASE XTokenType.FN_SPACE
        CASE XTokenType.FN_PADR
        CASE XTokenType.FN_PADL
        CASE XTokenType.FN_PADC
        CASE XTokenType.FN_STR
        CASE XTokenType.FN_REPLICATE
            VAR index := IIF(kind == XTokenType.FN_SPACE, 0, 1)
            RETURN args:Count > index .AND. (!FixedDimension(inference, args[index], OUT VAR width) .OR. width <= 0)
        END SWITCH
        RETURN FALSE

    PRIVATE STATIC METHOD TranslationField(fn AS SqlFunctionCallExpressionContext, inference AS SqlFunctionInference) AS SqlFieldDefinition
        VAR args := fn:Exprs
        VAR expr := SqlExpressionContext.Unwrap(args[0])
        DO WHILE expr IS SqlFunctionCallExpressionContext VAR trim .AND. trim:Exprs?:Count == 1
            VAR kind := trim:FunctionToken:Type
            IF kind != XTokenType.FN_ALLTRIM .AND. kind != XTokenType.FN_TRIM .AND. ;
               kind != XTokenType.FN_LTRIM .AND. kind != XTokenType.FN_RTRIM
                EXIT
            ENDIF
            expr := SqlExpressionContext.Unwrap(trim:Exprs[0])
        ENDDO
        IF !inference:Sampler:TrySample(expr, OUT VAR value) .OR. !value:IsString .OR. ;
           !inference:Sampler:TrySample(args[1], OUT VAR search) .OR. !search:IsString
            RETURN NULL
        ENDIF
        VAR source := inference:Argument(args[0])
        LOCAL width := TextWidth(inference, args[0], source) AS INT64
        VAR inserted := 0
        IF args:Count >= 3
            inserted := TextWidth(inference, args[2], inference:Argument(args[2]))
        ENDIF
        VAR start := 1
        VAR count := Int32.MaxValue
        IF width < 0 .OR. inserted < 0 .OR. (args:Count >= 4 .AND. !Dimension(inference, args[3], OUT start)) .OR. ;
           (args:Count >= 5 .AND. !Dimension(inference, args[4], OUT count))
            RETURN NULL
        ENDIF
        IF count == -1
            count := Int32.MaxValue
        ENDIF
        // Count non-overlapping replacements without allocating the expanded text.
        VAR text := (STRING)value
        VAR needle := (STRING)search
        VAR offset := 0
        DO WHILE needle:Length > 0 .AND. count > 0
            offset := text:IndexOf(needle, offset, StringComparison.Ordinal)
            IF offset < 0
                EXIT
            ENDIF
            offset += needle:Length
            start--
            IF start <= 0
                width += inserted - needle:Length
                count--
            ENDIF
        ENDDO
        RETURN SizedText(width, source)
END CLASS

END NAMESPACE
