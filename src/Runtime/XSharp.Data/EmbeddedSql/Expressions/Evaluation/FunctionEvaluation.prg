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
        VAR values := SELF:_cache:ListValues
        IF values == NULL
            RETURN USUAL[]{SELF:Items:Count}
        ENDIF
        SELF:_cache:ListValues := NULL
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
            SqlCharacterDimensions.ValidateNullDimensions(SELF, arguments)
        ENDIF
        TRY
            IF SELF:ValueEvaluator != NULL
                VAR result := SELF:ValueEvaluator:Eval(arguments)
                IF SELF:ReuseList
                    SELF:_cache:ListValues := arguments
                ENDIF
                RETURN result
            ENDIF
            RETURN SELF:EvaluateUnboundFunction(arguments)
        CATCH failure AS Exception WHEN SELF:NullMode != SqlFunctionNullMode.Runtime .AND. ;
            RuntimeState.Dialect == XSharpDialect.FoxPro .AND. !SqlErrors.IsFatalOrStorageException(failure)
            FOR VAR i := 1 TO arguments:Length
                VAR accepted := SqlProjectionValidation.ArgumentTypes(SELF:FunctionToken:Type, i - 1)
                IF accepted != NULL .AND. !IsUnknown(arguments[i])
                    SqlProjectionValidation.ValidateArgument(accepted, ValType(arguments[i]))
                ENDIF
            NEXT
            THROW
        END TRY
END CLASS

END NAMESPACE
