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

INTERNAL STATIC CLASS SqlCharacterDimensions
    INTERNAL CONST MaxStringLength := 16777184 AS INT

    INTERNAL STATIC METHOD ValidateFormat(index AS INT, amount AS INT) AS VOID
        IF amount < 0 .OR. amount > IIF(index == 1, 237, 18)
            THROW SqlErrors.Create(SqlErrorCode.InvalidStrFormat, "Width or decimal place argument is invalid.")
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ValidateRepeat(width AS INT, count AS INT) AS VOID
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
END CLASS

END NAMESPACE
