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
END CLASS

END NAMESPACE
