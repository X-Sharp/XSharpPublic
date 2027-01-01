//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STRUCTURE SqlFunctionInference
    PRIVATE METHOD NumericField(tokenType AS XTokenType, args AS IList<SqlExpressionContext>, argCount AS INT, ;
        integerResult OUT LOGIC) AS SqlFieldDefinition
        integerResult := FALSE
        SWITCH tokenType
        CASE XTokenType.FN_YEAR
            RETURN IIF(argCount == 1, SqlDialectMetadata.Current:NumericFunctionField(tokenType, 4), NULL)
        CASE XTokenType.FN_MONTH
        CASE XTokenType.FN_DAY
        CASE XTokenType.FN_DOW
        CASE XTokenType.FN_WEEK
            RETURN IIF(argCount >= 1, SqlDialectMetadata.Current:NumericFunctionField(tokenType, 2), NULL)
        CASE XTokenType.FN_HOUR
        CASE XTokenType.FN_MINUTE
        CASE XTokenType.FN_SEC
            integerResult := TRUE
            RETURN IIF(argCount >= 1, SqlDialectMetadata.Current:NumericFunctionField(tokenType, 2), NULL)
        CASE XTokenType.FN_LEN
        CASE XTokenType.FN_RECNO
        CASE XTokenType.FN_RECCOUNT
        CASE XTokenType.FN_AT
        CASE XTokenType.FN_ATC
        CASE XTokenType.FN_RAT
        CASE XTokenType.FN_OCCURS
        CASE XTokenType.FN_ASC
        CASE XTokenType.FN_SIGN
            integerResult := TRUE
            RETURN SqlDialectMetadata.Current:NumericFunctionField(tokenType, 10)
        CASE XTokenType.FN_INT
        CASE XTokenType.FN_FLOOR
        CASE XTokenType.FN_CEILING
            VAR source := IIF(argCount == 1, SELF:Argument(args[0]), NULL)
            integerResult := source?:FieldType != DbFieldType.Currency
            RETURN SqlDialectMetadata.Current:NumericFunctionField(tokenType, 10, source)
        CASE XTokenType.FN_VAL
            RETURN IIF(argCount == 1, Definition("N", 20, 4), NULL)
        CASE XTokenType.FN_ABS
            IF argCount == 1
                VAR number := SELF:Argument(args[0])
                IF number != NULL .AND. SqlKeySemantics.IsNumeric(number:TypeCode)
                    RETURN Definition(number:TypeCode, number:Width, number:Decimals)
                ENDIF
                RETURN Definition("N", 20, 4)
            ENDIF
        CASE XTokenType.FN_ROUND
            IF argCount == 2
                RETURN RoundedField(SELF:Argument(args[0]), args[1])
            ENDIF
        CASE XTokenType.FN_MOD
            IF argCount == 2
                IF SqlFunctionMetadata.TryGetSqlScalarArity(tokenType, OUT VAR _, OUT VAR _)
                    VAR lhs := SELF:Operand(args[0])
                    VAR rhs := SELF:Operand(args[1])
                    integerResult := lhs:IntegerResult .AND. rhs:IntegerResult
                    RETURN SqlDialectMetadata.Current:ArithmeticField(XTokenType.MOD, args[0], args[1], lhs:Field, rhs:Field)
                ENDIF
                RETURN SELF:Widen(tokenType, args, OUT VAR _, OUT VAR _) ?? Definition("N", 20, 4)
            ENDIF
        END SWITCH
        RETURN NULL

    PRIVATE STATIC METHOD RoundedField(number AS SqlFieldDefinition, precision AS SqlExpressionContext) AS SqlFieldDefinition
        IF number != NULL .AND. number:FieldType == DbFieldType.Currency
            RETURN Definition("Y", 8, 4)
        ENDIF
        LOCAL decimals := 4 AS INT
        IF SqlExpressionAnalysis.TryExtractIntLiteral(precision, OUT VAR count)
            decimals := Math.Min(10, Math.Max(0, count))
        ENDIF
        VAR width := IIF(number != NULL .AND. number:FieldType == DbFieldType.Number, number:Width + 1, 20)
        width := Math.Min(20, Math.Max(width, decimals + IIF(decimals > 0, 2, 1)))
        RETURN Definition("N", width, decimals)
END STRUCTURE

END NAMESPACE
