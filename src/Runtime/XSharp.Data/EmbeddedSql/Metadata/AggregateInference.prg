//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlFieldInference
    INTERNAL STATIC METHOD IsCurrencyAggregate(functionType AS XTokenType, argument AS SqlExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>, derivedTables AS Dictionary<STRING,FoxSelectContext>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS LOGIC
        IF !SqlAggregateState.IsTotal(functionType)
            RETURN FALSE
        ENDIF
        VAR definition := InferScalarProjectionFieldDefinition(argument, aliases, derivedTables, subqueryResults)
        RETURN definition != NULL .AND. definition:FieldType == DbFieldType.Currency

    PRIVATE STATIC METHOD AggregateField(aggregateExpression AS SqlAggregateExpressionContext, ;
        inference AS SqlFunctionInference, asOperand AS LOGIC) AS SqlFieldDefinition
        VAR kind := aggregateExpression:FunctionToken:Type
        IF SqlAggregateState.IsCount(kind)
            RETURN SqlFieldDefinition{NULL, "N", 10, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF
        VAR arg := inference:Argument(aggregateExpression:Argument, asOperand)
        IF asOperand
            VAR nested := SqlDialectMetadata.Current:AggregateOperand(arg)
            IF nested != NULL
                RETURN nested
            ENDIF
        ENDIF
        IF kind == XTokenType.MIN .OR. kind == XTokenType.MAX .OR. ;
           (arg != NULL .AND. !SqlKeySemantics.IsNumeric(arg:TypeCode))
            RETURN arg
        ENDIF
        IF arg != NULL
            SWITCH arg:FieldType
            CASE DbFieldType.Currency
                RETURN SqlFieldDefinition{NULL, "Y", 8, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            CASE DbFieldType.Integer
                // A direct Integer or CAST keeps its storage type. Negation and
                // function results are numeric expressions, including for AVG.
                VAR operand := SqlExpressionContext.Unwrap(aggregateExpression:Argument)
                IF operand IS SqlFunctionCallExpressionContext .OR. ;
                   (operand IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op:Type == XTokenType.MINUS)
                    RETURN NumericAggregate(kind, "N", 16, 0)
                ENDIF
                RETURN SqlFieldDefinition{NULL, "I", 4, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            CASE DbFieldType.Double
            CASE DbFieldType.Number
            CASE DbFieldType.Float
                RETURN NumericAggregate(kind, arg:TypeCode, arg:Width, arg:Decimals)
            END SWITCH
        ENDIF
        RETURN SqlFieldDefinition{NULL, "N", 20, 4, NULL, (LONG)DBFFieldFlags.Nullable}

    INTERNAL STATIC METHOD NumericAggregate(kind AS XTokenType, code AS STRING, width AS INT, scale AS INT) AS SqlFieldDefinition
        IF kind == XTokenType.AVG
            IF RuntimeState.Dialect == XSharpDialect.FoxPro
                scale := Math.Max(scale, Math.Min(18, (INT)RuntimeState.Decimals))
                width := Math.Max(width, scale + 2)
            ELSEIF code != "B"
                scale := Math.Max(2, scale)
            ENDIF
        ENDIF
        RETURN SqlFunctionInference.Definition(code, IIF(code == "B", 8, Math.Max(16, width)), scale)
END CLASS

END NAMESPACE
