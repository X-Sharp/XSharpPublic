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

// Recursive metadata inference shares the caller's bindings and schema cache.
// A function with no static definition keeps the runtime projection fallback.
INTERNAL PARTIAL STRUCTURE SqlFunctionInference
    INTERNAL Sampler AS SqlMetadataSampler
    INTERNAL InsideConstant AS LOGIC
    INTERNAL PROPERTY Aliases AS IDictionary<STRING,STRING> GET SELF:Sampler:Aliases
    INTERNAL INITONLY DerivedTables AS Dictionary<STRING,FoxSelectContext>
    INTERNAL INITONLY SubqueryResults AS SqlSubqueryResultStore
    INTERNAL INITONLY SchemaCache AS Dictionary<STRING, SqlFieldDefinition[]>

    INTERNAL CONSTRUCTOR(aliases AS IDictionary<STRING,STRING>, derivedTables AS Dictionary<STRING,FoxSelectContext>, ;
        subqueryResults AS SqlSubqueryResultStore, schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>, ;
        sampleBlank := FALSE AS LOGIC)
        SELF:Sampler := SqlMetadataSampler{aliases, sampleBlank}
        SELF:DerivedTables := derivedTables
        SELF:SubqueryResults := subqueryResults
        SELF:SchemaCache := schemaCache
        RETURN

    INTERNAL METHOD Argument(expression AS SqlExpressionContext, asOperand := TRUE AS LOGIC) AS SqlFieldDefinition
        RETURN SqlFieldInference.InferExpressionField(SqlExpressionContext.Unwrap(expression), SELF, asOperand, OUT VAR _)

    INTERNAL METHOD Operand(expression AS SqlExpressionContext, isNullLiteral := FALSE AS LOGIC) AS SqlExpressionDefinition
        expression := SqlExpressionContext.Unwrap(expression)
        IF isNullLiteral
            RETURN SqlExpressionDefinition{expression, NULL}
        ENDIF
        VAR field := SqlFieldInference.InferExpressionField(expression, SELF, TRUE, OUT VAR integerResult)
        IF !integerResult .AND. field != NULL .AND. RuntimeState.Dialect == XSharpDialect.FoxPro
            integerResult := SqlVfpDialectMetadata.IntegerOperand(expression, field)
        ENDIF
        RETURN SqlExpressionDefinition{expression, field, integerResult}

    INTERNAL STATIC METHOD Definition(typeCode AS STRING, width AS INT, decimals := 0 AS INT) AS SqlFieldDefinition
        RETURN SqlFieldDefinition{NULL, typeCode, width, decimals, NULL, (LONG)DBFFieldFlags.Nullable}

    INTERNAL METHOD ProjectionField(expression AS SqlExpressionContext, incompatible OUT LOGIC, ;
        checkValues OUT LOGIC, membership := FALSE AS LOGIC) AS SqlFieldDefinition
        VAR field := SELF:ResultField(expression, OUT incompatible, OUT checkValues, membership)
        RETURN SqlExpressionDefinition.OutputField(field)

    INTERNAL METHOD ResultField(expression AS SqlExpressionContext, incompatible OUT LOGIC, ;
        checkValues OUT LOGIC, membership := FALSE AS LOGIC) AS SqlFieldDefinition
        checkValues := FALSE
        IF SqlExpressionContext.Unwrap(expression) IS SqlFunctionCallExpressionContext VAR fn
            VAR field := SELF:Infer(fn, OUT incompatible, OUT VAR _)
            IF !membership .AND. fn:FunctionToken != NULL .AND. fn:Exprs?:Count >= 2
                VAR kind := fn:FunctionToken:Type
                IF SqlFunctionMetadata.IsConditional(kind) .OR. kind == XTokenType.FN_NVL .OR. kind == XTokenType.FN_EVL
                    RETURN SqlDialectMetadata.Current:ConditionalField(fn, SELF, field, OUT checkValues)
                ENDIF
            ENDIF
            RETURN field
        ENDIF
        incompatible := FALSE
        RETURN SELF:Argument(expression, FALSE)

    INTERNAL METHOD Infer(functionCall AS SqlFunctionCallExpressionContext, incompatible OUT LOGIC, integerResult OUT LOGIC) AS SqlFieldDefinition
        incompatible := FALSE
        integerResult := FALSE
        IF functionCall:FunctionToken == NULL
            RETURN NULL
        ENDIF
        VAR tokenType := functionCall:FunctionToken:Type
        VAR args := functionCall:Exprs
        LOCAL argCount := IIF(args != NULL, args:Count, 0) AS INT
        VAR temporal := TemporalType(tokenType, argCount)
        IF temporal != NULL
            RETURN Definition(temporal, 8)
        ENDIF

        SWITCH tokenType
        CASE XTokenType.ISNULL
        CASE XTokenType.INLIST
        CASE XTokenType.FN_EMPTY
        CASE XTokenType.FN_DELETED
        CASE XTokenType.BETWEEN
        CASE XTokenType.FN_BOF
        CASE XTokenType.FN_EOF
        CASE XTokenType.FN_FOUND
        CASE XTokenType.FN_ISALPHA
        CASE XTokenType.FN_ISDIGIT
        CASE XTokenType.FN_ISLOWER
        CASE XTokenType.FN_ISUPPER
        CASE XTokenType.FN_ISBLANK
        CASE XTokenType.FN_LIKE
            RETURN Definition("L", 1)
        CASE XTokenType.FN_NVL
        CASE XTokenType.FN_EVL
        CASE XTokenType.FN_IIF
        CASE XTokenType.FN_ICASE
        CASE XTokenType.MIN
        CASE XTokenType.MAX
            RETURN IIF(argCount >= 2, SELF:Widen(tokenType, args, OUT incompatible, OUT integerResult), NULL)
        END SWITCH
        VAR number := SqlDialectMetadata.Current:NumericResult(tokenType, args, SELF, OUT integerResult)
        IF number != NULL
            RETURN number
        ENDIF
        RETURN SELF:NumericField(tokenType, args, argCount, OUT integerResult) ?? ;
            SqlDialectMetadata.Current:CharacterField(functionCall, SELF) ?? SELF:CharacterField(tokenType, args, argCount)

    INTERNAL STATIC METHOD TemporalType(tokenType AS XTokenType, argCount AS INT) AS STRING
        SWITCH tokenType
        CASE XTokenType.FN_DATE
            RETURN IIF(argCount == 0 .OR. argCount == 3, "D", NULL)
        CASE XTokenType.FN_DATETIME
            RETURN IIF(argCount == 0 .OR. (argCount >= 3 .AND. argCount <= 6), "T", NULL)
        CASE XTokenType.FN_DTOT
            RETURN "T"
        CASE XTokenType.FN_TTOD
            RETURN "D"
        CASE XTokenType.FN_CTOD
        CASE XTokenType.FN_STOD
            RETURN IIF(argCount == 1, "D", NULL)
        CASE XTokenType.FN_CTOT
            RETURN IIF(argCount == 1, "T", NULL)
        CASE XTokenType.FN_GOMONTH
            RETURN IIF(argCount == 2, "D", NULL)
        END SWITCH
        RETURN NULL

END STRUCTURE

END NAMESPACE
