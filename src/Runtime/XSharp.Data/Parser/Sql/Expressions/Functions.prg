//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING System.Linq
USING System.Text
USING XSharp.Data.Query
USING XSharp.Data.Sql
using XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Parsers

PARTIAL CLASS SQLParser
    PRIVATE METHOD AddExpressionNames(expression AS SqlExpressionContext, ;
        names AS IList<SqlNameExpressionContext>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpression
            names:Add(nameExpression)
            RETURN
        ENDIF
        expression:ForEachChild({ child => SELF:AddExpressionNames(child, names) })
        RETURN

    PRIVATE METHOD TryParseAggregateCall(result OUT SqlExpressionContext) AS LOGIC
        IF !SELF:TryConsumeFunction(OUT VAR functionToken, aggregateFunctions)
            result := NULL
            RETURN FALSE
        ENDIF

        SELF:Consume() // opening parenthesis
        VAR aggregate := SqlAggregateExpressionContext{} { ;
            FunctionToken := functionToken }
        LOCAL hasAllModifier := FALSE AS LOGIC
        IF SELF:Expect(XTokenType.DISTINCT)
            aggregate:IsDistinct := TRUE
        ELSEIF SELF:TryPromote(OUT VAR _, XTokenType.ALL)
            hasAllModifier := TRUE
        ENDIF
        IF SELF:Matches(XTokenType.MULT)
            IF aggregate:IsDistinct
                THROW ArgumentException{"DISTINCT cannot be used with '*' in aggregate " + functionToken:Text, "SQLParser"}
            ENDIF
            aggregate:IsStar := TRUE
            SELF:Consume()
        ELSE
            aggregate:Argument := SELF:ParseExpressionContext()
        ENDIF
        // VFP allows multi-argument scalar MIN(a, b, ...) and MAX(a, b, ...) calls.
        IF !aggregate:IsDistinct .AND. !hasAllModifier .AND. !aggregate:IsStar .AND. ;
           (functionToken:Type == XTokenType.MIN .OR. functionToken:Type == XTokenType.MAX) .AND. ;
           SELF:Expect(XTokenType.COMMA)
            VAR scalarCall := SqlFunctionCallExpressionContext{} { ;
                FunctionToken := functionToken }
            IF aggregate:Argument != NULL
                scalarCall:Exprs:Add(aggregate:Argument)
                SELF:AddExpressionNames(aggregate:Argument, scalarCall:Names)
            ENDIF
            SELF:ParseRemainingFunctionArguments(scalarCall)
            result := scalarCall
            RETURN TRUE
        ENDIF
        IF !SELF:Expect(XTokenType.RPAREN)
            THROW ArgumentException{"Expected closing parenthesis for aggregate " + functionToken:Text,"SQLParser"}
        ENDIF
        IF SELF:_parsingAutoIncrement
            THROW ArgumentException{"AUTOINC does not allow aggregate functions", "SQLParser"}
        ENDIF
        result := aggregate
        RETURN TRUE

    PRIVATE METHOD TryParseSpecialFunctionCall(functionCall OUT SqlFunctionCallExpressionContext) AS LOGIC
        IF !SELF:TryConsumeFunction(OUT VAR functionToken, specialFunctions)
            functionCall := NULL
            RETURN FALSE
        ENDIF
        functionCall := SELF:ParseFunctionArguments(functionToken)
        RETURN TRUE

    PRIVATE METHOD ParseGenericFunctionCall() AS SqlFunctionCallExpressionContext
        IF scalarFunctions:TryGetValue(SELF:Lt1:Text, OUT VAR fnType)
            SELF:Promote(fnType)
        ENDIF
        VAR functionToken := SELF:ConsumeAndGet()
        RETURN SELF:ParseFunctionArguments(functionToken)

    PRIVATE METHOD ParseFunctionArguments(functionToken AS XToken) AS SqlFunctionCallExpressionContext
        SELF:Consume() // opening parenthesis
        VAR functionCall := SqlFunctionCallExpressionContext{} { ;
            FunctionToken := functionToken }
        functionCall:AllowArray := SELF:_parsingAutoIncrement .AND. functionToken:Type == XTokenType.ID
        IF !SELF:Matches(XTokenType.RPAREN)
            SELF:ParseRemainingFunctionArguments(functionCall)
        ELSEIF !SELF:Expect(XTokenType.RPAREN)
            THROW ArgumentException{"Expected closing parenthesis for function " + ;
                functionToken:Text, "SQLParser"}
        ENDIF
        ValidateFunctionArity(functionToken, functionCall:Exprs:Count)
        RETURN functionCall

    PRIVATE STATIC METHOD ValidateFunctionArity(functionToken AS XToken, count AS INT) AS VOID
        IF SqlFunctionMetadata.TryGetSqlScalarArity(functionToken:Type, OUT VAR minimum, OUT VAR maximum) .AND. ;
           (count < minimum .OR. count > maximum)
            SWITCH functionToken:Type
            CASE XTokenType.FN_MOD
                IF count < minimum
                    THROW SqlErrors.Create(SqlErrorCode.TooFewArguments, "Too few arguments.")
                ENDIF
                THROW SqlErrors.Create(SqlErrorCode.TooManyArguments, "Too many arguments.")
            CASE XTokenType.INLIST
                THROW ArgumentException{"INLIST requires a value and at least one list item", "SQLParser"}
            CASE XTokenType.FN_ICASE
                THROW ArgumentException{"ICASE requires at least two arguments", "SQLParser"}
            CASE XTokenType.FN_VARTYPE
                THROW ArgumentException{"VARTYPE requires one or two arguments", "SQLParser"}
            END SWITCH
            VAR expected := IIF(minimum == 1, "one argument", IIF(minimum == 2, "two arguments", "three arguments"))
            THROW ArgumentException{functionToken:Text + " requires exactly " + expected, "SQLParser"}
        ENDIF
        RETURN

    PRIVATE METHOD ParseRemainingFunctionArguments(functionCall AS SqlFunctionCallExpressionContext) AS VOID
        IF SELF:Matches(XTokenType.RPAREN) .OR. SELF:Eos()
            THROW ArgumentException{"Expected function argument after comma", "SQLParser"}
        ENDIF
        DO WHILE TRUE
            VAR argument := SELF:ParseExpressionContext()
            IF argument == NULL
                THROW ArgumentException{"Expected function argument", "SQLParser"}
            ENDIF
            functionCall:Exprs:Add(argument)
            SELF:AddExpressionNames(argument, functionCall:Names)
            IF SELF:Expect(XTokenType.COMMA)
                IF SELF:Matches(XTokenType.RPAREN) .OR. SELF:Eos()
                    THROW ArgumentException{"Expected function argument after comma", "SQLParser"}
                ENDIF
                LOOP
            ENDIF
            EXIT
        ENDDO
        IF !SELF:Expect(XTokenType.RPAREN)
            THROW ArgumentException{"Expected closing parenthesis for function " + ;
                functionCall:FunctionToken:Text, "SQLParser"}
        ENDIF
        RETURN
END CLASS
END NAMESPACE
