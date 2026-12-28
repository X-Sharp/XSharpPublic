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
    PRIVATE METHOD ParseCastExpression() AS SqlCastExpressionContext
        SELF:Promote(XTokenType.CAST)
        SELF:Consume() // CAST
        SELF:Consume() // (
        VAR innerExpr := SELF:ParseExpressionContext()
        IF innerExpr == NULL
            THROW ArgumentException{"Expected expression inside CAST(...)", "SQLParser"}
        ENDIF
        IF !SELF:Expect(XTokenType.AS)
            THROW ArgumentException{"Expected AS in CAST expression", "SQLParser"}
        ENDIF
        IF !SELF:Matches(XTokenType.ID)
            THROW ArgumentException{"Expected target type after AS in CAST expression", "SQLParser"}
        ENDIF
        VAR rawTypeToken := SELF:Lt1
        IF !castTypeTokens:TryGetValue(rawTypeToken:Text, OUT VAR targetTypeToken)
            THROW ArgumentException{"Unsupported CAST target type: " + rawTypeToken:Text:ToUpperInvariant(), "SQLParser"}
        ENDIF
        SELF:Promote(targetTypeToken)
        SELF:Consume()

        VAR castExpr := SqlCastExpressionContext{}
        castExpr:Expr := innerExpr
        castExpr:TargetTypeToken := targetTypeToken
        castExpr:TargetType := CastTypeCode(targetTypeToken)

        IF SELF:Expect(XTokenType.LPAREN)
            IF !SELF:Matches(XTokenType.NUMERIC_CONST) .OR. !Int32.TryParse(SELF:ConsumeAndGetText(), OUT VAR width)
                THROW ArgumentException{"Expected numeric width in CAST type specification", "SQLParser"}
            ENDIF
            castExpr:Width := width
            castExpr:HasWidth := TRUE
            IF SELF:Expect(XTokenType.COMMA)
                IF !SELF:Matches(XTokenType.NUMERIC_CONST) .OR. !Int32.TryParse(SELF:ConsumeAndGetText(), OUT VAR precision)
                    THROW ArgumentException{"Expected numeric precision in CAST type specification", "SQLParser"}
                ENDIF
                castExpr:Precision := precision
                castExpr:HasPrecision := TRUE
            ENDIF
            IF !SELF:Expect(XTokenType.RPAREN)
                THROW ArgumentException{"Expected ')' after CAST type width", "SQLParser"}
            ENDIF
        ENDIF

        IF SELF:Expect(XTokenType.NULL)
            castExpr:Nullable := TRUE
        ELSEIF SELF:Expect(XTokenType.NOT)
            IF !SELF:Expect(XTokenType.NULL)
                THROW ArgumentException{"Expected NULL after NOT in CAST expression", "SQLParser"}
            ENDIF
            castExpr:Nullable := FALSE
        ENDIF

        IF !SELF:Expect(XTokenType.RPAREN)
            THROW ArgumentException{"Expected ')' closing CAST expression", "SQLParser"}
        ENDIF
        RETURN castExpr

    PRIVATE STATIC METHOD CastTypeCode(targetTypeToken AS XTokenType) AS STRING
        SWITCH targetTypeToken
        CASE XTokenType.TYPE_CHAR
            RETURN "C"
        CASE XTokenType.TYPE_VARCHAR
            RETURN "V"
        CASE XTokenType.TYPE_NUMERIC
            RETURN "N"
        CASE XTokenType.TYPE_INTEGER
            RETURN "I"
        CASE XTokenType.TYPE_FLOAT
            RETURN "F"
        CASE XTokenType.TYPE_DOUBLE
            RETURN "B"
        CASE XTokenType.TYPE_CURRENCY
            RETURN "Y"
        CASE XTokenType.TYPE_DATE
            RETURN "D"
        CASE XTokenType.TYPE_DATETIME
            RETURN "T"
        CASE XTokenType.TYPE_LOGICAL
            RETURN "L"
        CASE XTokenType.TYPE_MEMO
            RETURN "M"
        OTHERWISE
            RETURN NULL
        END SWITCH
END CLASS
END NAMESPACE
