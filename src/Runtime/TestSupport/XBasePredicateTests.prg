//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Reflection
USING XSharp.Parsers
USING Xunit
USING Check := Xunit.Assert

BEGIN NAMESPACE XSharp.TestSupport

PUBLIC CLASS XBasePredicateTests
    PRIVATE STATIC METHOD Parse(source AS STRING) AS SqlExpressionContext
        VAR parser := TYPEOF(SQLParser):Assembly:GetType("XSharp.Parsers.XBasePredicateParser", TRUE)
        VAR methodInfo := parser:GetMethod("TryParse", BindingFlags.Static | BindingFlags.NonPublic)
        RETURN (SqlExpressionContext)methodInfo:Invoke(NULL, <OBJECT>{source})

    [Fact];
    PUBLIC METHOD SharedGrammar() AS VOID
        VAR tree := (SqlLogicExpressionContext)Parse("FIELD->select = -1 .OR. 3 < t->order .aNd. (t->id <= (+9))")
        Check.Equal(XTokenType.OR, tree:Op:Type)
        VAR cmp := (SqlCompareExpressionContext)tree:Left
        VAR fieldRef := (SqlNameExpressionContext)cmp:Left
        Check.Equal("select", fieldRef:Name)
        Check.Equal(XTokenType.ALIAS, fieldRef:Tokens[1]:Type)
        Check.Equal(XTokenType.MINUS, ((SqlPrefixExpressionContext)cmp:Right):Op:Type)
        VAR pair := (SqlLogicExpressionContext)tree:Right
        Check.Equal(XTokenType.AND, pair:Op:Type)
        Check.Equal(XTokenType.LT, ((SqlCompareExpressionContext)pair:Left):Op:Type)
        Check.True(pair:Right IS SqlParenExpressionContext)
        Check.NotNull(Parse("  id == 0  "))
        RETURN

    [Theory, InlineData(""), InlineData("id"), InlineData("id ="), InlineData("id = 1 extra"), ;
        InlineData("id=2; id=1"), InlineData("id=1 && comment"), InlineData("id=1 /*"), ;
        InlineData("id = 1 .OR."), InlineData("(id = 1"), InlineData("id = 1 = 2"), ;
        InlineData("id = &variable"), InlineData("id = SomeCall()"), InlineData("id = (SELECT id FROM t)"), ;
        InlineData("id BETWEEN 1 AND 2"), InlineData("id = 1.5"), InlineData("id = 2147483648")];
    PUBLIC METHOD Unsupported(source AS STRING) AS VOID
        Check.Null(Parse(source))
        RETURN

    [Fact];
    PUBLIC METHOD DepthLimits() AS VOID
        Check.Null(Parse(String{c'(', 129} + "id = 1" + String{c')', 129}))
        Check.Null(Parse("id = " + String{c'+', 130} + "1"))
        RETURN
END CLASS

END NAMESPACE
