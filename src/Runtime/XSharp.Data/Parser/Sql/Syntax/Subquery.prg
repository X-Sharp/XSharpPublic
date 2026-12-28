//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Text
USING System.Diagnostics
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Parsers

/// Shared expression node for scalar, EXISTS, IN, and quantified subqueries.
/// LeadingToken identifies the form: LPAREN for scalar expressions and the
/// introducing keyword for predicates.
CLASS SqlSubqueryExpressionContext INHERIT SqlExpressionContext
    PROPERTY LeadingToken AS XToken AUTO
    PROPERTY ValueExpression AS SqlExpressionContext AUTO
    PROPERTY Op AS XToken AUTO
    PROPERTY Subquery AS FoxSelectContext AUTO
    PROPERTY IsNegated AS LOGIC AUTO
    PROPERTY HasRows AS LOGIC AUTO
    PROPERTY Value AS USUAL AUTO
    PROPERTY ResultFieldDefinition AS ARRAY AUTO
    PROPERTY Values AS IList<USUAL> AUTO
    PROPERTY IsPrepared AS LOGIC AUTO

    CONSTRUCTOR()
        Values := NULL
        RETURN

    METHOD IsScalar() AS LOGIC
        RETURN LeadingToken != NULL .AND. LeadingToken:Type == XTokenType.LPAREN

    METHOD IsExists() AS LOGIC
        RETURN LeadingToken != NULL .AND. LeadingToken:Type == XTokenType.EXISTS

    METHOD IsIn() AS LOGIC
        RETURN LeadingToken != NULL .AND. LeadingToken:Type == XTokenType.IN

    METHOD IsQuantified() AS LOGIC
        RETURN LeadingToken != NULL .AND. ;
            (LeadingToken:Type == XTokenType.ANY .OR. LeadingToken:Type == XTokenType.SOME .OR. ;
             LeadingToken:Type == XTokenType.ALL)

    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:ValueExpression != NULL
            visitor(SELF:ValueExpression)
        ENDIF
        RETURN

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        IF ValueExpression != NULL
            RETURN ValueExpression:GetTableDependencies(tableAliases)
        ENDIF
        RETURN List<STRING>{}

    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SELF:RenderResolved(sb, NULL)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderResolved(sb, tableAliases)

    PRIVATE METHOD RenderResolved(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF SELF:IsIn()
            SELF:RenderMembershipPredicate(sb, tableAliases)
        ELSEIF SELF:IsExists()
            IF !IsPrepared
                THROW System.InvalidOperationException{"EXISTS subquery has not been prepared for execution"}
            ENDIF
            sb:Append(IIF(HasRows, ".T.", ".F."))
        ELSEIF SELF:IsScalar()
            IF !IsPrepared
                THROW System.InvalidOperationException{"Scalar subquery has not been prepared for execution"}
            ENDIF
            IF IsNil(Value) .OR. Value:IsNull
                sb:Append(".NULL.")
            ELSE
                SqlSubqueryExpressionContext.AppendValue(sb, Value)
            ENDIF
        ELSEIF SELF:IsQuantified()
            THROW System.InvalidOperationException{"Quantified subquery predicate must be evaluated as a WHERE predicate"}
        ELSE
            THROW System.InvalidOperationException{"Unknown subquery expression form"}
        ENDIF

    PRIVATE METHOD RenderMembershipPredicate(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF !IsPrepared .OR. Values == NULL
            THROW InvalidOperationException{"IN subquery has not been prepared for execution"}
        ENDIF
        IF Values:Count == 0
            sb:Append(IIF(IsNegated, ".T.", ".F."))
            RETURN
        ENDIF
        IF IsNegated
            sb:Append("(!")
        ENDIF
        sb:Append("INLIST(")
        SELF:AppendValueExpression(sb, tableAliases)
        sb:Append(", ")
        SELF:AppendValues(sb)
        sb:Append(")")
        IF IsNegated
            sb:Append(")")
        ENDIF

    PRIVATE METHOD AppendValueExpression(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF tableAliases == NULL
            ValueExpression:RenderString(sb)
        ELSE
            ValueExpression:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        RETURN

    PRIVATE METHOD AppendValues(sb AS StringBuilder) AS VOID
        LOCAL first := TRUE AS LOGIC
        FOREACH VAR value IN Values
            IF !first
                sb:Append(", ")
            ENDIF
            SqlSubqueryExpressionContext.AppendValue(sb, value)
            first := FALSE
        NEXT
        RETURN

    STATIC METHOD AppendValue(sb AS StringBuilder, value AS USUAL) AS VOID
        AppendLiteralValue(sb, value)
        RETURN
END CLASS
END NAMESPACE
