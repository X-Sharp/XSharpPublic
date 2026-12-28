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

CLASS SqlInListExpressionContext INHERIT SqlExpressionContext
    PROPERTY ValueExpression AS SqlExpressionContext AUTO
    PROPERTY Items AS IList<SqlExpressionContext> AUTO
    PROPERTY IsNegated AS LOGIC AUTO
    CONSTRUCTOR()
        Items := List<SqlExpressionContext>{}
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:ValueExpression != NULL
            visitor(SELF:ValueExpression)
        ENDIF
        IF SELF:Items != NULL
            FOREACH VAR item IN SELF:Items
                IF item != NULL
                    visitor(item)
                ENDIF
            NEXT
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SELF:RenderResolved(sb, NULL)
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderResolved(sb, tableAliases)
    PRIVATE METHOD RenderResolved(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF IsNegated
            sb:Append("(!")
        ENDIF
        sb:Append("INLIST(")
        IF tableAliases == NULL
            ValueExpression:RenderString(sb)
        ELSE
            ValueExpression:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(", ")
        LOCAL first := TRUE AS LOGIC
        FOREACH VAR item IN Items
            IF !first
                sb:Append(", ")
            ENDIF
            IF tableAliases == NULL
                item:RenderString(sb)
            ELSE
                item:RenderStringWithFieldResolution(sb, tableAliases)
            ENDIF
            first := FALSE
        NEXT
        sb:Append(")")
        IF IsNegated
            sb:Append(")")
        ENDIF
    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        FOREACH VAR dep IN ValueExpression:GetTableDependencies(tableAliases)
            IF !result:Contains(dep)
                result:Add(dep)
            ENDIF
        NEXT
        FOREACH VAR item IN Items
            FOREACH VAR dep IN item:GetTableDependencies(tableAliases)
                IF !result:Contains(dep)
                    result:Add(dep)
                ENDIF
            NEXT
        NEXT
        RETURN result
END CLASS

CLASS SqlIsNullExpressionContext INHERIT SqlExpressionContext
    PROPERTY Expr AS SqlExpressionContext AUTO
    PROPERTY IsNegated AS LOGIC AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Expr != NULL
            visitor(SELF:Expr)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        IF Expr != NULL
            Expr:RenderString(sb)
        ENDIF
        sb:Append(IIF(IsNegated, " IS NOT NULL", " IS NULL"))
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF IsNegated
            sb:Append("(!ISNULL(")
        ELSE
            sb:Append("ISNULL(")
        ENDIF
        IF Expr != NULL
            Expr:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(IIF(IsNegated, "))", ")"))
    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        IF Expr != NULL
            RETURN Expr:GetTableDependencies(tableAliases)
        ENDIF
        RETURN List<STRING>{}
END CLASS

CLASS SqlLikeExpressionContext INHERIT SqlExpressionContext
    PROPERTY ValueExpression AS SqlExpressionContext AUTO
    PROPERTY PatternExpression AS SqlExpressionContext AUTO
    PROPERTY EscapeExpression AS SqlExpressionContext AUTO
    PROPERTY IsNegated AS LOGIC AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:ValueExpression != NULL
            visitor(SELF:ValueExpression)
        ENDIF
        IF SELF:PatternExpression != NULL
            visitor(SELF:PatternExpression)
        ENDIF
        IF SELF:EscapeExpression != NULL
            visitor(SELF:EscapeExpression)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        IF ValueExpression != NULL
            ValueExpression:RenderString(sb)
        ENDIF
        sb:Append(IIF(IsNegated, " NOT LIKE ", " LIKE "))
        IF PatternExpression != NULL
            PatternExpression:RenderString(sb)
        ENDIF
        IF EscapeExpression != NULL
            sb:Append(" ESCAPE ")
            EscapeExpression:RenderString(sb)
        ENDIF
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF ValueExpression != NULL
            ValueExpression:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(IIF(IsNegated, " NOT LIKE ", " LIKE "))
        IF PatternExpression != NULL
            PatternExpression:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        IF EscapeExpression != NULL
            sb:Append(" ESCAPE ")
            EscapeExpression:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        SELF:ForEachChild({ child =>
            FOREACH VAR dep IN child:GetTableDependencies(tableAliases)
                IF !result:Contains(dep)
                    result:Add(dep)
                ENDIF
            NEXT
        })
        RETURN result
END CLASS

CLASS SqlBetweenExpressionContext INHERIT SqlExpressionContext
    PROPERTY ValueExpression AS SqlExpressionContext AUTO
    PROPERTY LowerExpression AS SqlExpressionContext AUTO
    PROPERTY UpperExpression AS SqlExpressionContext AUTO
    PROPERTY IsNegated AS LOGIC AUTO
    PROPERTY IsFunctionCall AS LOGIC AUTO
    INTERNAL PROPERTY FunctionLeadingWhitespace AS STRING AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:ValueExpression != NULL
            visitor(SELF:ValueExpression)
        ENDIF
        IF SELF:LowerExpression != NULL
            visitor(SELF:LowerExpression)
        ENDIF
        IF SELF:UpperExpression != NULL
            visitor(SELF:UpperExpression)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SELF:RenderRange(sb, NULL)
        RETURN

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderRange(sb, tableAliases)
        RETURN

    PRIVATE METHOD RenderRange(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF SELF:IsFunctionCall
            sb:Append(SELF:FunctionLeadingWhitespace):Append("BETWEEN(")
        ENDIF
        SELF:ValueExpression?:RenderStringWithFieldResolution(sb, tableAliases)
        sb:Append(IIF(SELF:IsFunctionCall, ", ", IIF(SELF:IsNegated, " NOT BETWEEN ", " BETWEEN ")))
        SELF:LowerExpression?:RenderStringWithFieldResolution(sb, tableAliases)
        sb:Append(IIF(SELF:IsFunctionCall, ", ", " AND "))
        SELF:UpperExpression?:RenderStringWithFieldResolution(sb, tableAliases)
        IF SELF:IsFunctionCall
            sb:Append(")")
        ENDIF
        RETURN
    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        FOREACH VAR child IN <SqlExpressionContext>{ValueExpression, LowerExpression, UpperExpression}
            IF child != NULL
                FOREACH VAR dep IN child:GetTableDependencies(tableAliases)
                    IF !result:Contains(dep)
                        result:Add(dep)
                    ENDIF
                NEXT
            ENDIF
        NEXT
        RETURN result
END CLASS
END NAMESPACE
