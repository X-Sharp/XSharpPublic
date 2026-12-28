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

CLASS SqlParenExpressionContext INHERIT SqlExpressionContext
    PROPERTY Open AS XToken AUTO
    PROPERTY Expr AS SqlExpressionContext AUTO
    PROPERTY Close AS XToken AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Expr != NULL
            visitor(SELF:Expr)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, Open)
        Expr:RenderString(sb)
        RenderToken(sb, Close)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        RenderToken(sb, Open)
        Expr:RenderStringWithFieldResolution(sb, tableAliases)
        RenderToken(sb, Close)

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        RETURN Expr:GetTableDependencies(tableAliases)
END CLASS

CLASS SqlBinaryExpressionContext INHERIT SqlExpressionContext
    PROPERTY Left AS SqlExpressionContext AUTO
    PROPERTY Op AS XToken AUTO
    PROPERTY Right AS SqlExpressionContext AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Left != NULL
            visitor(SELF:Left)
        ENDIF
        IF SELF:Right != NULL
            visitor(SELF:Right)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        Left:RenderString(sb)
        RenderToken(sb, Op)
        Right:RenderString(sb)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        Left:RenderStringWithFieldResolution(sb, tableAliases)
        RenderToken(sb, Op)
        Right:RenderStringWithFieldResolution(sb, tableAliases)

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        VAR leftDeps := Left:GetTableDependencies(tableAliases)
        VAR rightDeps := Right:GetTableDependencies(tableAliases)

        // Add dependencies from left expression
        FOREACH VAR dep IN leftDeps
            IF !result:Contains(dep)
                result:Add(dep)
            ENDIF
        NEXT

        // Add dependencies from right expression
        FOREACH VAR dep IN rightDeps
            IF !result:Contains(dep)
                result:Add(dep)
            ENDIF
        NEXT

        RETURN result
END CLASS

CLASS SqlPrefixExpressionContext INHERIT SqlExpressionContext
    PROPERTY Op AS XToken AUTO
    PROPERTY Expr AS SqlExpressionContext AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Expr != NULL
            visitor(SELF:Expr)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, Op)
        Expr:RenderString(sb)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        RenderToken(sb, Op)
        Expr:RenderStringWithFieldResolution(sb, tableAliases)

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        RETURN Expr:GetTableDependencies(tableAliases)
END CLASS

CLASS SqlLogicExpressionContext INHERIT SqlBinaryExpressionContext
    CONSTRUCTOR()
        RETURN
END CLASS

CLASS SqlCompareExpressionContext INHERIT SqlBinaryExpressionContext
    CONSTRUCTOR()
        RETURN
END CLASS

CLASS SqlCastExpressionContext INHERIT SqlExpressionContext
    PROPERTY Expr AS SqlExpressionContext AUTO
    PROPERTY TargetTypeToken AS XTokenType AUTO
    PROPERTY TargetType AS STRING AUTO
    PROPERTY Width AS INT AUTO
    PROPERTY Precision AS INT AUTO
    PROPERTY HasWidth AS LOGIC AUTO
    PROPERTY HasPrecision AS LOGIC AUTO
    PROPERTY Nullable AS Nullable<LOGIC> AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Expr != NULL
            visitor(SELF:Expr)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        sb:Append("CAST(")
        IF Expr != NULL
            Expr:RenderString(sb)
        ENDIF
        sb:Append(" AS "):Append(TargetType)
        IF HasWidth
            sb:Append("("):Append(Width)
            IF HasPrecision
                sb:Append(","):Append(Precision)
            ENDIF
            sb:Append(")")
        ENDIF
        IF Nullable:HasValue
            sb:Append(IIF(Nullable:Value, " NULL", " NOT NULL"))
        ENDIF
        sb:Append(")")
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        sb:Append("CAST(")
        IF Expr != NULL
            Expr:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(" AS "):Append(TargetType)
        IF HasWidth
            sb:Append("("):Append(Width)
            IF HasPrecision
                sb:Append(","):Append(Precision)
            ENDIF
            sb:Append(")")
        ENDIF
        IF Nullable:HasValue
            sb:Append(IIF(Nullable:Value, " NULL", " NOT NULL"))
        ENDIF
        sb:Append(")")
    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        IF Expr != NULL
            RETURN Expr:GetTableDependencies(tableAliases)
        ENDIF
        RETURN List<STRING>{}
END CLASS
END NAMESPACE
