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

/// Aggregate call represented in the expression tree so SELECT, HAVING, and
/// ORDER BY consumers can distinguish it from an ordinary scalar function.
CLASS SqlAggregateExpressionContext INHERIT SqlExpressionContext
    PROPERTY FunctionToken AS XToken AUTO
    PROPERTY Argument AS SqlExpressionContext AUTO
    PROPERTY IsStar AS LOGIC AUTO
    PROPERTY IsDistinct AS LOGIC AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Argument != NULL
            visitor(SELF:Argument)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, FunctionToken)
        sb:Append("(")
        IF IsDistinct
            sb:Append("DISTINCT ")
        ENDIF
        IF IsStar
            sb:Append("*")
        ELSEIF Argument != NULL
            Argument:RenderString(sb)
        ENDIF
        sb:Append(")")
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        RenderToken(sb, FunctionToken)
        sb:Append("(")
        IF IsDistinct
            sb:Append("DISTINCT ")
        ENDIF
        IF IsStar
            sb:Append("*")
        ELSEIF Argument != NULL
            Argument:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(")")
    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        IF Argument != NULL
            RETURN Argument:GetTableDependencies(tableAliases)
        ENDIF
        RETURN List<STRING>{}
END CLASS

CLASS SqlCompositeExpressionContext INHERIT SqlExpressionContext
    PROPERTY Exprs AS IList<SqlExpressionContext> AUTO
    PROPERTY Names AS IList<SqlNameExpressionContext> AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Exprs != NULL
            FOREACH VAR child IN SELF:Exprs
                IF child != NULL
                    visitor(child)
                ENDIF
            NEXT
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        FOREACH VAR e IN Exprs
            e:RenderString(sb)
        NEXT

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        FOREACH VAR e IN Exprs
            e:RenderStringWithFieldResolution(sb, tableAliases)
        NEXT

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        FOREACH VAR e IN Exprs
            VAR deps := e:GetTableDependencies(tableAliases)
            FOREACH VAR dep IN deps
                IF !result:Contains(dep)
                    result:Add(dep)
                ENDIF
            NEXT
        NEXT
        RETURN result
END CLASS

/// Scalar function call whose inherited expression list contains its arguments.
CLASS SqlFunctionCallExpressionContext INHERIT SqlCompositeExpressionContext
    INTERNAL AllowArray AS LOGIC
    INTERNAL QualifiedArray AS LOGIC
    PROPERTY FunctionToken AS XToken AUTO
    CONSTRUCTOR()
        SELF:Exprs := List<SqlExpressionContext>{}
        SELF:Names := List<SqlNameExpressionContext>{}
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SELF:RenderFunctionCall(sb, NULL)
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, ;
        tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderFunctionCall(sb, tableAliases)

    PRIVATE METHOD RenderFunctionCall(sb AS StringBuilder, ;
        tableAliases AS IDictionary<STRING,STRING>) AS VOID
        VAR indexed := SELF:QualifiedArray .OR. (SELF:AllowArray .AND. ;
            XSharp.MemVar.TryGet(FunctionToken:Text, OUT VAR variable) .AND. IsArray(variable))
        IF indexed
            sb:Append("m->"):Append(FunctionToken:Text)
        ELSE
            RenderToken(sb, FunctionToken)
        ENDIF
        sb:Append(IIF(indexed, "[", "("))
        FOR LOCAL argumentIndex := 0 AS INT TO Exprs:Count - 1
            IF argumentIndex > 0
                sb:Append(", ")
            ENDIF
            SELF:AppendArgument(sb, argumentIndex, tableAliases)
        NEXT
        sb:Append(IIF(indexed, "]", ")"))

    PRIVATE METHOD AppendArgument(sb AS StringBuilder, argumentIndex AS INT, ;
        tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF tableAliases == NULL
            Exprs[argumentIndex]:RenderString(sb)
        ELSE
            Exprs[argumentIndex]:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF

END CLASS
END NAMESPACE
