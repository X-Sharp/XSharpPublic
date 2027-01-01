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
USING XSharp.Data.Sql

BEGIN NAMESPACE XSharp.Parsers

CLASS SqlSimpleExpressionContext INHERIT SqlExpressionContext
    PROPERTY Tokens AS IList<XToken> AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        FOREACH VAR t IN Tokens
            RenderToken(sb, t)
        NEXT
END CLASS

/// A literal has a single token with known SQL value semantics. Simple
/// expressions are reserved for opaque macro-compiler input.
CLASS SqlLiteralExpressionContext INHERIT SqlExpressionContext
    PROPERTY Token AS XToken AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, Token)
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF Token == NULL
            RETURN
        ENDIF
        IF Token:Type == XTokenType.DOLLAR
            sb:Append(Token:Leadingws):Append(Token:StrValue)
            RETURN
        ENDIF
        IF Token:Type == XTokenType.NULL
            sb:Append(Token:Leadingws)
            sb:Append(".NULL.")
            RETURN
        ENDIF
        IF Token:Type == XTokenType.STRING_CONST
            VAR decoded := SELF:DecodeString(TRUE)
            IF decoded != NULL
                sb:Append(Token:Leadingws)
                AppendLiteralValue(sb, decoded)
                RETURN
            ENDIF
        ENDIF
        RenderToken(sb, Token)

    // Double quotes have already been promoted to STRING_CONST in expression position.
    // Only the opening delimiter can be escaped by doubling it.
    INTERNAL METHOD DecodeString(forRendering := FALSE AS LOGIC) AS STRING
        VAR raw := SELF:Token:Text
        IF raw == NULL .OR. raw:Length < 2
            RETURN NULL
        ENDIF
        VAR national := (raw[0] == c'N' .OR. raw[0] == c'n') .AND. raw[1] == c'\''
        VAR start := IIF(national, 2, 1)
        VAR quote := raw[start - 1]
        IF raw:Length <= start .OR. (quote != c'\'' .AND. quote != c'"') .OR. raw[raw:Length - 1] != quote
            RETURN NULL
        ENDIF
        VAR length := raw:Length - start - 1
        VAR escaped := IIF(quote == c'\'', "''", e"\"\"")
        VAR doubled := raw:IndexOf(escaped, start, length, StringComparison.Ordinal) >= 0
        // The macro compiler can consume ordinary literals directly.
        IF forRendering .AND. !national .AND. !doubled
            RETURN NULL
        ENDIF
        VAR inner := raw:Substring(start, length)
        RETURN IIF(doubled, inner:Replace(escaped, IIF(quote == c'\'', "'", e"\"")), inner)
END CLASS

/// A comparison-chain operator is syntax, not an opaque macro expression.
CLASS SqlOperatorExpressionContext INHERIT SqlExpressionContext
    PROPERTY Token AS XToken AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, Token)
END CLASS

CLASS SqlWildcardExpressionContext INHERIT SqlExpressionContext
    // An optional table alias restricts expansion to that FROM source.
    PROPERTY Table AS STRING AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        IF !String.IsNullOrEmpty(Table)
            sb:Append(Table)
            sb:Append(".")
        ENDIF
        sb:Append("*")
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderString(sb)
END CLASS

CLASS SqlNameExpressionContext INHERIT SqlExpressionContext
    PROPERTY Tokens AS IList<XToken> AUTO
    PROPERTY Table AS STRING AUTO
    PROPERTY Name AS STRING AUTO
    CONSTRUCTOR()
        RETURN

    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        IF Tokens != NULL
            FOREACH VAR token IN Tokens
                RenderToken(sb, token)
            NEXT
        ENDIF

    METHOD IsMemoryVariable(tableAliases AS IDictionary<STRING,STRING>) AS LOGIC
        RETURN SqlAliasScope.IsMemoryVariable(SELF:Table, tableAliases)

    // Called after field lookup. An explicit memory variable never falls back to a literal.
    INTERNAL METHOD TryResolveVariableOrConstant(value OUT USUAL, isConstant OUT LOGIC) AS LOGIC
        isConstant := FALSE
        IF XSharp.MemVar.TryGet(Name, OUT value)
            RETURN TRUE
        ENDIF
        IF !String.IsNullOrEmpty(Table)
            RETURN FALSE
        ENDIF
        VAR kind := SqlDialectEvaluator.LookupLogicalConstant(Name)
        isConstant := kind != XTokenType.UNRECOGNIZED
        IF isConstant
            value := kind == XTokenType.TRUE_CONST
        ENDIF
        RETURN isConstant

    METHOD TryResolveQualifier(tableAliases AS IDictionary<STRING,STRING>, tableName OUT STRING) AS LOGIC
        RETURN SqlAliasScope.TryResolveQualifier(SELF:Table, tableAliases, OUT tableName)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF !SqlAliasScope.TryResolveName(SELF, tableAliases, OUT VAR tableName) .AND. !String.IsNullOrEmpty(Table)
            IF !SELF:IsMemoryVariable(tableAliases)
                SELF:RenderString(sb)
                RETURN
            ENDIF
            tableName := Table
        ENDIF
        IF Tokens != NULL .AND. Tokens:Count > 0
            sb:Append(Tokens[0]:Leadingws)
        ENDIF
        IF !String.IsNullOrEmpty(tableName)
            sb:Append(tableName):Append("->")
        ELSEIF SELF:TryResolveVariableOrConstant(OUT VAR value, OUT VAR isConstant) .AND. isConstant
            // The macro compiler does not recognize all host abbreviations.
            AppendLiteralValue(sb, value)
            RETURN
        ENDIF
        // The macro compiler recognizes these operators and literals even after ->.
        IF SqlDialectEvaluator.LookupLogicalConstant(Name) != XTokenType.UNRECOGNIZED .OR. ;
           !String.IsNullOrEmpty(Name) .AND. XSqlLexer.aKeywords:TryGetValue(Name, OUT VAR kind) .AND. ;
           (kind == XTokenType.AND .OR. kind == XTokenType.OR .OR. kind == XTokenType.NOT .OR. kind == XTokenType.NULL)
            sb:Append("@@")
        ENDIF
        sb:Append(Name)

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        IF SqlAliasScope.TryResolveName(SELF, tableAliases, OUT VAR tableName, result)
            result:Add(tableName)
        ENDIF
        RETURN result
END CLASS
END NAMESPACE
