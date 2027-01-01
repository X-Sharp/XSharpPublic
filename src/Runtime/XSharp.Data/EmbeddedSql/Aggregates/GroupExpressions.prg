//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

// Match a GROUP BY slot without rendering or evaluating either expression.
// Identifiers follow binding rules. Literal content and operand order are significant.
INTERNAL STATIC CLASS SqlGroupExpression
    INTERNAL STATIC METHOD Matches(left AS SqlExpressionContext, right AS SqlExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>) AS LOGIC
        left := SqlExpressionContext.Unwrap(left)
        right := SqlExpressionContext.Unwrap(right)
        IF Object.ReferenceEquals(left, right)
            RETURN TRUE
        ENDIF
        IF left == NULL .OR. right == NULL .OR. left:GetType() != right:GetType()
            RETURN FALSE
        ENDIF
        IF left IS SqlNameExpressionContext VAR name
            VAR otherName := (SqlNameExpressionContext)right
            IF !String.Equals(name:Name, otherName:Name, StringComparison.OrdinalIgnoreCase)
                RETURN FALSE
            ENDIF
            VAR memory := name:IsMemoryVariable(aliases)
            IF memory != otherName:IsMemoryVariable(aliases)
                RETURN FALSE
            ELSEIF memory
                RETURN TRUE
            ENDIF
            VAR bound := SqlAliasScope.TryResolveName(name, aliases, OUT VAR source)
            IF bound != SqlAliasScope.TryResolveName(otherName, aliases, OUT VAR otherSource)
                RETURN FALSE
            ENDIF
            // Unresolved bracket identifiers are string literals to the macro compiler.
            IF !bound .AND. name:Name:StartsWith("[", StringComparison.Ordinal) .AND. ;
               !String.Equals(name:Name, otherName:Name, StringComparison.Ordinal)
                RETURN FALSE
            ENDIF
            RETURN String.Equals(IIF(bound, source, name:Table), IIF(bound, otherSource, otherName:Table), ;
                StringComparison.OrdinalIgnoreCase)
        ELSEIF left IS SqlLiteralExpressionContext VAR literal
            VAR otherLiteral := (SqlLiteralExpressionContext)right
            IF literal:Token:Type != otherLiteral:Token:Type
                RETURN FALSE
            ENDIF
            IF literal:Token:Type == XTokenType.DOLLAR
                RETURN String.Equals(literal:Token:StrValue, otherLiteral:Token:StrValue, StringComparison.Ordinal)
            ENDIF
            IF literal:Token:Type == XTokenType.STRING_CONST
                RETURN String.Equals(literal:DecodeString(), otherLiteral:DecodeString(), StringComparison.Ordinal)
            ENDIF
            RETURN String.Equals(literal:Token:Text, otherLiteral:Token:Text, StringComparison.OrdinalIgnoreCase)
        ELSEIF left IS SqlBinaryExpressionContext VAR binaryExpr
            VAR otherBinary := (SqlBinaryExpressionContext)right
            RETURN SameOperator(binaryExpr:Op, otherBinary:Op) .AND. Matches(binaryExpr:Left, otherBinary:Left, aliases) .AND. ;
                Matches(binaryExpr:Right, otherBinary:Right, aliases)
        ELSEIF left IS SqlPrefixExpressionContext VAR prefix
            VAR otherPrefix := (SqlPrefixExpressionContext)right
            RETURN SameOperator(prefix:Op, otherPrefix:Op) .AND. Matches(prefix:Expr, otherPrefix:Expr, aliases)
        ELSEIF left IS SqlCastExpressionContext VAR castExpr
            VAR otherCast := (SqlCastExpressionContext)right
            RETURN castExpr:TargetTypeToken == otherCast:TargetTypeToken .AND. ;
                castExpr:HasWidth == otherCast:HasWidth .AND. castExpr:Width == otherCast:Width .AND. ;
                castExpr:HasPrecision == otherCast:HasPrecision .AND. castExpr:Precision == otherCast:Precision .AND. ;
                castExpr:Nullable:HasValue == otherCast:Nullable:HasValue .AND. ;
                castExpr:Nullable:GetValueOrDefault() == otherCast:Nullable:GetValueOrDefault() .AND. ;
                Matches(castExpr:Expr, otherCast:Expr, aliases)
        ELSEIF left IS SqlCompositeExpressionContext VAR composite
            IF left IS SqlFunctionCallExpressionContext VAR callExpr
                VAR otherCall := (SqlFunctionCallExpressionContext)right
                IF callExpr:FunctionToken:Type != otherCall:FunctionToken:Type .OR. ;
                   !String.Equals(callExpr:FunctionToken:Text, otherCall:FunctionToken:Text, StringComparison.OrdinalIgnoreCase) .OR. ;
                   callExpr:AllowArray != otherCall:AllowArray .OR. callExpr:QualifiedArray != otherCall:QualifiedArray
                    RETURN FALSE
                ENDIF
            ENDIF
            RETURN MatchList(composite:Exprs, ((SqlCompositeExpressionContext)right):Exprs, aliases)
        ELSEIF left IS SqlOperatorExpressionContext VAR opExpr
            RETURN SameOperator(opExpr:Token, ((SqlOperatorExpressionContext)right):Token)
        ELSEIF left IS SqlIsNullExpressionContext VAR nullExpr
            VAR otherNull := (SqlIsNullExpressionContext)right
            RETURN nullExpr:IsNegated == otherNull:IsNegated .AND. Matches(nullExpr:Expr, otherNull:Expr, aliases)
        ELSEIF left IS SqlLikeExpressionContext VAR likeExpr
            VAR otherLike := (SqlLikeExpressionContext)right
            RETURN likeExpr:IsNegated == otherLike:IsNegated .AND. ;
                Matches(likeExpr:ValueExpression, otherLike:ValueExpression, aliases) .AND. ;
                Matches(likeExpr:PatternExpression, otherLike:PatternExpression, aliases) .AND. ;
                Matches(likeExpr:EscapeExpression, otherLike:EscapeExpression, aliases)
        ELSEIF left IS SqlBetweenExpressionContext VAR betweenExpr
            VAR otherBetween := (SqlBetweenExpressionContext)right
            RETURN betweenExpr:IsFunctionCall == otherBetween:IsFunctionCall .AND. ;
                betweenExpr:IsNegated == otherBetween:IsNegated .AND. ;
                Matches(betweenExpr:ValueExpression, otherBetween:ValueExpression, aliases) .AND. ;
                Matches(betweenExpr:LowerExpression, otherBetween:LowerExpression, aliases) .AND. ;
                Matches(betweenExpr:UpperExpression, otherBetween:UpperExpression, aliases)
        ELSEIF left IS SqlInListExpressionContext VAR membership
            VAR otherList := (SqlInListExpressionContext)right
            RETURN membership:IsNegated == otherList:IsNegated .AND. ;
                Matches(membership:ValueExpression, otherList:ValueExpression, aliases) .AND. ;
                MatchList(membership:Items, otherList:Items, aliases)
        ELSEIF left IS SqlSimpleExpressionContext VAR macroExpr
            // Opaque macro tokens have no SQL binding information.
            VAR tokens := ((SqlSimpleExpressionContext)right):Tokens
            IF macroExpr:Tokens:Count != tokens:Count
                RETURN FALSE
            ENDIF
            FOR VAR i := 0 TO tokens:Count - 1
                IF macroExpr:Tokens[i]:Type != tokens[i]:Type .OR. ;
                   !String.Equals(macroExpr:Tokens[i]:Text, tokens[i]:Text, StringComparison.Ordinal)
                    RETURN FALSE
                ENDIF
            NEXT
            RETURN TRUE
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD SameOperator(left AS XToken, right AS XToken) AS LOGIC
        RETURN SqlExpressionAnalysis.CanonicalOperator(left:Type) == SqlExpressionAnalysis.CanonicalOperator(right:Type)

    PRIVATE STATIC METHOD MatchList(left AS IList<SqlExpressionContext>, right AS IList<SqlExpressionContext>, ;
        aliases AS IDictionary<STRING,STRING>) AS LOGIC
        IF left:Count != right:Count
            RETURN FALSE
        ENDIF
        FOR VAR i := 0 TO left:Count - 1
            IF !Matches(left[i], right[i], aliases)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE
END CLASS

END NAMESPACE
