//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL STATIC CLASS XBasePredicateBinder
    // The compiler recognizes abbreviated memory-variable qualifiers in several dialects.
    PRIVATE STATIC INITONLY ReservedAliases := HashSet<STRING>{<STRING>{ ;
        "M", "MEMV", "MEMVA", "MEMVAR", "_MEM", "_MEMV", "_MEMVA", "_MEMVAR", "_UNKNOWN"}, ;
        StringComparer.OrdinalIgnoreCase} AS HashSet<STRING>

    // Validate both sides before folding. A constant must never hide an unsafe binding.
    INTERNAL STATIC METHOD Bind(expression AS SqlExpressionContext, rdd AS IRdd) AS SqlExpressionContext
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLiteralExpressionContext VAR literal
            RETURN IIF(literal:Token:Type == XTokenType.TRUE_CONST .OR. literal:Token:Type == XTokenType.FALSE_CONST, literal, NULL)
        ENDIF
        IF expression IS SqlPrefixExpressionContext VAR prefix .AND. ;
           ExpressionAnalysis.CanonicalOperator(prefix:Op:Type) == XTokenType.NOT
            RETURN Negate(Bind(prefix:Expr, rdd))
        ENDIF
        IF expression IS SqlLogicExpressionContext VAR pair
            VAR op := pair:Op:Type
            VAR lhs := Bind(pair:Left, rdd)
            VAR rhs := Bind(pair:Right, rdd)
            IF lhs == NULL .OR. rhs == NULL .OR. ;
               (op != XTokenType.AND .AND. op != XTokenType.OR .AND. op != XTokenType.LOGIC_XOR)
                RETURN NULL
            ENDIF
            IF lhs IS SqlLiteralExpressionContext VAR leftValue
                RETURN Fold(op, leftValue, rhs)
            ENDIF
            IF rhs IS SqlLiteralExpressionContext VAR rightValue
                RETURN Fold(op, rightValue, lhs)
            ENDIF
            IF lhs != pair:Left .OR. rhs != pair:Right
                RETURN SqlLogicExpressionContext{}{Left := lhs, Op := pair:Op, Right := rhs}
            ENDIF
            RETURN pair
        ENDIF
        IF expression IS SqlCompareExpressionContext VAR cmp
            RETURN BindComparison(cmp, rdd)
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD Fold(op AS XTokenType, literal AS SqlLiteralExpressionContext, ;
        other AS SqlExpressionContext) AS SqlExpressionContext
        VAR value := literal:Token:Type == XTokenType.TRUE_CONST
        IF op == XTokenType.LOGIC_XOR
            RETURN IIF(value, Negate(other), other)
        ENDIF
        IF (op == XTokenType.AND .AND. !value) .OR. (op == XTokenType.OR .AND. value)
            RETURN literal
        ENDIF
        RETURN other

    PRIVATE STATIC METHOD Negate(expression AS SqlExpressionContext) AS SqlExpressionContext
        IF expression == NULL
            RETURN NULL
        ENDIF
        IF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN prefix:Expr
        ENDIF
        IF expression IS SqlLiteralExpressionContext VAR literal
            VAR kind := IIF(literal:Token:Type == XTokenType.TRUE_CONST, XTokenType.FALSE_CONST, XTokenType.TRUE_CONST)
            RETURN SqlLiteralExpressionContext{}{Token := XToken{NULL, kind, 0, 0, NULL, XChannel.Default}}
        ENDIF
        RETURN SqlPrefixExpressionContext{}{Op := XToken{NULL, XTokenType.NOT, 0, 0, NULL, XChannel.Default}, Expr := expression}

    PRIVATE STATIC METHOD BindComparison(cmp AS SqlCompareExpressionContext, rdd AS IRdd) AS SqlExpressionContext
        VAR op := cmp:Op:Type
        IF op != XTokenType.EQ .AND. op != XTokenType.EEQ .AND. !QueryOptimizer.IsRangeOperator(op)
            RETURN NULL
        ENDIF
        VAR fieldOnLeft := ExpressionAnalysis.TryExtractIntLiteral(cmp:Right, OUT VAR _)
        IF !fieldOnLeft .AND. !ExpressionAnalysis.TryExtractIntLiteral(cmp:Left, OUT VAR _)
            RETURN NULL
        ENDIF
        VAR operand := SqlExpressionContext.Unwrap(IIF(fieldOnLeft, cmp:Left, cmp:Right))
        IF !(operand IS SqlNameExpressionContext VAR name)
            RETURN NULL
        ENDIF
        VAR bound := BindField(name, rdd)
        IF bound == NULL
            RETURN NULL
        ENDIF
        IF bound == name
            RETURN cmp
        ENDIF
        RETURN SqlCompareExpressionContext{}{Left := IIF(fieldOnLeft, bound, cmp:Left), Op := cmp:Op, ;
            Right := IIF(fieldOnLeft, cmp:Right, bound)}

    PRIVATE STATIC METHOD BindField(name AS SqlNameExpressionContext, rdd AS IRdd) AS SqlExpressionContext
        IF !TargetsCurrentArea(name, rdd:Alias)
            RETURN NULL
        ENDIF
        VAR pos := rdd:FieldIndex(Identifier(name:Name))
        IF pos <= 0
            RETURN NULL
        ENDIF
        VAR field := rdd:GetField(pos)
        // Classic DBFCDX stores integral values in Numeric columns. The
        // shared key binder also rejects signed-zero boundaries for these.
        VAR integral := field:FieldType == DbFieldType.Integer .AND. field:Length == 4
        VAR numericKey := field:FieldType == DbFieldType.Number .AND. field:Decimals == 0 .AND. ;
            field:Length <= 9 .AND. RuntimeState.FloatDelta == 0
        IF field:IsNullable .OR. !(integral .OR. numericKey)
            RETURN NULL
        ENDIF

        // Give the index planner one physical field identity without changing the parsed tree.
        VAR physical := String.Equals(name:Name, field:Name, StringComparison.OrdinalIgnoreCase)
        IF physical .AND. String.Equals(name:Table, rdd:Alias, StringComparison.OrdinalIgnoreCase)
            RETURN name
        ENDIF
        IF !physical .AND. rdd:FieldIndex(field:Name) != pos
            RETURN NULL
        ENDIF
        RETURN SqlNameExpressionContext{}{Table := rdd:Alias, Name := field:Name, Tokens := name:Tokens}

    PRIVATE STATIC METHOD Identifier(text AS STRING) AS STRING
        RETURN IIF(text:StartsWith("@@", StringComparison.Ordinal), text:Substring(2), text)

    PRIVATE STATIC METHOD TargetsCurrentArea(name AS SqlNameExpressionContext, current AS STRING) AS LOGIC
        IF name:Tokens == NULL
            RETURN FALSE
        ENDIF
        IF name:Tokens:Count == 1
            RETURN String.IsNullOrEmpty(name:Table)
        ENDIF
        IF name:Tokens:Count != 3
            RETURN FALSE
        ENDIF
        VAR separator := name:Tokens[1]:Type
        VAR qualifier := Identifier(name:Table)
        IF separator == XTokenType.ALIAS .AND. ;
           (String.Equals(qualifier, "FIELD", StringComparison.OrdinalIgnoreCase) .OR. ;
            String.Equals(qualifier, "_FIELD", StringComparison.OrdinalIgnoreCase))
            RETURN TRUE
        ENDIF
        RETURN (separator == XTokenType.ALIAS .OR. separator == XTokenType.DOT) .AND. ;
            String.Equals(qualifier, current, StringComparison.OrdinalIgnoreCase) .AND. !ReservedAliases:Contains(qualifier)
END CLASS

END NAMESPACE
