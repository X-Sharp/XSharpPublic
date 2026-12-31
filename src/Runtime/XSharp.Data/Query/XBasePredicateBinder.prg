//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Sql
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL STATIC CLASS XBasePredicateBinder
    // Validate both sides before folding. A constant must never hide an unsafe binding.
    INTERNAL STATIC METHOD Bind(expression AS SqlExpressionContext, rdd AS IRdd) AS SqlExpressionContext
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLiteralExpressionContext VAR literal
            RETURN IIF(literal:Token:Type == XTokenType.TRUE_CONST .OR. literal:Token:Type == XTokenType.FALSE_CONST, literal, NULL)
        ENDIF
        IF expression IS SqlPrefixExpressionContext VAR prefix .AND. ;
           SqlExpressionAnalysis.CanonicalOperator(prefix:Op:Type) == XTokenType.NOT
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
        RETURN IIF(CanBindField(ComparisonField(expression), rdd), expression, NULL)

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

    PRIVATE STATIC METHOD ComparisonField(expression AS SqlExpressionContext) AS SqlNameExpressionContext
        IF expression IS SqlCompareExpressionContext VAR cmp
            SWITCH cmp:Op:Type
            CASE XTokenType.EQ
            CASE XTokenType.EEQ
            CASE XTokenType.LT
            CASE XTokenType.LTE
            CASE XTokenType.GT
            CASE XTokenType.GTE
                NOP
            OTHERWISE
                RETURN NULL
            END SWITCH
            IF SqlExpressionAnalysis.TryExtractIntLiteral(cmp:Right, OUT VAR _)
                RETURN SqlExpressionContext.Unwrap(cmp:Left) ASTYPE SqlNameExpressionContext
            ENDIF
            IF SqlExpressionAnalysis.TryExtractIntLiteral(cmp:Left, OUT VAR _)
                RETURN SqlExpressionContext.Unwrap(cmp:Right) ASTYPE SqlNameExpressionContext
            ENDIF
        ENDIF
        RETURN NULL

    // A bare identifier may refer to a captured local even when a field exists.
    PRIVATE STATIC METHOD CanBindField(name AS SqlNameExpressionContext, rdd AS IRdd) AS LOGIC
        IF name == NULL .OR. name:Tokens == NULL .OR. name:Tokens:Count != 3 .OR. name:Tokens[1]:Type != XTokenType.ALIAS .OR. ;
           (!String.Equals(name:Table, "FIELD", StringComparison.OrdinalIgnoreCase) .AND. ;
            !String.Equals(name:Table, rdd:Alias, StringComparison.OrdinalIgnoreCase)) .OR. ;
           String.Equals(name:Table, "MEMVAR", StringComparison.OrdinalIgnoreCase) .OR. ;
           String.Equals(name:Table, "_MEMVAR", StringComparison.OrdinalIgnoreCase)
            RETURN FALSE
        ENDIF
        VAR pos := rdd:FieldIndex(name:Name)
        IF pos <= 0
            RETURN FALSE
        ENDIF
        VAR field := rdd:GetField(pos)
        // Classic DBFCDX stores integral values in Numeric columns. The
        // shared key binder also rejects signed-zero boundaries for these.
        RETURN !field:IsNullable .AND. ((field:FieldType == DbFieldType.Integer .AND. field:Length == 4) .OR. ;
            (field:FieldType == DbFieldType.Number .AND. field:Decimals == 0 .AND. field:Length <= 9 .AND. ;
             RuntimeState.FloatDelta == 0))
END CLASS

END NAMESPACE
