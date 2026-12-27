//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Query
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

/// Facts gathered from one structured expression tree. Subquery SELECT bodies
/// are separate scopes; only the subquery's value expression is visited here.
INTERNAL CLASS SqlExpressionFacts
    INTERNAL SubqueryCount AS INT
    INTERNAL ScalarSubquery AS SqlSubqueryExpressionContext
    INTERNAL ContainsSubquery AS LOGIC
    INTERNAL PROPERTY StableForJoin AS LOGIC GET !SELF:ContainsSubquery .AND. !SELF:ContainsPotentiallyVolatileOperation
    INTERNAL ContainsSqlOperation AS LOGIC
    INTERNAL ContainsFunction AS LOGIC
    INTERNAL ContainsArithmetic AS LOGIC
    INTERNAL ContainsPotentiallyVolatileOperation AS LOGIC
END CLASS

INTERNAL STATIC CLASS SqlExpressionAnalysis
    PRIVATE STATIC INITONLY Empty := SqlExpressionFacts{} AS SqlExpressionFacts

    INTERNAL STATIC METHOD IsIndexLiteral(expression AS SqlExpressionContext) AS LOGIC
        RETURN IndexLiteral(expression, TRUE) != NULL

    INTERNAL STATIC METHOD IndexLiteral(expression AS SqlExpressionContext, allowSign AS LOGIC) AS SqlLiteralExpressionContext
        expression := SqlExpressionContext.Unwrap(expression)
        IF allowSign .AND. expression IS SqlPrefixExpressionContext VAR prefix .AND. ;
           (prefix:Op:Type == XTokenType.PLUS .OR. prefix:Op:Type == XTokenType.MINUS)
            expression := SqlExpressionContext.Unwrap(prefix:Expr)
        ENDIF
        RETURN expression ASTYPE SqlLiteralExpressionContext

    INTERNAL STATIC METHOD IsConstantArithmetic(expression AS SqlExpressionContext) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlBinaryExpressionContext VAR binary
            RETURN IsConstantArithmetic(binary:Left) .AND. IsConstantArithmetic(binary:Right)
        ENDIF
        IF expression IS SqlPrefixExpressionContext VAR prefix .AND. ;
           (prefix:Op:Type == XTokenType.PLUS .OR. prefix:Op:Type == XTokenType.MINUS)
            RETURN IsConstantArithmetic(prefix:Expr)
        ENDIF
        RETURN expression IS SqlLiteralExpressionContext

    INTERNAL STATIC METHOD IsNullLiteralExpression(expression AS SqlExpressionContext) AS LOGIC
        VAR unwrapped := SqlExpressionContext.Unwrap(expression)
        RETURN unwrapped IS SqlLiteralExpressionContext VAR literal .AND. ;
               literal:Token != NULL .AND. literal:Token:Type == XTokenType.NULL

    INTERNAL STATIC METHOD CanonicalOperator(op AS XTokenType) AS XTokenType
        SWITCH op
        CASE XTokenType.POUND
            RETURN XTokenType.NEQ
        CASE XTokenType.EXCLAMATIONMARK
            RETURN XTokenType.NOT
        END SWITCH
        RETURN op

    INTERNAL STATIC METHOD TryOrdinal(expression AS SqlExpressionContext, ordinal OUT INT) AS LOGIC
        ordinal := 0
        RETURN expression IS SqlLiteralExpressionContext VAR literal .AND. literal:Token != NULL .AND. ;
            literal:Token:Type == XTokenType.NUMERIC_CONST .AND. Int32.TryParse(literal:Token:Text, OUT ordinal)

    INTERNAL STATIC METHOD TrySelectAlias(nameExpr AS SqlNameExpressionContext, query AS FoxSelectContext, ;
        expression OUT SqlExpressionContext) AS LOGIC
        expression := NULL
        IF String.IsNullOrEmpty(nameExpr:Table) .AND. query:FieldSelectionList != NULL
            FOREACH VAR item IN query:FieldSelectionList
                IF !String.IsNullOrEmpty(item:Alias) .AND. String.Equals(nameExpr:Name, item:Alias, StringComparison.OrdinalIgnoreCase)
                    // A local source field wins over a result alias, which in turn shadows outer names.
                    IF SqlAliasScope.HasField(query:TableAliases, nameExpr:Name)
                        RETURN FALSE
                    ENDIF
                    expression := item:Expression
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    INTERNAL STATIC METHOD TryExtractIntLiteral(expression AS SqlExpressionContext, value OUT INT) AS LOGIC
        value := 0
        VAR unwrapped := SqlExpressionContext.Unwrap(expression)
        VAR literal := IndexLiteral(unwrapped, TRUE)
        IF literal == NULL .OR. literal:Token == NULL .OR. literal:Token:Type != XTokenType.NUMERIC_CONST
            RETURN FALSE
        ENDIF
        IF !Int32.TryParse(literal:Token:Text:Trim(), System.Globalization.NumberStyles.Integer, ;
            System.Globalization.CultureInfo.InvariantCulture, OUT value)
            RETURN FALSE
        ENDIF
        IF unwrapped IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op:Type == XTokenType.MINUS
            value := -value
        ENDIF
        RETURN TRUE

    INTERNAL STATIC METHOD Analyze(expression AS SqlExpressionContext) AS SqlExpressionFacts
        IF expression == NULL .OR. expression IS SqlNameExpressionContext .OR. ;
           (expression IS SqlLiteralExpressionContext VAR literal .AND. literal:Token:Type != XTokenType.NULL)
            RETURN Empty
        ENDIF
        VAR facts := SqlExpressionFacts{}
        Visit(expression, facts)
        RETURN facts

    PRIVATE STATIC METHOD Visit(expression AS SqlExpressionContext, facts AS SqlExpressionFacts) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subquery
            facts:SubqueryCount++
            IF subquery:IsScalar()
                facts:ScalarSubquery := subquery
            ENDIF
            facts:ContainsSubquery := TRUE
            facts:ContainsPotentiallyVolatileOperation := TRUE
        ELSEIF expression IS SqlCompareExpressionContext .OR. expression IS SqlLogicExpressionContext .OR. ;
               expression IS SqlIsNullExpressionContext .OR. expression IS SqlLikeExpressionContext .OR. ;
               expression IS SqlBetweenExpressionContext .OR. expression IS SqlInListExpressionContext .OR. ;
               expression IS SqlCastExpressionContext .OR. expression IS SqlAggregateExpressionContext .OR. ;
               (expression IS SqlLiteralExpressionContext VAR literal .AND. literal:Token:Type == XTokenType.NULL) .OR. ;
               (expression IS SqlPrefixExpressionContext VAR prefix .AND. ;
                CanonicalOperator(prefix:Op:Type) == XTokenType.NOT)
            facts:ContainsSqlOperation := TRUE
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            facts:ContainsFunction := TRUE
            IF !SqlFunctionClassification.IsPureFunction(functionCall)
                facts:ContainsPotentiallyVolatileOperation := TRUE
            ENDIF
            IF SqlFunctionMetadata.IsSqlScalar(functionCall) .OR. ;
               (functionCall:Exprs:Count > 0 .AND. SqlFunctionMetadata.IsKnownNullPropagatingFunction(functionCall:FunctionToken:Type))
                facts:ContainsSqlOperation := TRUE
            ENDIF
        ELSEIF expression IS SqlBinaryExpressionContext
            facts:ContainsArithmetic := TRUE
        ELSEIF expression IS SqlSimpleExpressionContext
            facts:ContainsPotentiallyVolatileOperation := TRUE
        ENDIF
        expression:ForEachChild({ child => Visit(child, facts) })
        RETURN
END CLASS

END NAMESPACE
