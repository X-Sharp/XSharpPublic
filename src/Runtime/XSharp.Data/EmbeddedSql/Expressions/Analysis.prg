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
    INTERNAL ContainsSubquery AS LOGIC
    INTERNAL RequiresSqlValuePlan AS LOGIC
    INTERNAL ContainsNullSensitiveOperation AS LOGIC
    INTERNAL ContainsNegatedMembership AS LOGIC
    INTERNAL ContainsPotentiallyVolatileOperation AS LOGIC
END CLASS

INTERNAL STATIC CLASS SqlExpressionAnalysis
    PRIVATE STATIC INITONLY Empty := SqlExpressionFacts{} AS SqlExpressionFacts

    INTERNAL STATIC METHOD Analyze(expression AS SqlExpressionContext) AS SqlExpressionFacts
        IF expression == NULL .OR. expression IS SqlNameExpressionContext .OR. ;
           (expression IS SqlLiteralExpressionContext VAR literal .AND. literal:Token:Type != XTokenType.NULL)
            RETURN Empty
        ENDIF
        VAR facts := SqlExpressionFacts{}
        Visit(expression, facts, FALSE)
        RETURN facts

    PRIVATE STATIC METHOD Visit(expression AS SqlExpressionContext, facts AS SqlExpressionFacts, ;
        negated := FALSE AS LOGIC) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        LOCAL childNegated := negated AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR subquery
            facts:SubqueryCount++
            facts:ContainsSubquery := TRUE
            facts:ContainsPotentiallyVolatileOperation := TRUE
            IF subquery:IsIn()
                facts:ContainsNullSensitiveOperation := TRUE
                IF negated
                    facts:ContainsNegatedMembership := TRUE
                ENDIF
            ENDIF
            childNegated := FALSE
        ELSEIF expression IS SqlLiteralExpressionContext VAR literal .AND. literal:Token:Type == XTokenType.NULL
            // The SQL parser accepts .NULL. even when the host macro compiler does not.
            facts:ContainsNullSensitiveOperation := TRUE
            facts:RequiresSqlValuePlan := TRUE
        ELSEIF expression IS SqlBetweenExpressionContext VAR rangeExpression
            facts:ContainsNullSensitiveOperation := TRUE
            facts:RequiresSqlValuePlan := facts:RequiresSqlValuePlan .OR. rangeExpression:IsFunctionCall
            childNegated := FALSE
        ELSEIF expression IS SqlCompareExpressionContext .OR. expression IS SqlLogicExpressionContext .OR. ;
               expression IS SqlIsNullExpressionContext .OR. expression IS SqlLikeExpressionContext .OR. ;
               expression IS SqlCastExpressionContext
            facts:ContainsNullSensitiveOperation := TRUE
            facts:RequiresSqlValuePlan := facts:RequiresSqlValuePlan .OR. expression IS SqlCastExpressionContext
            childNegated := FALSE
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            IF prefix:Op != NULL .AND. (prefix:Op:Type == XTokenType.NOT .OR. prefix:Op:Type == XTokenType.EXCLAMATIONMARK)
                facts:ContainsNullSensitiveOperation := TRUE
                childNegated := TRUE
            ENDIF
        ELSEIF expression IS SqlAggregateExpressionContext
            childNegated := FALSE
        ELSEIF expression IS SqlInListExpressionContext
            facts:ContainsNullSensitiveOperation := TRUE
            IF negated
                facts:ContainsNegatedMembership := TRUE
            ENDIF
            childNegated := FALSE
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            IF !SqlFunctionClassification.IsPureFunction(functionCall)
                facts:ContainsPotentiallyVolatileOperation := TRUE
            ENDIF
            IF SqlFunctionMetadata.IsSqlScalar(functionCall)
                facts:ContainsNullSensitiveOperation := TRUE
                facts:RequiresSqlValuePlan := TRUE
            ENDIF
            childNegated := FALSE
        ELSEIF expression IS SqlSimpleExpressionContext
            facts:ContainsPotentiallyVolatileOperation := TRUE
        ENDIF
        expression:ForEachChild({ child => Visit(child, facts, childNegated) })
        RETURN
END CLASS

END NAMESPACE
