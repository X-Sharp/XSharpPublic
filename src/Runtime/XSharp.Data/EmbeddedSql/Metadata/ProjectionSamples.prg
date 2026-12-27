//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL SEALED PARTIAL CLASS SqlVfpDialectEvaluator
    INTERNAL OVERRIDE METHOD ProjectionSamples(expression AS SqlExpressionContext, inference AS SqlFunctionInference) AS SqlProjectionSamples
        IF SqlProjectionSamples.HasCallback(expression) .AND. inference:Sampler:CanPrepare(expression)
            RETURN SqlProjectionSamples{inference}
        ENDIF
        RETURN NULL
END CLASS

// One output expression in one execution. Definition and nullability are
// independent observations, even when both evaluate the same host function.
INTERNAL SEALED CLASS SqlProjectionSamples
    INTERNAL InvalidType AS LOGIC
    PRIVATE INITONLY _inference AS SqlFunctionInference
    PRIVATE INITONLY _values := Dictionary<SqlExpressionContext, USUAL>{} AS Dictionary<SqlExpressionContext, USUAL>

    INTERNAL CONSTRUCTOR(inference AS SqlFunctionInference)
        SELF:_inference := inference
        RETURN

    INTERNAL STATIC METHOD HasCallback(expression AS SqlExpressionContext) AS LOGIC
        IF expression == NULL .OR. expression IS SqlSubqueryExpressionContext
            RETURN FALSE
        ENDIF
        IF expression IS SqlFunctionCallExpressionContext VAR fn .AND. fn:FunctionToken?:Type == XTokenType.ID
            RETURN TRUE
        ENDIF
        VAR found := FALSE
        expression:ForEachChild({ child => found := found .OR. HasCallback(child) })
        RETURN found

    INTERNAL METHOD DefinitionValue(expression AS SqlExpressionContext, value OUT USUAL) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF SELF:_values:TryGetValue(expression, OUT value)
            RETURN TRUE
        ENDIF
        IF !SELF:_inference:Sampler:EvaluateSample(expression, OUT value, TRUE, TRUE)
            RETURN FALSE
        ENDIF
        IF expression IS SqlFunctionCallExpressionContext VAR fn .AND. fn:FunctionToken:Type == XTokenType.ID
            SELF:InvalidType := SqlExpressionPlan.IsUnknown(value)
        ENDIF
        SELF:_values:Add(expression, value)
        RETURN TRUE

    INTERNAL METHOD ResultField(expression AS SqlExpressionContext, column AS SqlFieldDefinition) AS SqlFieldDefinition
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlAggregateExpressionContext VAR agg
            IF SELF:DefinitionValue(agg:Argument, OUT VAR _) .AND. ;
               SELF:_inference:Sampler:EvaluateSample(agg:Argument, OUT VAR operand, TRUE, TRUE)
                VAR kind := agg:FunctionToken:Type
                SELF:InvalidType := !SqlAggregateState.IsCount(kind) .AND. SqlExpressionPlan.IsUnknown(operand)
                IF kind == XTokenType.MIN .OR. kind == XTokenType.MAX
                    RETURN SqlFieldInference.InferFieldDefinitionFromRuntimeValue(operand) ?? column
                ENDIF
                IF SELF:_inference:Argument(agg:Argument) == NULL .AND. UsualType(operand) == __UsualType.Long .AND. !SqlAggregateState.IsCount(kind)
                    RETURN SqlFunctionInference.NumericAggregate(kind, "N", 16, 0)
                ENDIF
            ENDIF
        ELSEIF SELF:_values:Count == 0 .AND. SELF:DefinitionValue(expression, OUT VAR sample)
            IF column == NULL
                column := SqlFieldInference.InferFieldDefinitionFromRuntimeValue(sample)
                IF column?:FieldType == DbFieldType.Integer
                    RETURN SqlFunctionInference.Definition("N", 10)
                ENDIF
            ENDIF
        ENDIF
        RETURN column

    INTERNAL METHOD Nullable(expression AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        extended AS Dictionary<STRING,LOGIC>, inspect := FALSE AS LOGIC) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF SELF:_values:Count == 0 .OR. !HasCallback(expression) .OR. expression IS SqlAggregateExpressionContext
            RETURN SqlNullability.IsSelectProjectionNullable(expression, aliases, extended)
        ENDIF
        LOCAL value := NIL AS USUAL
        IF inspect
            IF !SELF:_inference:Sampler:EvaluateSample(expression, OUT value, TRUE, FALSE)
                RETURN TRUE
            ENDIF
        ELSEIF !SELF:_values:TryGetValue(expression, OUT value)
            value := FALSE
        ENDIF
        IF expression IS SqlFunctionCallExpressionContext VAR fn .AND. fn:FunctionToken:Type == XTokenType.ID
            RETURN SqlExpressionPlan.IsUnknown(value)
        ENDIF
        IF expression IS SqlCastExpressionContext VAR castExpr .AND. castExpr:Nullable:HasValue
            RETURN castExpr:Nullable:Value
        ENDIF
        IF expression IS SqlIsNullExpressionContext .OR. ;
           (expression IS SqlFunctionCallExpressionContext VAR test .AND. test:FunctionToken:Type == XTokenType.ISNULL)
            RETURN FALSE
        ENDIF
        VAR nullable := SqlExpressionPlan.IsUnknown(value)
        expression:ForEachChild({ child => nullable := SELF:Nullable(child, aliases, extended, TRUE) .OR. nullable })
        RETURN nullable
END CLASS

END NAMESPACE
