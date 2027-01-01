//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL ENUM SqlProjectionType
    MEMBER Known
    MEMBER Unknown
    MEMBER Incompatible
END ENUM

// One binding per output expression, shared by cursor and direct execution.
INTERNAL STRUCTURE SqlProjectionBinding
    INTERNAL Column AS SqlFieldDefinition
    INTERNAL TypeState AS SqlProjectionType
    INTERNAL MembershipType AS STRING
    INTERNAL CheckValues AS LOGIC
    INTERNAL RejectNull AS LOGIC
    PRIVATE _conversion AS SqlFieldDefinition
    PRIVATE _checkLength AS LOGIC

    INTERNAL CONSTRUCTOR(expression AS SqlExpressionContext, column AS SqlFieldDefinition, ;
        membership := FALSE AS LOGIC, incompatible := FALSE AS LOGIC)
        SELF:Column := column
        VAR item := SqlExpressionContext.Unwrap(expression)
        IF column == NULL
            IF !(item IS SqlAggregateExpressionContext VAR agg .AND. ;
               (SqlAggregateState.IsCount(agg:FunctionToken:Type) .OR. SqlAggregateState.IsTotal(agg:FunctionToken:Type)))
                SELF:TypeState := IIF(incompatible, SqlProjectionType.Incompatible, SqlProjectionType.Unknown)
            ENDIF
        ENDIF
        SELF:_checkLength := !membership .AND. RuntimeState.Dialect == XSharpDialect.FoxPro .AND. ;
            (item IS SqlFunctionCallExpressionContext .OR. item IS SqlBinaryExpressionContext)
        SELF:_conversion := IIF(membership, SqlSelectProjection.NumericConversion(expression, column), ;
            SqlSelectProjection.ProjectionConversion(expression, column))
        RETURN

    INTERNAL METHOD Project(value AS USUAL) AS USUAL
        IF SELF:RejectNull .AND. SqlExpressionPlan.IsUnknown(value)
            THROW SqlErrors.Create(SqlErrorCode.FieldDoesNotAcceptNull, "Field does not accept null values.")
        ENDIF
        // A buffered row can be discarded by DISTINCT or TOP before the
        // destination opens. Establish its conversion when the value is seen.
        IF SELF:Column == NULL .AND. (SELF:CheckValues .OR. ;
           (SELF:TypeState == SqlProjectionType.Unknown .AND. RuntimeState.Dialect == XSharpDialect.FoxPro))
            IF !SqlExpressionPlan.IsUnknown(value)
                SELF:Column := SqlExpressionDefinition.OutputField(SqlFieldInference.InferFieldDefinitionFromRuntimeValue(value))
                SELF:_conversion := SELF:Column
            ENDIF
        ELSEIF SELF:CheckValues .AND. !SqlExpressionPlan.IsUnknown(value)
            value := SqlVfpDialectEvaluator.ConditionalValue(value, SELF:Column)
        ENDIF
        IF SELF:_checkLength .AND. value:IsString .AND. ((STRING)value):Length > 255 .AND. ;
           (SELF:Column?:FieldType == DbFieldType.Character .OR. SELF:Column?:FieldType == DbFieldType.VarChar)
            THROW SqlErrors.Create(SqlErrorCode.StringTooLong, "String is too long to fit.")
        ENDIF
        RETURN SqlSelectProjection.ConvertValue(value, SELF:_conversion)
END STRUCTURE

INTERNAL CLASS SqlSelectProjection
    INTERNAL Expression AS SqlExpressionContext
    INTERNAL Alias AS STRING
    INTERNAL OutputName AS STRING
    INTERNAL LongOutputName AS STRING
    INTERNAL Binding AS SqlProjectionBinding
    INTERNAL Evaluator AS SqlExpressionPlan
    INTERNAL HasCorrelatedSubquery AS LOGIC
    INTERNAL PROPERTY NeedsDynamicType AS LOGIC GET SELF:Binding:TypeState != SqlProjectionType.Known
    INTERNAL IsNullable AS LOGIC

    INTERNAL CONSTRUCTOR(expression AS SqlExpressionContext, alias AS STRING, fieldDefinition AS SqlFieldDefinition)
        SELF:Expression := expression
        SELF:Alias := alias
        SELF:Binding:Column := fieldDefinition
        RETURN

    // Apply the column's precision only at the projection boundary. Arithmetic and
    // HAVING must still see the unrounded aggregate or CAST operand.
    INTERNAL STATIC METHOD NumericConversion(expression AS SqlExpressionContext, column AS SqlFieldDefinition) AS SqlFieldDefinition
        IF column == NULL
            RETURN NULL
        ENDIF
        VAR operand := SqlExpressionContext.Unwrap(expression)
        IF operand IS SqlAggregateExpressionContext VAR agg
            IF SqlAggregateState.IsCount(agg:FunctionToken:Type)
                RETURN NULL
            ENDIF
            IF agg:FunctionToken:Type == XTokenType.AVG .AND. column:FieldType == DbFieldType.Integer
                RETURN column
            ENDIF
        ELSEIF !(operand IS SqlCastExpressionContext .OR. operand IS SqlBinaryExpressionContext .OR. ;
                 operand IS SqlPrefixExpressionContext .OR. operand IS SqlFunctionCallExpressionContext)
            RETURN NULL
        ENDIF
        IF column:FieldType == DbFieldType.Currency .AND. operand IS SqlFunctionCallExpressionContext .AND. ;
           RuntimeState.Dialect == XSharpDialect.FoxPro
            RETURN column
        ENDIF
        IF column:FieldType == DbFieldType.Number .OR. column:FieldType == DbFieldType.Float
            RETURN column
        ENDIF
        RETURN NULL

    // DISTINCT and ORDER BY aliases see the projected width. Variable text in a
    // scalar subquery uses a Varchar definition so shorter values stay unpadded.
    INTERNAL STATIC METHOD ProjectionConversion(expression AS SqlExpressionContext, column AS SqlFieldDefinition) AS SqlFieldDefinition
        IF SqlExpressionContext.Unwrap(expression) IS SqlNameExpressionContext
            RETURN NULL
        ENDIF
        IF column?:FieldType == DbFieldType.VarChar .OR. column?:FieldType == DbFieldType.Character
            RETURN column
        ENDIF
        RETURN NumericConversion(expression, column)

    INTERNAL STATIC METHOD ConvertValue(value AS USUAL, column AS SqlFieldDefinition) AS USUAL
        IF column == NULL
            RETURN value
        ENDIF
        IF column:FieldType == DbFieldType.VarChar .OR. column:FieldType == DbFieldType.Character
            IF value:IsString .AND. ((STRING)value):Length > column:Width
                RETURN ((STRING)value):Substring(0, column:Width)
            ENDIF
            IF column:FieldType == DbFieldType.Character
                RETURN PadCharacter(value, column:Width)
            ENDIF
        ELSEIF value:IsNumeric
            IF column:FieldType == DbFieldType.Currency
                RETURN IIF(value:IsCurrency, value, SqlCurrency.FromNumber(value))
            ENDIF
            IF column:FieldType == DbFieldType.Integer
                RETURN Math.Truncate((REAL8)value)
            ENDIF
            IF column:Decimals <= 15
                RETURN SqlDialectEvaluator.Current:ProjectNumber((REAL8)value, column:Decimals)
            ENDIF
        ENDIF
        RETURN value

    // Each UNION arm has already projected its values. Widening can change the final storage type.
    INTERNAL STATIC METHOD UnionValue(value AS USUAL, column AS SqlFieldDefinition) AS USUAL
        IF column?:FieldType == DbFieldType.Character
            RETURN PadCharacter(value, column:Width)
        ENDIF
        IF column?:FieldType == DbFieldType.VarChar .AND. value:IsString .AND. RuntimeState.Dialect != XSharpDialect.FoxPro
            RETURN ((STRING)value):TrimEnd(c' ')
        ENDIF
        IF column?:FieldType == DbFieldType.Number .OR. column?:FieldType == DbFieldType.Float .OR. column?:FieldType == DbFieldType.Currency
            RETURN ConvertValue(value, column)
        ENDIF
        RETURN value

    PRIVATE STATIC METHOD PadCharacter(value AS USUAL, width AS INT) AS USUAL
        IF width > 0 .AND. (value:IsString .OR. UsualType(value) == __UsualType.Memo)
            VAR text := value:ToString()
            IF text:Length < width
                RETURN text:PadRight(width)
            ENDIF
        ENDIF
        RETURN value

    INTERNAL METHOD Value() AS USUAL
        RETURN SELF:Binding:Project(SELF:Evaluator:Value())
END CLASS

END NAMESPACE
