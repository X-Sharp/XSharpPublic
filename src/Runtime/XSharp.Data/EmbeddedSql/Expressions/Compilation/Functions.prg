//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlExpressionExecutor
    PRIVATE STATIC METHOD InitializeCall(node AS SqlExpressionPlan, token AS XToken, count AS INT) AS VOID
        node:Kind := SqlExpressionPlanKind.FunctionCall
        node:FunctionToken := token
        node:Items := List<SqlExpressionPlan>{count}
        RETURN

    // A row call can resolve to a host function with the same name as an aggregate.
    PRIVATE STATIC METHOD CompileRowCall(node AS SqlExpressionPlan, call AS SqlAggregateExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS VOID
        InitializeCall(node, call:FunctionToken, 1)
        node:Items:Add(CompileOperand(call:Argument, context))
        node:ValueEvaluator := CompileFunctionEvaluator(node)
        RETURN

    PRIVATE STATIC METHOD CompileFunction(node AS SqlExpressionPlan, functionCall AS SqlFunctionCallExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS VOID
        IF functionCall:FunctionToken:Type == XTokenType.ISNULL
            node:Kind := SqlExpressionPlanKind.IsNull
            node:Left := CompileOperand(functionCall:Exprs[0], context)
        ELSEIF functionCall:FunctionToken:Type == XTokenType.INLIST
            CompileMembership(node, functionCall:Exprs[0], functionCall:Exprs, context, TRUE, FALSE)
        ELSE
            InitializeCall(node, functionCall:FunctionToken, functionCall:Exprs:Count)
            FOREACH VAR argument IN functionCall:Exprs
                node:Items:Add(CompileOperand(argument, context))
            NEXT
            IF node:FunctionToken:Type == XTokenType.FN_VARTYPE .AND. node:Items:Count == 2
                node:NullType := InferNullType(functionCall:Exprs[0], context)
            ELSEIF node:FunctionToken:Type == XTokenType.FN_MOD .AND. SqlFunctionMetadata.IsSqlScalar(functionCall)
                node:NullMode := SqlFunctionNullMode.Propagate
                node:ValueEvaluator := context:Dialect:BindOperation(XTokenType.MOD)
            ELSEIF !SqlFunctionMetadata.IsSqlScalar(functionCall)
                node:NullMode := context:Dialect:FunctionNullMode(node:FunctionToken:Type, node:Items:Count)
                IF node:NullMode == SqlFunctionNullMode.Runtime .AND. node:FunctionToken:Type == XTokenType.FN_REPLICATE .AND. ;
                    node:Items[0]:Kind != SqlExpressionPlanKind.NullLiteral
                    VAR source := SqlFieldInference.InferScalarProjectionFieldDefinition(functionCall:Exprs[0], context:TableAliases, ;
                        context:GroupScope?:SelectContext?:DerivedTables, context:SubqueryResults)
                    node:NullSourceWidth := source?:Width ?? 1
                ENDIF
                node:ValueEvaluator := CompileFunctionEvaluator(node)
                node:ReuseArguments := context:ReuseValues .AND. node:NullMode == SqlFunctionNullMode.Runtime
            ENDIF
        ENDIF
        RETURN

    // VARTYPE(expr, .T.) needs the declared type only when the value is NULL.
    // Infer it without evaluating the argument or treating a bare NULL as logical.
    PRIVATE STATIC METHOD InferNullType(expression AS SqlExpressionContext, context AS SqlExpressionEvaluationContext) AS STRING
        VAR query := context:GroupScope?:SelectContext
        IF query != NULL .AND. SqlExpressionContext.Unwrap(expression) IS SqlNameExpressionContext VAR name .AND. ;
           SqlExpressionAnalysis.TrySelectAlias(name, query, OUT VAR aliased)
            expression := aliased
        ENDIF
        IF SqlExpressionAnalysis.IsNullLiteralExpression(expression)
            RETURN "X"
        ENDIF
        VAR field := SqlFieldInference.InferScalarProjectionFieldDefinition(expression, context:TableAliases, ;
            query?:DerivedTables, context:SubqueryResults)
        IF field == NULL .OR. field:FieldType == DbFieldType.Unknown
            RETURN "X"
        ENDIF
        SWITCH field:FieldType
        CASE DbFieldType.Integer
        CASE DbFieldType.Float
        CASE DbFieldType.Double
            RETURN "N"
        CASE DbFieldType.VarChar
        CASE DbFieldType.Memo
            RETURN "C"
        CASE DbFieldType.Blob
            RETURN "Q"
        END SWITCH
        RETURN field:TypeCode

    PRIVATE STATIC METHOD CompileFunctionEvaluator(node AS SqlExpressionPlan) AS CODEBLOCK
        IF node:FunctionToken == NULL
            RETURN NULL
        ENDIF
        VAR parameters := StringBuilder{}
        VAR invocation := StringBuilder{}
        FOR LOCAL argumentIndex := 1 AS INT TO node:Items:Count
            IF argumentIndex > 1
                parameters:Append(", ")
                invocation:Append(", ")
            ENDIF
            VAR argumentName := "__sqlArg" + argumentIndex:ToString()
            parameters:Append(argumentName)
            invocation:Append(argumentName)
        NEXT
        VAR name := IIF(node:FunctionToken:Type == XTokenType.FN_RECNO .AND. !SqlCommandPolicy.IsCommon .AND. ;
            RuntimeState.Dialect == XSharpDialect.FoxPro, "FoxRecNo", node:FunctionName)
        VAR source := "{|" + parameters:ToString() + "| " + name + ;
            "(" + invocation:ToString() + ")}"
        TRY
            RETURN MCompile(source)
        CATCH AS Exception
            // Keep the row-time compiler as a fallback if this macro cannot be
            // prepared in the current runtime context.
            RETURN NULL
        END TRY
END CLASS

END NAMESPACE
