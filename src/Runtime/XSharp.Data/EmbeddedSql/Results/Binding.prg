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

INTERNAL STATIC CLASS SqlProjectionBinder

    INTERNAL STATIC METHOD BindProjection(expression AS SqlExpressionContext, column AS SqlFieldDefinition, ;
        inference AS SqlFunctionInference, subquery := FALSE AS LOGIC, membership := FALSE AS LOGIC) AS SqlProjectionBinding
        VAR incompatible := FALSE
        VAR checkValues := FALSE
        IF column == NULL
            column := inference:ProjectionField(expression, OUT incompatible, OUT checkValues, membership)
        ENDIF
        IF inference:Sampler:Samples != NULL
            column := inference:Sampler:Samples:ResultField(expression, column)
        ENDIF
        IF subquery
            column := SqlScalarInference.SubqueryOutputField(expression, column, inference, ;
                IIF(membership, SqlInMemorySubqueryKind.ValueList, SqlInMemorySubqueryKind.Scalar))
        ENDIF
        VAR binding := SqlProjectionBinding{expression, column, membership, incompatible}
        binding:CheckValues := checkValues
        IF membership .AND. column == NULL
            binding:MembershipType := inference:MembershipType(expression)
        ENDIF
        RETURN binding

    INTERNAL STATIC METHOD PrepareSelectProjections(selectCtx AS FoxSelectContext, tableNames AS IList<STRING>, ;
        fieldList OUT SqlFieldDefinition[], subqueryResults AS SqlSubqueryResultStore, ;
        effectiveAliases AS SqlAliasScope, projectionRefresh AS LOGIC[], ;
        nullExtendedTables AS Dictionary<STRING,LOGIC>, subquery AS SqlSubqueryCursorExecution, ;
        outerScope AS SqlCorrelationScope) AS List<SqlSelectProjection>
        IF selectCtx:SelectList:Count == 0
            THROW Error{"No columns specified in SELECT list"}
        ENDIF

        VAR schemaCache := Dictionary<STRING, SqlFieldDefinition[]>{StringComparer.OrdinalIgnoreCase}
        VAR projections := SqlProjectionExpansion.ExpandSelectWildcards(selectCtx, tableNames, schemaCache, projectionRefresh)

        SqlProjectionNames.Assign(projections)
        fieldList := SqlFieldDefinition[]{projections:Count}

        VAR membership := subquery?:Kind == SqlInMemorySubqueryKind.ValueList
        VAR sampleBlank := !membership .AND. outerScope != NULL .AND. ;
            (subquery != NULL .OR. SqlCorrelationBinding.HasSingleBranchExternalReference(selectCtx, outerScope, selectCtx:WhereClause))
        VAR inference := SqlFunctionInference{effectiveAliases, selectCtx:DerivedTables, subqueryResults, schemaCache, sampleBlank}
        FOR LOCAL projectionIndex := 0 AS INT TO projections:Count - 1
            VAR projection := projections[projectionIndex]
            VAR expression := projection:Expression

            LOCAL fieldInfo := projection:Binding:Column AS SqlFieldDefinition
            LOCAL sourceTable := NULL AS STRING
            IF fieldInfo == NULL
                fieldInfo := ResolveSourceFieldDefinition(expression, schemaCache, effectiveAliases, OUT sourceTable)
            ENDIF
            // Correlated cursors reopen for each outer row, but their metadata
            // belongs to the enclosing execution. Never retain the sample values.
            VAR result := subquery?:Result
            inference:Sampler:Samples := NULL
            IF result?:SampledBinding:HasValue == TRUE
                projection:Binding := result:SampledBinding:Value
            ELSE
                IF fieldInfo == NULL
                    inference:Sampler:Samples := SqlDialectEvaluator.Current:ProjectionSamples(expression, inference)
                ENDIF
                projection:Binding := BindProjection(expression, fieldInfo, inference, subquery != NULL, membership)
            ENDIF
            fieldInfo := projection:Binding:Column
            IF membership
                subquery:Result:MembershipType := projection:Binding:MembershipType
            ENDIF

            LOCAL projectionNullable AS LOGIC
            IF sourceTable != NULL .AND. fieldInfo != NULL .AND. expression IS SqlNameExpressionContext
                projectionNullable := nullExtendedTables?:ContainsKey(sourceTable) == TRUE .OR. fieldInfo:Flags:HasFlag(DBFFieldFlags.Nullable)
            ELSEIF result?:SampledBinding:HasValue == TRUE
                projectionNullable := result:SampledNullable
            ELSEIF inference:Sampler:Samples != NULL
                projectionNullable := inference:Sampler:Samples:Nullable(expression, effectiveAliases, nullExtendedTables)
                IF inference:Sampler:Samples:InvalidType
                    THROW SqlProjectionValidation.UnknownColumnType()
                ENDIF
                projection:Binding:RejectNull := !projectionNullable
                IF result != NULL .AND. projections:Count == 1 .AND. fieldInfo != NULL
                    result:SampledBinding := projection:Binding
                    result:SampledNullable := projectionNullable
                ENDIF
            ELSE
                projectionNullable := SqlNullability.IsSelectProjectionNullable(expression, effectiveAliases, nullExtendedTables)
            ENDIF
            projection:IsNullable := projectionNullable
            fieldList[projectionIndex + 1] := BuildProjectionOutputField(projection, fieldInfo, projectionNullable)
        NEXT
        RETURN projections

    PRIVATE STATIC METHOD ResolveSourceFieldDefinition(expression AS SqlExpressionContext, ;
        schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>, aliases AS SqlAliasScope, table OUT STRING) AS SqlFieldDefinition
        table := NULL
        // Prefer physical source metadata for direct fields and MIN/MAX fields.
        LOCAL targetName := NULL AS SqlNameExpressionContext
        IF expression IS SqlNameExpressionContext VAR nameExpression
            targetName := nameExpression
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression .AND. ;
               (aggregateExpression:FunctionToken:Type == XTokenType.MIN .OR. ;
                aggregateExpression:FunctionToken:Type == XTokenType.MAX) .AND. ;
               aggregateExpression:Argument IS SqlNameExpressionContext VAR aggregateField
            targetName := aggregateField
        ELSE
            RETURN NULL
        ENDIF

        IF aliases:TryResolveField(targetName, OUT VAR resolved, OUT VAR _, FALSE)
            VAR rdd := SqlWorkarea.TryGetRdd(resolved)
            VAR pos := IIF(rdd != NULL, rdd:FieldIndex(targetName:Name), 0)
            IF pos > 0
                table := resolved
                RETURN SqlCursorSchema.GetTableStructField(resolved, pos, schemaCache)
            ENDIF
        ENDIF
        RETURN NULL

    INTERNAL STATIC METHOD BuildProjectionOutputField(projection AS SqlSelectProjection, ;
        fieldInfo AS SqlFieldDefinition, projectionNullable AS LOGIC) AS SqlFieldDefinition
        LOCAL outputAlias := IIF(!String.IsNullOrEmpty(projection:LongOutputName), ;
            projection:LongOutputName, projection:OutputName) AS STRING
        IF fieldInfo != NULL
            LOCAL outputFlags := ((LONG)fieldInfo:Flags) & _NOT((LONG)(DBFFieldFlags.Nullable | DBFFieldFlags.AutoIncrement)) AS LONG
            IF projectionNullable
                outputFlags := outputFlags | (LONG)DBFFieldFlags.Nullable
            ENDIF
            RETURN SqlFieldDefinition{projection:OutputName, fieldInfo:Descriptor, fieldInfo:Width, fieldInfo:Decimals, ;
                outputAlias, outputFlags}
        ENDIF

        LOCAL defaultFlags := IIF(projectionNullable, (LONG)DBFFieldFlags.Nullable, 0) AS LONG
        VAR unwrapped := SqlExpressionContext.Unwrap(projection:Expression)
        IF unwrapped IS SqlAggregateExpressionContext VAR topAggregate
            VAR aggregateType := topAggregate:FunctionToken:Type
            IF aggregateType == XTokenType.COUNT .OR. aggregateType == XTokenType.CNT
                RETURN SqlFieldDefinition{projection:OutputName, "N", 10, 0, outputAlias, defaultFlags}
            ELSEIF aggregateType == XTokenType.SUM .OR. aggregateType == XTokenType.AVG
                RETURN SqlFieldDefinition{projection:OutputName, "N", 20, 4, outputAlias, defaultFlags}
            ENDIF
        ENDIF
        RETURN SqlFieldDefinition{projection:OutputName, "C", 50, 0, outputAlias, defaultFlags}
END CLASS

END NAMESPACE
