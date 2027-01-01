//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Parsers
USING XSharp.Data.Sql
USING XSharp.Data
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

PUBLIC PARTIAL CLASS QueryOptimizer
    INTERNAL STATIC METHOD TryExtractSingleTableField(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, tableName OUT STRING, fieldName OUT STRING) AS LOGIC
        tableName := NULL
        fieldName := NULL
        LOCAL unwrapped := SqlExpressionContext.Unwrap(expression) AS SqlExpressionContext
        IF !(unwrapped IS SqlNameExpressionContext VAR nameExpr) .OR. ;
           nameExpr:IsMemoryVariable(tableAliases) .OR. String.IsNullOrEmpty(nameExpr:Name)
            RETURN FALSE
        ENDIF
        VAR deps := SqlAliasScope.GetEffectiveTableDependencies(nameExpr, tableAliases)
        IF deps:Count != 1 .OR. String.IsNullOrEmpty(deps[0])
            RETURN FALSE
        ENDIF
        tableName := deps[0]
        fieldName := nameExpr:Name
        RETURN TRUE

    PRIVATE STATIC METHOD TryResolveSingleTableFromAliases(tableAliases AS IDictionary<STRING, STRING>, ;
        tableName OUT STRING) AS LOGIC
        tableName := NULL
        IF tableAliases == NULL .OR. tableAliases:Count == 0
            RETURN FALSE
        ENDIF
        FOREACH VAR candidate IN tableAliases:Values
            IF String.IsNullOrEmpty(candidate)
                LOOP
            ENDIF
            IF tableName == NULL
                tableName := candidate
            ELSEIF !String.Equals(tableName, candidate, StringComparison.OrdinalIgnoreCase)
                tableName := NULL
                RETURN FALSE
            ENDIF
        NEXT
        RETURN !String.IsNullOrEmpty(tableName)

    PRIVATE STATIC METHOD TryExtractDeletedTarget(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, target OUT SqlOptimizableTarget) AS LOGIC
        target := NULL
        LOCAL unwrapped := SqlExpressionContext.Unwrap(expression) AS SqlExpressionContext
        IF !(unwrapped IS SqlFunctionCallExpressionContext VAR fnCall) .OR. fnCall:FunctionToken == NULL
            RETURN FALSE
        ENDIF
        LOCAL argCount := IIF(fnCall:Exprs != NULL, fnCall:Exprs:Count, 0) AS INT
        IF argCount != 0 .OR. fnCall:FunctionToken:Type != XTokenType.FN_DELETED
            RETURN FALSE
        ENDIF
        IF !TryResolveSingleTableFromAliases(tableAliases, OUT VAR singleTable)
            RETURN FALSE
        ENDIF
        target := SqlOptimizableTarget{}
        target:TableName := singleTable
        target:CanonicalExpression := "DELETED()"
        target:IsDeletedExpression := TRUE
        target:ExpectedPrefixWidth := 1
        RETURN TRUE

    PRIVATE STATIC METHOD TryExtractPositiveIntLiteral(expression AS SqlExpressionContext, value OUT INT) AS LOGIC
        value := 0
        LOCAL unwrapped := SqlExpressionContext.Unwrap(expression) AS SqlExpressionContext
        IF !(unwrapped IS SqlLiteralExpressionContext VAR literal) .OR. ;
           literal:Token == NULL .OR. literal:Token:Type != XTokenType.NUMERIC_CONST
            RETURN FALSE
        ENDIF
        RETURN Int32.TryParse(literal:Token:Text, System.Globalization.NumberStyles.Integer, ;
            System.Globalization.CultureInfo.InvariantCulture, OUT value) .AND. value > 0

    PRIVATE STATIC METHOD TryExtractOptimizableTarget(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, target OUT SqlOptimizableTarget) AS LOGIC
        target := NULL
        LOCAL unwrapped := SqlExpressionContext.Unwrap(expression) AS SqlExpressionContext
        IF unwrapped == NULL
            RETURN FALSE
        ENDIF

        IF TryExtractSingleTableField(unwrapped, tableAliases, OUT VAR tableName, OUT VAR fieldName)
            target := SqlOptimizableTarget{}
            target:TableName := tableName
            target:CanonicalExpression := fieldName:Trim():ToUpperInvariant()
            target:IsSimpleField := TRUE
            target:FieldName := fieldName
            target:BaseFieldName := fieldName
            RETURN TRUE
        ENDIF

        IF TryExtractDeletedTarget(unwrapped, tableAliases, OUT target)
            RETURN TRUE
        ENDIF

        RETURN TryExtractFunctionTarget(unwrapped, tableAliases, OUT target) .OR. ;
            TryMatchExpressionOrder(unwrapped, tableAliases, OUT target)

    // SQL owns dependency resolution and source stability. Other consumers supply physical names.
    INTERNAL STATIC METHOD TryMatchExpressionOrder(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, target OUT SqlOptimizableTarget) AS LOGIC
        target := NULL
        IF !RuntimeState.SqlOptimizeExpressionIndexes .OR. !RuntimeState.Optimize .OR. ;
           !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .OR. expression == NULL .OR. ;
           expression IS SqlNameExpressionContext .OR. expression IS SqlLiteralExpressionContext .OR. ;
           SqlExpressionAnalysis.Analyze(expression):ContainsSubquery
            RETURN FALSE
        ENDIF
        VAR deps := SqlAliasScope.GetEffectiveTableDependencies(expression, tableAliases)
        LOCAL table AS STRING
        IF deps:Count == 1
            table := deps[0]
        ELSEIF deps:Count != 0 .OR. !TryResolveSingleTableFromAliases(tableAliases, OUT table)
            RETURN FALSE
        ENDIF
        VAR rdd := SqlWorkarea.TryGetRdd(table)
        IF !SqlSourceStability.IsStableFieldSource(rdd) .OR. !SqlIndexHelper.SupportsBinaryKeyOptimization(rdd) .OR. ;
           SqlWorkarea.GetOrderIntDirect(rdd, DBOI_ORDERCOUNT) == 0
            RETURN FALSE
        ENDIF
        IF ExpressionIndexKey.TryBind(expression, rdd, tableAliases, OUT VAR source, OUT VAR shape)
            RETURN MatchExpressionOrder(rdd, source, SetDeleted(), shape:Kind, shape:Width, OUT target)
        ENDIF
        RETURN SqlIndexExpression.Trusted .AND. MatchExpressionOrder(rdd, expression:ToResolvedString(tableAliases), ;
            SetDeleted(), NULL, 0, OUT target)

    INTERNAL STATIC METHOD MatchExpressionOrder(rdd AS IRdd, source AS STRING, allowDeletedFilter AS LOGIC, ;
        resultType AS STRING, width AS INT, target OUT SqlOptimizableTarget) AS LOGIC
        target := NULL
        VAR table := rdd:Alias
        VAR key := SqlIndexExpression.ExpressionKey(source, table)
        VAR tag := SqlIndexHelper.FindMatchingOrder(table, key, FALSE, width, FALSE, TRUE, allowDeletedFilter, TRUE)
        IF tag == NULL .OR. tag:MatchKind != SqlIndexMatchKind.Expression .OR. ;
           (resultType != NULL .AND. tag:ExpressionType != resultType)
            RETURN FALSE
        ENDIF
        target := SqlOptimizableTarget{}{TableName := table, CanonicalExpression := key, ExpressionOrder := tag, Verified := resultType != NULL}
        RETURN TRUE

    INTERNAL STATIC METHOD TryExtractFunctionTarget(unwrapped AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, target OUT SqlOptimizableTarget) AS LOGIC
        target := NULL
        IF unwrapped IS SqlFunctionCallExpressionContext VAR fnCall .AND. fnCall:FunctionToken != NULL
            VAR fnType := fnCall:FunctionToken:Type
            LOCAL argCount := IIF(fnCall:Exprs != NULL, fnCall:Exprs:Count, 0) AS INT
            SWITCH fnType
            CASE XTokenType.FN_UPPER
            CASE XTokenType.FN_LOWER
            CASE XTokenType.FN_DTOS
                IF argCount == 1
                    IF !TryExtractSingleTableField(fnCall:Exprs[0], tableAliases, OUT VAR fnTable, OUT VAR fnField)
                        RETURN FALSE
                    ENDIF
                    LOCAL canonicalPrefix := IIF(fnType == XTokenType.FN_UPPER, "UPPER(", ;
                        IIF(fnType == XTokenType.FN_LOWER, "LOWER(", "DTOS(")) AS STRING
                    target := SqlOptimizableTarget{}
                    target:TableName := fnTable
                    target:CanonicalExpression := canonicalPrefix + fnField:Trim():ToUpperInvariant() + ")"
                    target:BaseFieldName := fnField
                    target:ExpectedPrefixWidth := IIF(fnType == XTokenType.FN_DTOS, 8, 0)
                    RETURN TRUE
                ENDIF
            CASE XTokenType.FN_LEFT
            CASE XTokenType.FN_PADR
                IF argCount == 2
                    IF !TryExtractSingleTableField(fnCall:Exprs[0], tableAliases, OUT VAR padTable, OUT VAR padField) .OR. ;
                       !TryExtractPositiveIntLiteral(fnCall:Exprs[1], OUT VAR width)
                        RETURN FALSE
                    ENDIF
                    LOCAL padPrefix := IIF(fnType == XTokenType.FN_LEFT, "LEFT(", "PADR(") AS STRING
                    target := SqlOptimizableTarget{}
                    target:TableName := padTable
                    target:CanonicalExpression := padPrefix + padField:Trim():ToUpperInvariant() + "," + width:ToString() + ")"
                    target:BaseFieldName := padField
                    target:ExpectedPrefixWidth := width
                    RETURN TRUE
                ENDIF
            END SWITCH
        ENDIF
        RETURN FALSE

    INTERNAL STATIC METHOD TryBuildTargetMetadata(target AS SqlOptimizableTarget, meta OUT SqlIndexFieldMetadata) AS LOGIC
        meta := NULL
        IF target == NULL
            RETURN FALSE
        ENDIF
        IF target:IsSimpleField
            IF !TryGetIndexFieldMetadata(target:FieldName, OUT meta)
                RETURN FALSE
            ENDIF
            IF meta:FieldType == "C" .AND. !meta:NullableField .AND. !meta:BinaryField
                target:ExpectedPrefixWidth := meta:FieldLength
            ELSE
                target:ExpectedPrefixWidth := 0
            ENDIF
            RETURN TRUE
        ENDIF
        IF target:IsDeletedExpression
            meta := SqlIndexFieldMetadata{}
            meta:FieldName := "DELETED()"
            meta:FieldPosition := 0
            meta:FieldType := "L"
            meta:FieldLength := 1
            RETURN TRUE
        ENDIF
        IF target:ExpressionOrder != NULL
            VAR tag := target:ExpressionOrder
            meta := SqlIndexFieldMetadata{}{FieldName := target:CanonicalExpression, FieldLength := tag:KeySize, ;
                FieldType := tag:ExpressionType}
            RETURN TRUE
        ENDIF
        IF !TryGetIndexFieldMetadata(target:BaseFieldName, OUT VAR baseMeta)
            RETURN FALSE
        ENDIF
        IF baseMeta:NullableField .OR. baseMeta:BinaryField
            RETURN FALSE
        ENDIF
        LOCAL expectedWidth := target:ExpectedPrefixWidth AS INT
        IF target:CanonicalExpression:StartsWith("DTOS(", StringComparison.OrdinalIgnoreCase)
            IF baseMeta:FieldType != "D" .AND. baseMeta:FieldType != "T"
                RETURN FALSE
            ENDIF
            expectedWidth := 8
        ELSE
            IF baseMeta:FieldType != "C"
                RETURN FALSE
            ENDIF
            IF expectedWidth <= 0
                expectedWidth := baseMeta:FieldLength
            ENDIF
        ENDIF
        IF expectedWidth <= 0
            RETURN FALSE
        ENDIF
        target:ExpectedPrefixWidth := expectedWidth
        meta := SqlIndexFieldMetadata{}
        meta:FieldName := target:CanonicalExpression
        meta:FieldPosition := 0
        meta:FieldType := "C"
        meta:FieldLength := expectedWidth
        meta:NullableField := FALSE
        meta:BinaryField := FALSE
        RETURN TRUE

    PRIVATE STATIC METHOD TryGetIndexFieldMetadata(fieldName AS STRING, meta OUT SqlIndexFieldMetadata) AS LOGIC
        meta := NULL
        LOCAL fieldPos := (INT)FieldPos(fieldName) AS INT
        IF fieldPos <= 0
            RETURN FALSE
        ENDIF
        LOCAL descriptor := (STRING)DbFieldInfo(DBS_TYPE, fieldPos) AS STRING
        IF String.IsNullOrEmpty(descriptor)
            RETURN FALSE
        ENDIF
        descriptor := descriptor:ToUpperInvariant()
        LOCAL baseType AS STRING
        IF descriptor:Length == 1
            baseType := descriptor
        ELSEIF descriptor:Length >= 3 .AND. descriptor[1] == c':'
            baseType := descriptor:Substring(0, 1)
        ELSE
            RETURN FALSE
        ENDIF
        LOCAL flags := (LONG)DbFieldInfo(DBS_FLAGS, fieldPos) AS LONG
        LOCAL fieldLength := (INT)DbFieldInfo(DBS_LEN, fieldPos) AS INT
        meta := SqlIndexFieldMetadata.FromField(fieldPos, baseType, fieldLength, flags)
        meta:FieldName := fieldName
        RETURN TRUE

END CLASS

END NAMESPACE
