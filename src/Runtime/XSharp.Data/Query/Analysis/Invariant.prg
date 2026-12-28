//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Parsers
USING XSharp.Data
USING XSharp.Data.Sql
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL STATIC CLASS SqlIndexInvariant
    INTERNAL STATIC METHOD TryEvaluateIndexInvariant(expression AS SqlExpressionContext) AS OBJECT
        IF TryEvaluateIndexInvariant(expression, NULL, OUT VAR value, OUT VAR isNullValue) .AND. !isNullValue
            RETURN value
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD TryEvaluateLiteralFast(expression AS SqlExpressionContext, value OUT OBJECT, isNullValue OUT LOGIC) AS LOGIC
        value := NULL
        isNullValue := FALSE
        LOCAL unwrapped := SqlExpressionContext.Unwrap(expression) AS SqlExpressionContext
        IF unwrapped IS SqlLiteralExpressionContext VAR literal .AND. literal:Token != NULL
            VAR tok := literal:Token
            SWITCH tok:Type
            CASE XTokenType.NULL
                isNullValue := TRUE
                RETURN TRUE
            CASE XTokenType.TRUE_CONST
                value := TRUE
                RETURN TRUE
            CASE XTokenType.FALSE_CONST
                value := FALSE
                RETURN TRUE
            CASE XTokenType.NUMERIC_CONST
                VAR text := tok:Text
                IF Int32.TryParse(text, System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, OUT VAR intVal)
                    value := intVal
                    RETURN TRUE
                ENDIF
                IF Double.TryParse(text, System.Globalization.NumberStyles.Float, System.Globalization.CultureInfo.InvariantCulture, OUT VAR dblVal)
                    value := dblVal
                    RETURN TRUE
                ENDIF
                RETURN FALSE
            CASE XTokenType.STRING_CONST
                value := literal:DecodeString()
                RETURN value != NULL
            END SWITCH
        ELSEIF unwrapped IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op != NULL .AND. ;
               (prefix:Op:Type == XTokenType.MINUS .OR. prefix:Op:Type == XTokenType.PLUS)
            IF TryEvaluateLiteralFast(prefix:Expr, OUT VAR innerVal, OUT VAR innerNull) .AND. !innerNull
                IF innerVal IS LONG VAR iVal
                    value := IIF(prefix:Op:Type == XTokenType.MINUS, -iVal, iVal)
                    RETURN TRUE
                ELSEIF innerVal IS REAL8 VAR dVal
                    value := IIF(prefix:Op:Type == XTokenType.MINUS, -dVal, dVal)
                    RETURN TRUE
                ENDIF
            ENDIF
        ELSEIF unwrapped IS SqlNameExpressionContext VAR nameExpr .AND. ;
               String.Equals(nameExpr:Table, "M", StringComparison.OrdinalIgnoreCase) .AND. ;
               !String.IsNullOrEmpty(nameExpr:Name)
            IF XSharp.MemVar.TryGet(nameExpr:Name, OUT VAR memVal)
                IF IsNil(memVal) .OR. memVal:IsNull .OR. (OBJECT)memVal == NULL
                    isNullValue := TRUE
                    RETURN TRUE
                ENDIF
                value := (OBJECT)memVal
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN FALSE

    INTERNAL STATIC METHOD TryEvaluateIndexInvariant(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, value OUT OBJECT, isNullValue OUT LOGIC) AS LOGIC
        value := NULL
        isNullValue := FALSE
        LOCAL useSql := FALSE AS LOGIC
        IF !IsInvariantExpression(expression, tableAliases, REF useSql)
            RETURN FALSE
        ENDIF
        IF TryEvaluateLiteralFast(expression, OUT value, OUT isNullValue)
            RETURN TRUE
        ENDIF
        TRY
            // Compute seek bounds with the same function semantics as the row predicate.
            VAR evaluated := IIF(useSql, ;
                SqlExpressionExecutor.CompileValue(expression, SqlExpressionEvaluationContext{tableAliases}):Value(), ;
                Evaluate(expression:ToResolvedString(tableAliases)))
            IF IsNil(evaluated) .OR. ((USUAL)evaluated):IsNull .OR. (OBJECT)evaluated == NULL
                isNullValue := TRUE
                RETURN TRUE
            ENDIF
            value := (OBJECT)evaluated
            RETURN TRUE
        CATCH ex AS Exception
            IF SqlErrors.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN FALSE
        END TRY

    INTERNAL STATIC METHOD IsInvariantExpression(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>) AS LOGIC
        LOCAL useSql := FALSE AS LOGIC
        RETURN IsInvariantExpression(expression, tableAliases, REF useSql)

    PRIVATE STATIC METHOD IsInvariantExpression(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, useSql REF LOGIC) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlLiteralExpressionContext
            RETURN TRUE
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpr
            IF nameExpr:IsMemoryVariable(tableAliases)
                RETURN TRUE
            ENDIF
            IF String.IsNullOrEmpty(nameExpr:Table) .AND. tableAliases != NULL
                RETURN nameExpr:GetTableDependencies(tableAliases):Count == 0
            ENDIF
            RETURN FALSE
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpr
            RETURN IsInvariantExpression(parenExpr:Expr, tableAliases, REF useSql)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpr
            IF binaryExpr:Op == NULL .OR. !binaryExpr:Op:Type:IsArithmeticOperator()
                RETURN FALSE
            ENDIF
            useSql := useSql .OR. RuntimeState.Dialect == XSharpDialect.FoxPro
            RETURN IsInvariantExpression(binaryExpr:Left, tableAliases, REF useSql) .AND. ;
                   IsInvariantExpression(binaryExpr:Right, tableAliases, REF useSql)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpr
            RETURN prefixExpr:Op != NULL .AND. ;
                   (prefixExpr:Op:Type == XTokenType.PLUS .OR. ;
                    prefixExpr:Op:Type == XTokenType.MINUS) .AND. ;
                   IsInvariantExpression(prefixExpr:Expr, tableAliases, REF useSql)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR fnCall
            IF !SqlFunctionClassification.IsPureFunction(fnCall)
                RETURN FALSE
            ENDIF
            useSql := useSql .OR. SqlFunctionMetadata.IsSqlScalar(fnCall)
            IF fnCall:Exprs != NULL
                FOREACH VAR arg IN fnCall:Exprs
                    IF !IsInvariantExpression(arg, tableAliases, REF useSql)
                        RETURN FALSE
                    ENDIF
                NEXT
            ENDIF
            RETURN TRUE
        ENDIF
        RETURN FALSE
END CLASS

END NAMESPACE
