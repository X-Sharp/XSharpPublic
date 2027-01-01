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

INTERNAL STATIC CLASS SqlNullability
    INTERNAL STATIC METHOD IsSelectProjectionNullable(expression AS SqlExpressionContext, ;
        aliases AS SqlAliasScope, nullExtendedTables AS Dictionary<STRING,LOGIC>) AS LOGIC
        IF expression == NULL
            RETURN TRUE
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpression
            RETURN IsSelectFieldNullable(nameExpression, aliases, nullExtendedTables)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF subqueryExpression:IsExists()
                RETURN FALSE
            ENDIF
            RETURN TRUE
        ELSEIF expression IS SqlIsNullExpressionContext
            RETURN FALSE
        ELSEIF expression IS SqlLikeExpressionContext VAR likeExpression
            RETURN IsSelectProjectionNullable(likeExpression:ValueExpression, aliases, nullExtendedTables) .OR. ;
                   IsSelectProjectionNullable(likeExpression:PatternExpression, aliases, nullExtendedTables) .OR. ;
                   (likeExpression:EscapeExpression != NULL .AND. IsSelectProjectionNullable(likeExpression:EscapeExpression, aliases, nullExtendedTables))
        ELSEIF expression IS SqlBetweenExpressionContext VAR betweenExpression
            RETURN IsSelectProjectionNullable(betweenExpression:ValueExpression, aliases, nullExtendedTables) .OR. ;
                   IsSelectProjectionNullable(betweenExpression:LowerExpression, aliases, nullExtendedTables) .OR. ;
                   IsSelectProjectionNullable(betweenExpression:UpperExpression, aliases, nullExtendedTables)
        ELSEIF expression IS SqlCastExpressionContext VAR castExpression
            IF castExpression:Nullable:HasValue
                RETURN castExpression:Nullable:Value
            ENDIF
            RETURN IsSelectProjectionNullable(castExpression:Expr, aliases, nullExtendedTables)
        ELSEIF expression IS SqlInListExpressionContext VAR inListExpression
            IF IsSelectProjectionNullable(inListExpression:ValueExpression, aliases, nullExtendedTables)
                RETURN TRUE
            ENDIF
            FOREACH VAR item IN inListExpression:Items
                IF IsSelectProjectionNullable(item, aliases, nullExtendedTables)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN aggregateExpression:FunctionToken:Type != XTokenType.COUNT .AND. ;
                   aggregateExpression:FunctionToken:Type != XTokenType.CNT
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN IsSelectProjectionNullable(parenExpression:Expr, aliases, nullExtendedTables)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN IsSelectProjectionNullable(prefixExpression:Expr, aliases, nullExtendedTables)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN IsSelectProjectionNullable(binaryExpression:Left, aliases, nullExtendedTables) .OR. ;
                   IsSelectProjectionNullable(binaryExpression:Right, aliases, nullExtendedTables)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            RETURN IsNullable(functionCall, aliases, nullExtendedTables)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF IsSelectProjectionNullable(child, aliases, nullExtendedTables)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE
        ELSEIF expression IS SqlLiteralExpressionContext VAR literalExpression
            RETURN literalExpression:Token:Type == XTokenType.NULL
        ELSEIF expression IS SqlSimpleExpressionContext
            // Opaque macro expressions have no parser-level nullability model.
            RETURN TRUE
        ENDIF
        // Subquery predicates and expression forms without established NULL
        // rules retain conservative nullable metadata.
        RETURN TRUE

    PRIVATE STATIC METHOD IsSelectFieldNullable(expression AS SqlNameExpressionContext, ;
        aliases AS SqlAliasScope, nullExtendedTables AS Dictionary<STRING,LOGIC>) AS LOGIC
        IF expression:IsMemoryVariable(aliases)
            IF XSharp.MemVar.TryGet(expression:Name, OUT VAR memVal)
                RETURN IsNil(memVal) .OR. memVal:IsNull
            ENDIF
            RETURN TRUE
        ENDIF
        // The join state already includes all locally nullable and inherited sources.
        IF !aliases:TryResolveField(expression, OUT VAR table, OUT VAR _, FALSE)
            RETURN !String.IsNullOrEmpty(expression:Table) .OR. ;
                   !expression:TryResolveVariableOrConstant(OUT VAR _, OUT VAR isConstant) .OR. !isConstant
        ENDIF
        IF nullExtendedTables?:ContainsKey(table) == TRUE
            RETURN TRUE
        ENDIF
        VAR rdd := SqlWorkarea.TryGetRdd(table)
        VAR pos := IIF(rdd != NULL, rdd:FieldIndex(expression:Name), 0)
        IF pos <= 0
            RETURN TRUE
        ENDIF
        VAR field := rdd:GetField(pos)
        RETURN field != NULL .AND. field:Flags:HasFlag(DBFFieldFlags.Nullable)

    PRIVATE STATIC METHOD AnyArgumentNullable(tokenType AS XTokenType, args AS IList<SqlExpressionContext>, ;
        aliases AS SqlAliasScope, nullExtendedTables AS Dictionary<STRING,LOGIC>) AS LOGIC
        IF args == NULL
            RETURN FALSE
        ENDIF
        FOR VAR i := 0 TO args:Count - 1
            IF SqlFunctionMetadata.IsValueArgument(tokenType, i, args:Count) .AND. IsSelectProjectionNullable(args[i], aliases, nullExtendedTables)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD IsNullable(functionCall AS SqlFunctionCallExpressionContext, ;
        aliases AS SqlAliasScope, nullExtendedTables AS Dictionary<STRING,LOGIC>) AS LOGIC
        IF functionCall:FunctionToken == NULL
            RETURN TRUE
        ENDIF
        VAR tokenType := functionCall:FunctionToken:Type
        VAR args := functionCall:Exprs
        LOCAL argCount := IIF(args != NULL, args:Count, 0) AS INT
        SWITCH tokenType
        CASE XTokenType.ISNULL
        CASE XTokenType.FN_EMPTY
        CASE XTokenType.FN_ISALPHA
        CASE XTokenType.FN_ISDIGIT
        CASE XTokenType.FN_ISLOWER
        CASE XTokenType.FN_ISUPPER
        CASE XTokenType.FN_DELETED
        CASE XTokenType.FN_RECNO
        CASE XTokenType.FN_RECCOUNT
        CASE XTokenType.FN_BOF
        CASE XTokenType.FN_EOF
        CASE XTokenType.FN_FOUND
        CASE XTokenType.FN_ISBLANK
        CASE XTokenType.FN_TYPE
            RETURN FALSE
        CASE XTokenType.INLIST
        CASE XTokenType.FN_VARTYPE
        CASE XTokenType.FN_NVL
        CASE XTokenType.FN_EVL
            RETURN AnyArgumentNullable(tokenType, args, aliases, nullExtendedTables)
        CASE XTokenType.FN_IIF
            RETURN argCount != 3 .OR. AnyArgumentNullable(tokenType, args, aliases, nullExtendedTables)
        CASE XTokenType.FN_ICASE
            // Without a default, no matching condition produces NULL.
            RETURN argCount < 2 .OR. (argCount % 2) == 0 .OR. AnyArgumentNullable(tokenType, args, aliases, nullExtendedTables)
        END SWITCH

        IF SqlFunctionInference.TemporalType(tokenType, argCount) != NULL .OR. SqlFunctionMetadata.IsKnownNullPropagatingFunction(tokenType)
            RETURN AnyArgumentNullable(tokenType, args, aliases, nullExtendedTables)
        ENDIF
        RETURN TRUE
END CLASS

END NAMESPACE
