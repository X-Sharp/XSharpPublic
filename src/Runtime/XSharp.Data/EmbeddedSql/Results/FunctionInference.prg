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

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD AnyArgumentNullable(args AS IList<SqlExpressionContext>, ;
        aliases AS SqlAliasScope, nullExtendedTables AS Dictionary<STRING,LOGIC>) AS LOGIC
        IF args == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR arg IN args
            IF IsSelectProjectionNullable(arg, aliases, nullExtendedTables)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD IsFunctionCallNullable(functionCall AS SqlFunctionCallExpressionContext, ;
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
        CASE XTokenType.FN_DELETED
        CASE XTokenType.FN_RECNO
        CASE XTokenType.FN_RECCOUNT
        CASE XTokenType.FN_BOF
        CASE XTokenType.FN_EOF
        CASE XTokenType.FN_FOUND
        CASE XTokenType.FN_VARTYPE
        CASE XTokenType.FN_TYPE
            RETURN FALSE
        CASE XTokenType.INLIST
            RETURN AnyArgumentNullable(args, aliases, nullExtendedTables)
        CASE XTokenType.FN_NVL
            IF argCount == 2
                RETURN IsSelectProjectionNullable(args[0], aliases, nullExtendedTables) .AND. ;
                       IsSelectProjectionNullable(args[1], aliases, nullExtendedTables)
            ENDIF
            RETURN TRUE
        CASE XTokenType.FN_EVL
            IF argCount == 2
                RETURN IsSelectProjectionNullable(args[0], aliases, nullExtendedTables) .OR. ;
                       IsSelectProjectionNullable(args[1], aliases, nullExtendedTables)
            ENDIF
            RETURN TRUE
        CASE XTokenType.FN_IIF
            IF argCount == 3
                RETURN IsSelectProjectionNullable(args[1], aliases, nullExtendedTables) .OR. ;
                       IsSelectProjectionNullable(args[2], aliases, nullExtendedTables)
            ENDIF
            RETURN TRUE
        CASE XTokenType.FN_ICASE
            IF argCount < 2 .OR. (argCount % 2) == 0
                // Even argument count has no default value -> returns NULL when no condition matches.
                RETURN TRUE
            ENDIF
            FOR LOCAL i := 1 AS INT TO argCount - 1 STEP 2
                IF IsSelectProjectionNullable(args[i], aliases, nullExtendedTables)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN IsSelectProjectionNullable(args[argCount - 1], aliases, nullExtendedTables)
        END SWITCH

        IF TemporalProjectionType(functionCall) != NULL .OR. IsKnownNullPropagatingFunction(tokenType)
            RETURN AnyArgumentNullable(args, aliases, nullExtendedTables)
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD IsKnownNullPropagatingFunction(tokenType AS XTokenType) AS LOGIC
        SWITCH tokenType
        CASE XTokenType.FN_UPPER
        CASE XTokenType.FN_LOWER
        CASE XTokenType.FN_PROPER
        CASE XTokenType.FN_ALLTRIM
        CASE XTokenType.FN_LTRIM
        CASE XTokenType.FN_RTRIM
        CASE XTokenType.FN_TRIM
        CASE XTokenType.FN_LEFT
        CASE XTokenType.FN_RIGHT
        CASE XTokenType.FN_SUBSTR
        CASE XTokenType.FN_PADR
        CASE XTokenType.FN_PADL
        CASE XTokenType.FN_PADC
        CASE XTokenType.FN_SPACE
        CASE XTokenType.FN_REPLICATE
        CASE XTokenType.FN_CHR
        CASE XTokenType.FN_STR
        CASE XTokenType.FN_DTOS
        CASE XTokenType.FN_DTOC
        CASE XTokenType.FN_CTOD
        CASE XTokenType.FN_STOD
        CASE XTokenType.FN_CTOT
        CASE XTokenType.FN_GOMONTH
        CASE XTokenType.FN_LEN
        CASE XTokenType.FN_VAL
        CASE XTokenType.FN_INT
        CASE XTokenType.FN_ROUND
        CASE XTokenType.FN_ABS
        CASE XTokenType.FN_FLOOR
        CASE XTokenType.FN_CEILING
        CASE XTokenType.FN_MOD
        CASE XTokenType.FN_SIGN
        CASE XTokenType.FN_YEAR
        CASE XTokenType.FN_MONTH
        CASE XTokenType.FN_DAY
        CASE XTokenType.FN_DOW
        CASE XTokenType.FN_WEEK
        CASE XTokenType.FN_HOUR
        CASE XTokenType.FN_MINUTE
        CASE XTokenType.FN_SEC
        CASE XTokenType.FN_ASC
        CASE XTokenType.FN_AT
        CASE XTokenType.FN_ATC
        CASE XTokenType.FN_RAT
        CASE XTokenType.FN_OCCURS
        CASE XTokenType.BETWEEN
        CASE XTokenType.FN_ISALPHA
        CASE XTokenType.FN_ISDIGIT
        CASE XTokenType.FN_ISLOWER
        CASE XTokenType.FN_ISUPPER
        CASE XTokenType.FN_ISBLANK
        CASE XTokenType.FN_LIKE
        CASE XTokenType.MIN
        CASE XTokenType.MAX
            RETURN TRUE
        END SWITCH
        RETURN FALSE

    PRIVATE STATIC METHOD InferWidenedBranchExpressions(branches AS IList<SqlExpressionContext>, ;
        aliases AS IDictionary<STRING,STRING>, derivedTables AS Dictionary<STRING,FoxSelectContext>, ;
        subqueryResults AS SqlSubqueryResultStore, schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition
        LOCAL merged := NULL AS SqlFieldDefinition
        LOCAL sawNull := FALSE AS LOGIC
        FOREACH VAR branch IN branches
            IF SqlExpressionAnalysis.IsNullLiteralExpression(branch)
                sawNull := TRUE
                LOOP
            ENDIF
            VAR branchDef := InferScalarProjectionFieldDefinition(branch, aliases, derivedTables, subqueryResults, schemaCache)
            IF branchDef == NULL
                RETURN NULL
            ENDIF
            IF merged == NULL
                merged := SqlFieldDefinition{NULL, FieldTypeCode(branchDef), branchDef:Width, branchDef:Decimals, NULL, (LONG)DBFFieldFlags.Nullable}
            ELSEIF !TryWidenFieldDefinitions(merged, branchDef, OUT merged)
                RETURN NULL
            ENDIF
        NEXT
        IF merged == NULL
            RETURN IIF(sawNull, SqlFieldDefinition{NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}, NULL)
        ENDIF
        RETURN merged

    PRIVATE STATIC METHOD InferFunctionFieldDefinition(functionCall AS SqlFunctionCallExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>, derivedTables AS Dictionary<STRING,FoxSelectContext>, ;
        subqueryResults AS SqlSubqueryResultStore, schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition
        IF functionCall:FunctionToken == NULL
            RETURN NULL
        ENDIF
        VAR temporalType := TemporalProjectionType(functionCall)
        IF temporalType != NULL
            RETURN SqlFieldDefinition{NULL, temporalType, 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF

        VAR tokenType := functionCall:FunctionToken:Type
        VAR args := functionCall:Exprs
        LOCAL argCount := IIF(args != NULL, args:Count, 0) AS INT
        LOCAL defaultFlags := (LONG)DBFFieldFlags.Nullable AS LONG

        SWITCH tokenType
        // Logical functions
        CASE XTokenType.ISNULL
        CASE XTokenType.INLIST
        CASE XTokenType.FN_EMPTY
        CASE XTokenType.FN_DELETED
        CASE XTokenType.BETWEEN
        CASE XTokenType.FN_BOF
        CASE XTokenType.FN_EOF
        CASE XTokenType.FN_FOUND
        CASE XTokenType.FN_ISALPHA
        CASE XTokenType.FN_ISDIGIT
        CASE XTokenType.FN_ISLOWER
        CASE XTokenType.FN_ISUPPER
        CASE XTokenType.FN_ISBLANK
        CASE XTokenType.FN_LIKE
            RETURN SqlFieldDefinition{NULL, "L", 1, 0, NULL, defaultFlags}

        // Additional temporal functions
        CASE XTokenType.FN_CTOD
        CASE XTokenType.FN_STOD
            IF argCount == 1
                RETURN SqlFieldDefinition{NULL, "D", 8, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_CTOT
            IF argCount == 1
                RETURN SqlFieldDefinition{NULL, "T", 8, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_GOMONTH
            IF argCount == 2
                RETURN SqlFieldDefinition{NULL, "D", 8, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL

        // Character width-preserving functions
        CASE XTokenType.FN_UPPER
        CASE XTokenType.FN_LOWER
        CASE XTokenType.FN_PROPER
        CASE XTokenType.FN_ALLTRIM
        CASE XTokenType.FN_LTRIM
        CASE XTokenType.FN_RTRIM
        CASE XTokenType.FN_TRIM
            IF argCount >= 1
                VAR argDef := InferScalarProjectionFieldDefinition(args[0], aliases, derivedTables, subqueryResults, schemaCache)
                IF argDef != NULL
                    VAR argCode := FieldTypeCode(argDef)
                    IF argCode == "C" .OR. argCode == "V" .OR. argCode == "M"
                        RETURN SqlFieldDefinition{NULL, argCode, argDef:Width, 0, NULL, defaultFlags}
                    ENDIF
                ENDIF
            ENDIF
            RETURN NULL

        // Fixed-width character functions
        CASE XTokenType.FN_LEFT
        CASE XTokenType.FN_RIGHT
            IF argCount == 2 .AND. SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR sliceWidth) .AND. ;
               sliceWidth > 0 .AND. sliceWidth <= 254
                VAR srcDef := InferScalarProjectionFieldDefinition(args[0], aliases, derivedTables, subqueryResults, schemaCache)
                IF srcDef != NULL .AND. FieldTypeCode(srcDef) == "C"
                    sliceWidth := Math.Min(sliceWidth, Math.Max(1, (INT)srcDef:Width))
                ENDIF
                RETURN SqlFieldDefinition{NULL, "C", sliceWidth, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_PADR
        CASE XTokenType.FN_PADL
        CASE XTokenType.FN_PADC
            IF (argCount == 2 .OR. argCount == 3) .AND. SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR padWidth) .AND. ;
               padWidth > 0 .AND. padWidth <= 254
                RETURN SqlFieldDefinition{NULL, "C", padWidth, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_SPACE
            IF argCount == 1 .AND. SqlExpressionAnalysis.TryExtractIntLiteral(args[0], OUT VAR spaceWidth) .AND. ;
               spaceWidth > 0 .AND. spaceWidth <= 254
                RETURN SqlFieldDefinition{NULL, "C", spaceWidth, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_SUBSTR
            IF argCount == 3 .AND. SqlExpressionAnalysis.TryExtractIntLiteral(args[2], OUT VAR subWidth) .AND. ;
               subWidth > 0 .AND. subWidth <= 254
                RETURN SqlFieldDefinition{NULL, "C", subWidth, 0, NULL, defaultFlags}
            ELSEIF argCount == 2 .AND. SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR startPos) .AND. startPos >= 1
                VAR srcDef := InferScalarProjectionFieldDefinition(args[0], aliases, derivedTables, subqueryResults, schemaCache)
                IF srcDef != NULL .AND. FieldTypeCode(srcDef) == "C"
                    LOCAL remain := Math.Max(1, (INT)srcDef:Width - startPos + 1) AS INT
                    RETURN SqlFieldDefinition{NULL, "C", Math.Min(254, remain), 0, NULL, defaultFlags}
                ENDIF
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_REPLICATE
            IF argCount == 2 .AND. SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR repCount) .AND. repCount > 0
                VAR srcDef := InferScalarProjectionFieldDefinition(args[0], aliases, derivedTables, subqueryResults, schemaCache)
                IF srcDef != NULL .AND. FieldTypeCode(srcDef) == "C"
                    LOCAL totalWidth := (INT)srcDef:Width * repCount AS INT
                    IF totalWidth > 254
                        RETURN SqlFieldDefinition{NULL, "M", 4, 0, NULL, defaultFlags}
                    ENDIF
                    RETURN SqlFieldDefinition{NULL, "C", Math.Max(1, totalWidth), 0, NULL, defaultFlags}
                ENDIF
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_CHR
        CASE XTokenType.FN_VARTYPE
        CASE XTokenType.FN_TYPE
            IF argCount >= 1
                RETURN SqlFieldDefinition{NULL, "C", 1, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_DTOS
            IF argCount == 1
                RETURN SqlFieldDefinition{NULL, "C", 8, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_DTOC
            IF argCount == 1
                RETURN SqlFieldDefinition{NULL, "C", 10, 0, NULL, defaultFlags}
            ELSEIF argCount == 2 .AND. SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR dtocMode) .AND. dtocMode == 1
                RETURN SqlFieldDefinition{NULL, "C", 8, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_STR
            IF argCount == 1
                RETURN SqlFieldDefinition{NULL, "C", 10, 0, NULL, defaultFlags}
            ELSEIF (argCount == 2 .OR. argCount == 3) .AND. SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR strWidth) .AND. ;
                   strWidth > 0 .AND. strWidth <= 254
                RETURN SqlFieldDefinition{NULL, "C", strWidth, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL

        // Numeric functions
        CASE XTokenType.FN_YEAR
            IF argCount == 1
                RETURN SqlFieldDefinition{NULL, "N", 4, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_MONTH
        CASE XTokenType.FN_DAY
        CASE XTokenType.FN_DOW
        CASE XTokenType.FN_WEEK
        CASE XTokenType.FN_HOUR
        CASE XTokenType.FN_MINUTE
        CASE XTokenType.FN_SEC
            IF argCount >= 1
                RETURN SqlFieldDefinition{NULL, "N", 2, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_LEN
        CASE XTokenType.FN_RECNO
        CASE XTokenType.FN_RECCOUNT
        CASE XTokenType.FN_AT
        CASE XTokenType.FN_ATC
        CASE XTokenType.FN_RAT
        CASE XTokenType.FN_OCCURS
        CASE XTokenType.FN_ASC
        CASE XTokenType.FN_SIGN
        CASE XTokenType.FN_INT
        CASE XTokenType.FN_FLOOR
        CASE XTokenType.FN_CEILING
            RETURN SqlFieldDefinition{NULL, "N", 10, 0, NULL, defaultFlags}
        CASE XTokenType.FN_VAL
            IF argCount == 1
                RETURN SqlFieldDefinition{NULL, "N", 20, 4, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_ABS
            IF argCount == 1
                VAR numDef := InferScalarProjectionFieldDefinition(args[0], aliases, derivedTables, subqueryResults, schemaCache)
                IF numDef != NULL .AND. SqlKeySemantics.IsNumeric(FieldTypeCode(numDef))
                    RETURN SqlFieldDefinition{NULL, FieldTypeCode(numDef), numDef:Width, numDef:Decimals, NULL, defaultFlags}
                ENDIF
                RETURN SqlFieldDefinition{NULL, "N", 20, 4, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_ROUND
            IF argCount == 2
                VAR numDef := InferScalarProjectionFieldDefinition(args[0], aliases, derivedTables, subqueryResults, schemaCache)
                IF numDef != NULL .AND. FieldTypeCode(numDef) == "Y"
                    RETURN SqlFieldDefinition{NULL, "Y", 8, 4, NULL, defaultFlags}
                ENDIF
                LOCAL decimals := 4 AS INT
                IF SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR roundDec)
                    decimals := Math.Min(10, Math.Max(0, roundDec))
                ENDIF
                LOCAL width := IIF(numDef != NULL .AND. FieldTypeCode(numDef) == "N", (INT)numDef:Width + 1, 20) AS INT
                width := Math.Min(20, Math.Max(width, decimals + IIF(decimals > 0, 2, 1)))
                RETURN SqlFieldDefinition{NULL, "N", width, decimals, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_MOD
            IF argCount == 2
                VAR widened := InferWidenedBranchExpressions(args, aliases, derivedTables, subqueryResults, schemaCache)
                RETURN widened ?? SqlFieldDefinition{NULL, "N", 20, 4, NULL, defaultFlags}
            ENDIF
            RETURN NULL

        // Coalescing, conditional, and multi-argument MIN/MAX functions
        CASE XTokenType.FN_NVL
        CASE XTokenType.FN_EVL
            IF argCount == 2
                RETURN InferWidenedBranchExpressions(args, aliases, derivedTables, subqueryResults, schemaCache)
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_IIF
            IF argCount == 3
                RETURN InferWidenedBranchExpressions(<SqlExpressionContext>{args[1], args[2]}, ;
                    aliases, derivedTables, subqueryResults, schemaCache)
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_ICASE
            IF argCount >= 2
                VAR valueBranches := List<SqlExpressionContext>{}
                FOR LOCAL i := 1 AS INT TO argCount - 1 STEP 2
                    valueBranches:Add(args[i])
                NEXT
                IF (argCount % 2) == 1
                    valueBranches:Add(args[argCount - 1])
                ENDIF
                RETURN InferWidenedBranchExpressions(valueBranches, aliases, derivedTables, subqueryResults, schemaCache)
            ENDIF
            RETURN NULL
        CASE XTokenType.MIN
        CASE XTokenType.MAX
            IF argCount >= 2
                RETURN InferWidenedBranchExpressions(args, aliases, derivedTables, subqueryResults, schemaCache)
            ENDIF
            RETURN NULL
        END SWITCH
        RETURN NULL
END CLASS

END NAMESPACE
