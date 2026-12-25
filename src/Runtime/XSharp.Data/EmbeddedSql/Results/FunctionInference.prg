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

// Recursive metadata inference shares the caller's bindings and schema cache.
// A function with no static definition keeps the runtime projection fallback.
INTERNAL STRUCTURE SqlFunctionInference
    INTERNAL INITONLY SampleBlank AS LOGIC
    INTERNAL InsideConstant AS LOGIC
    INTERNAL Samples AS SqlProjectionSamples
    INTERNAL INITONLY Aliases AS IDictionary<STRING,STRING>
    INTERNAL INITONLY DerivedTables AS Dictionary<STRING,FoxSelectContext>
    INTERNAL INITONLY SubqueryResults AS SqlSubqueryResultStore
    INTERNAL INITONLY SchemaCache AS Dictionary<STRING, SqlFieldDefinition[]>

    INTERNAL CONSTRUCTOR(aliases AS IDictionary<STRING,STRING>, derivedTables AS Dictionary<STRING,FoxSelectContext>, ;
        subqueryResults AS SqlSubqueryResultStore, schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>, ;
        sampleBlank := FALSE AS LOGIC)
        SELF:Aliases := aliases
        SELF:DerivedTables := derivedTables
        SELF:SubqueryResults := subqueryResults
        SELF:SchemaCache := schemaCache
        SELF:SampleBlank := sampleBlank
        RETURN

    INTERNAL METHOD Argument(expression AS SqlExpressionContext, asOperand := TRUE AS LOGIC) AS SqlFieldDefinition
        RETURN SqlEngine.InferExpressionField(SqlExpressionContext.Unwrap(expression), SELF, asOperand, OUT VAR _)

    INTERNAL METHOD Operand(expression AS SqlExpressionContext, isNullLiteral := FALSE AS LOGIC) AS SqlExpressionDefinition
        expression := SqlExpressionContext.Unwrap(expression)
        IF isNullLiteral
            RETURN SqlExpressionDefinition{expression, NULL}
        ENDIF
        VAR field := SqlEngine.InferExpressionField(expression, SELF, TRUE, OUT VAR integerResult)
        IF !integerResult .AND. field != NULL .AND. RuntimeState.Dialect == XSharpDialect.FoxPro
            integerResult := SqlVfpDialectEvaluator.IntegerOperand(expression, field)
        ENDIF
        RETURN SqlExpressionDefinition{expression, field, integerResult}

    // IIF and ICASE conditions do not contribute to the result type or nullability.
    PRIVATE STATIC METHOD IsValueArgument(tokenType AS XTokenType, index AS INT, count AS INT) AS LOGIC
        IF tokenType == XTokenType.FN_IIF
            RETURN index > 0
        ENDIF
        RETURN tokenType != XTokenType.FN_ICASE .OR. (index % 2) == 1 .OR. index == count - 1

    PRIVATE STATIC METHOD AnyArgumentNullable(tokenType AS XTokenType, args AS IList<SqlExpressionContext>, ;
        aliases AS SqlAliasScope, nullExtendedTables AS Dictionary<STRING,LOGIC>) AS LOGIC
        IF args == NULL
            RETURN FALSE
        ENDIF
        FOR VAR i := 0 TO args:Count - 1
            IF IsValueArgument(tokenType, i, args:Count) .AND. SqlEngine.IsSelectProjectionNullable(args[i], aliases, nullExtendedTables)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    INTERNAL STATIC METHOD IsNullable(functionCall AS SqlFunctionCallExpressionContext, ;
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

        IF TemporalType(tokenType, argCount) != NULL .OR. IsKnownNullPropagatingFunction(tokenType)
            RETURN AnyArgumentNullable(tokenType, args, aliases, nullExtendedTables)
        ENDIF
        RETURN TRUE

    // Only constrain positions with a known VFP signature. Unknown argument
    // types and callbacks are left to the evaluator.
    INTERNAL STATIC METHOD ArgumentTypes(kind AS XTokenType, index AS INT) AS STRING
        SWITCH kind
        CASE XTokenType.FN_LEFT
        CASE XTokenType.FN_RIGHT
        CASE XTokenType.FN_SUBSTR
        CASE XTokenType.FN_REPLICATE
            RETURN IIF(index == 0, "CVMQW", "INFBY")
        CASE XTokenType.FN_LEN
        CASE XTokenType.FN_ASC
        CASE XTokenType.FN_VAL
        CASE XTokenType.FN_UPPER
        CASE XTokenType.FN_LOWER
        CASE XTokenType.FN_PROPER
        CASE XTokenType.FN_ALLTRIM
        CASE XTokenType.FN_LTRIM
        CASE XTokenType.FN_RTRIM
        CASE XTokenType.FN_TRIM
        CASE XTokenType.FN_CTOD
        CASE XTokenType.FN_STOD
        CASE XTokenType.FN_CTOT
            RETURN IIF(index == 0, "CVMQW", NULL)
        CASE XTokenType.FN_SPACE
        CASE XTokenType.FN_CHR
        CASE XTokenType.FN_STR
        CASE XTokenType.FN_ABS
        CASE XTokenType.FN_INT
        CASE XTokenType.FN_ROUND
        CASE XTokenType.FN_MOD
        CASE XTokenType.FN_FLOOR
        CASE XTokenType.FN_CEILING
        CASE XTokenType.FN_SIGN
        CASE XTokenType.FN_SQRT
        CASE XTokenType.FN_EXP
        CASE XTokenType.FN_LOG
        CASE XTokenType.FN_LOG10
            RETURN "INFBY"
        CASE XTokenType.FN_DTOT
            RETURN "D"
        CASE XTokenType.FN_TTOD
            RETURN "T"
        CASE XTokenType.FN_YEAR
        CASE XTokenType.FN_MONTH
        CASE XTokenType.FN_DAY
        CASE XTokenType.FN_HOUR
        CASE XTokenType.FN_MINUTE
        CASE XTokenType.FN_SEC
        CASE XTokenType.FN_DTOS
        CASE XTokenType.FN_DTOC
        CASE XTokenType.FN_GOMONTH
        CASE XTokenType.FN_DOW
        CASE XTokenType.FN_WEEK
            RETURN IIF(index == 0, "DT", "INFBY")
        END SWITCH
        RETURN NULL

    INTERNAL STATIC METHOD ValidateArgument(accepted AS STRING, code AS STRING) AS VOID
        IF !String.IsNullOrEmpty(code) .AND. code != "X" .AND. !accepted:Contains(code)
            THROW SqlExpressionPlan.LogicalError(SqlErrorCode.InvalidFunctionArgument)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD IsKnownNullPropagatingFunction(tokenType AS XTokenType) AS LOGIC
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
        CASE XTokenType.FN_STUFF
        CASE XTokenType.FN_STRTRAN
        CASE XTokenType.FN_SQRT
        CASE XTokenType.FN_EXP
        CASE XTokenType.FN_LOG
        CASE XTokenType.FN_LOG10
        CASE XTokenType.FN_CDOW
        CASE XTokenType.FN_CMONTH
        CASE XTokenType.FN_DATE
        CASE XTokenType.FN_DATETIME
        CASE XTokenType.FN_LIKE
        CASE XTokenType.MIN
        CASE XTokenType.MAX
            RETURN TRUE
        END SWITCH
        RETURN FALSE

    INTERNAL STATIC METHOD Definition(typeCode AS STRING, width AS INT, decimals := 0 AS INT) AS SqlFieldDefinition
        RETURN SqlFieldDefinition{NULL, typeCode, width, decimals, NULL, (LONG)DBFFieldFlags.Nullable}

    INTERNAL STATIC METHOD NumericAggregate(kind AS XTokenType, code AS STRING, width AS INT, scale AS INT) AS SqlFieldDefinition
        IF kind == XTokenType.AVG
            IF RuntimeState.Dialect == XSharpDialect.FoxPro
                scale := Math.Max(scale, Math.Min(18, (INT)RuntimeState.Decimals))
                width := Math.Max(width, scale + 2)
            ELSEIF code != "B"
                scale := Math.Max(2, scale)
            ENDIF
        ENDIF
        RETURN Definition(code, IIF(code == "B", 8, Math.Max(16, width)), scale)

    INTERNAL METHOD ProjectionField(expression AS SqlExpressionContext, incompatible OUT LOGIC, ;
        checkValues OUT LOGIC, membership := FALSE AS LOGIC) AS SqlFieldDefinition
        VAR field := SELF:ResultField(expression, OUT incompatible, OUT checkValues, membership)
        RETURN SqlExpressionDefinition.OutputField(field)

    INTERNAL METHOD ResultField(expression AS SqlExpressionContext, incompatible OUT LOGIC, ;
        checkValues OUT LOGIC, membership := FALSE AS LOGIC) AS SqlFieldDefinition
        checkValues := FALSE
        IF SqlExpressionContext.Unwrap(expression) IS SqlFunctionCallExpressionContext VAR fn
            VAR field := SELF:Infer(fn, OUT incompatible, OUT VAR _)
            IF !membership .AND. fn:FunctionToken != NULL .AND. fn:Exprs?:Count >= 2
                SWITCH fn:FunctionToken:Type
                CASE XTokenType.FN_IIF
                CASE XTokenType.FN_ICASE
                CASE XTokenType.FN_NVL
                CASE XTokenType.FN_EVL
                    RETURN SqlDialectEvaluator.Current:ConditionalField(fn, SELF, field, OUT checkValues)
                END SWITCH
            ENDIF
            RETURN field
        ENDIF
        incompatible := FALSE
        RETURN SELF:Argument(expression, FALSE)

    INTERNAL METHOD Infer(functionCall AS SqlFunctionCallExpressionContext, incompatible OUT LOGIC, integerResult OUT LOGIC) AS SqlFieldDefinition
        incompatible := FALSE
        integerResult := FALSE
        IF functionCall:FunctionToken == NULL
            RETURN NULL
        ENDIF
        VAR tokenType := functionCall:FunctionToken:Type
        VAR args := functionCall:Exprs
        LOCAL argCount := IIF(args != NULL, args:Count, 0) AS INT
        VAR temporal := TemporalType(tokenType, argCount)
        IF temporal != NULL
            RETURN Definition(temporal, 8)
        ENDIF

        SWITCH tokenType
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
            RETURN Definition("L", 1)
        CASE XTokenType.FN_NVL
        CASE XTokenType.FN_EVL
        CASE XTokenType.FN_IIF
        CASE XTokenType.FN_ICASE
        CASE XTokenType.MIN
        CASE XTokenType.MAX
            RETURN IIF(argCount >= 2, SELF:Widen(tokenType, args, OUT incompatible, OUT integerResult), NULL)
        END SWITCH
        VAR number := SqlDialectEvaluator.Current:NumericResult(tokenType, args, SELF, OUT integerResult)
        IF number != NULL
            RETURN number
        ENDIF
        RETURN SELF:NumericField(tokenType, args, argCount, OUT integerResult) ?? ;
            SqlDialectEvaluator.Current:CharacterField(functionCall, SELF) ?? SELF:CharacterField(tokenType, args, argCount)

    PRIVATE STATIC METHOD TemporalType(tokenType AS XTokenType, argCount AS INT) AS STRING
        SWITCH tokenType
        CASE XTokenType.FN_DATE
            RETURN IIF(argCount == 0 .OR. argCount == 3, "D", NULL)
        CASE XTokenType.FN_DATETIME
            RETURN IIF(argCount == 0 .OR. (argCount >= 3 .AND. argCount <= 6), "T", NULL)
        CASE XTokenType.FN_DTOT
            RETURN "T"
        CASE XTokenType.FN_TTOD
            RETURN "D"
        CASE XTokenType.FN_CTOD
        CASE XTokenType.FN_STOD
            RETURN IIF(argCount == 1, "D", NULL)
        CASE XTokenType.FN_CTOT
            RETURN IIF(argCount == 1, "T", NULL)
        CASE XTokenType.FN_GOMONTH
            RETURN IIF(argCount == 2, "D", NULL)
        END SWITCH
        RETURN NULL

    // VFP sizes expressions from physical record one, even if WHERE
    // excludes it. Only bound result preparation can opt into host calls.
    PRIVATE STATIC METHOD CanSample(expression AS SqlExpressionContext, aliases AS SqlAliasScope, table REF STRING, arithmetic AS LOGIC, host AS LOGIC) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLiteralExpressionContext
            RETURN TRUE
        ELSEIF expression IS SqlNameExpressionContext VAR name
            IF !aliases:TryResolveField(name, OUT VAR source, OUT VAR depth, FALSE) .OR. depth != 0
                RETURN FALSE
            ENDIF
            table ??= source
            RETURN String.Equals(source, table, StringComparison.OrdinalIgnoreCase)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR fn
            IF !host .AND. !SqlFunctionMetadata.IsSqlScalar(fn) .AND. ;
               !(arithmetic .AND. RuntimeState.Dialect == XSharpDialect.FoxPro .AND. SqlFunctionClassification.IsPureFunction(fn))
                RETURN FALSE
            ENDIF
        ELSEIF !(expression IS SqlCompareExpressionContext .OR. expression IS SqlIsNullExpressionContext .OR. ;
                 expression IS SqlLogicExpressionContext .OR. expression IS SqlCastExpressionContext .OR. ;
                 (arithmetic .AND. (expression IS SqlBinaryExpressionContext .OR. expression IS SqlPrefixExpressionContext)))
            RETURN FALSE
        ENDIF
        VAR sourceTable := table
        VAR safe := TRUE
        expression:ForEachChild({ child => safe := safe .AND. CanSample(child, aliases, REF sourceTable, arithmetic, host) })
        table := sourceTable
        RETURN safe

    INTERNAL METHOD CanPrepare(expression AS SqlExpressionContext) AS LOGIC
        LOCAL table := NULL AS STRING
        IF expression IS SqlAggregateExpressionContext VAR agg
            expression := agg:Argument
        ENDIF
        RETURN CanSample(expression, (SELF:Aliases ASTYPE SqlAliasScope) ?? SqlAliasScope{SELF:Aliases}, REF table, TRUE, TRUE)

    INTERNAL METHOD TrySample(expression AS SqlExpressionContext, value OUT USUAL, arithmetic := FALSE AS LOGIC) AS LOGIC
        IF SELF:Samples != NULL .AND. SqlProjectionSamples.HasCallback(expression)
            RETURN SELF:Samples:DefinitionValue(expression, OUT value)
        ENDIF
        RETURN SELF:EvaluateSample(expression, OUT value, arithmetic, FALSE, FALSE)

    INTERNAL METHOD EvaluateSample(expression AS SqlExpressionContext, value OUT USUAL, arithmetic AS LOGIC, ;
        host AS LOGIC, required AS LOGIC) AS LOGIC
        value := NIL
        VAR aliases := (SELF:Aliases ASTYPE SqlAliasScope) ?? SqlAliasScope{SELF:Aliases}
        LOCAL table := NULL AS STRING
        IF !CanSample(expression, aliases, REF table, arithmetic, host)
            RETURN FALSE
        ENDIF
        VAR context := SqlExpressionEvaluationContext{aliases} { DirectFieldScope := aliases }
        VAR position := SqlSubqueryPosition{}
        LOCAL source := NULL AS IRdd
        IF table != NULL
            source := SqlWorkarea.TryGetRdd(table)
            IF !SqlSourceStability.IsBuiltinDbf(source) .OR. !SqlSourceStability.IsStableFieldSource(source, FALSE) .OR. ;
               !SqlSubqueryPosition.TryEnter(table, OUT position, OUT VAR _)
                RETURN FALSE
            ENDIF
        ENDIF
        TRY
            IF table != NULL .AND. source:RecCount > 0
                // A correlated scalar binds its conditional against the inner
                // source's blank record, independently of the first matching key.
                VAR blank := SELF:SampleBlank .AND. RuntimeState.Dialect == XSharpDialect.FoxPro
                SqlWorkarea.GoToChecked(source, IIF(blank, 0, 1))
            ENDIF
            value := SqlExpressionExecutor.CompileValue(expression, context):Value()
            RETURN TRUE
        CATCH failure AS Exception WHEN !required .AND. !SqlErrors.IsFatalOrStorageException(failure)
            RETURN FALSE
        FINALLY
            IF table != NULL
                position:Restore()
            ENDIF
        END TRY

    INTERNAL METHOD PreferredArgument(tokenType AS XTokenType, args AS IList<SqlExpressionContext>) AS INT
        IF tokenType == XTokenType.FN_NVL .OR. tokenType == XTokenType.FN_EVL
            IF !SELF:TrySample(args[0], OUT VAR first)
                RETURN -1
            ENDIF
            VAR missing := SqlExpressionPlan.IsUnknown(first)
            // A CAST supplies a typed blank during VFP's metadata pass.
            IF missing .AND. SqlExpressionContext.Unwrap(args[0]) IS SqlCastExpressionContext
                RETURN IIF(tokenType == XTokenType.FN_NVL, 0, 1)
            ENDIF
            RETURN IIF(SqlExpressionPlan.UseFallback(tokenType, first), 1, 0)
        ENDIF
        FOR VAR i := 0 TO args:Count - 2 STEP 2
            IF !SELF:TrySample(args[i], OUT VAR condition)
                RETURN -1
            ENDIF
            IF UsualType(condition) == __UsualType.Logic .AND. (LOGIC)condition
                RETURN i + 1
            ENDIF
        NEXT
        RETURN IIF(args:Count % 2 == 1, args:Count - 1, -1)

    // A mixed conditional has no common DBF column. VFP checks the sampled
    // branch against the outer operand but compares the actual values row by row.
    INTERNAL METHOD MembershipType(expression AS SqlExpressionContext) AS STRING
        IF RuntimeState.Dialect == XSharpDialect.FoxPro .AND. ;
           SqlExpressionContext.Unwrap(expression) IS SqlFunctionCallExpressionContext VAR fn
            VAR kind := fn:FunctionToken:Type
            IF kind == XTokenType.FN_IIF .OR. kind == XTokenType.FN_ICASE
                VAR selected := SELF:PreferredArgument(kind, fn:Exprs)
                IF selected >= 0
                    RETURN SELF:Argument(fn:Exprs[selected])?:TypeCode
                ENDIF
            ENDIF
        ENDIF
        RETURN NULL

    PRIVATE METHOD Widen(tokenType AS XTokenType, args AS IList<SqlExpressionContext>, incompatible OUT LOGIC, integerResult OUT LOGIC) AS SqlFieldDefinition
        incompatible := FALSE
        integerResult := TRUE
        VAR sampled := FALSE
        VAR preferred := -1
        LOCAL chosen := NULL AS SqlFieldDefinition
        LOCAL merged := NULL AS SqlFieldDefinition
        LOCAL sawNull := FALSE AS LOGIC
        FOR VAR i := 0 TO args:Count - 1
            IF !IsValueArgument(tokenType, i, args:Count)
                LOOP
            ENDIF
            IF SqlExpressionAnalysis.IsNullLiteralExpression(args[i])
                sawNull := TRUE
                LOOP
            ENDIF
            VAR operand := SELF:Operand(args[i])
            integerResult := integerResult .AND. operand:IntegerResult
            VAR branch := operand:Field
            IF branch == NULL
                RETURN NULL
            ENDIF
            // No sampling is needed for numeric results or equal-width branches.
            IF !sampled .AND. merged?:FieldType == DbFieldType.Character .AND. branch:FieldType == DbFieldType.Character .AND. ;
               merged:Width != branch:Width .AND. tokenType != XTokenType.MIN .AND. tokenType != XTokenType.MAX
                sampled := TRUE
                preferred := SELF:PreferredArgument(tokenType, args)
                IF preferred >= 0 .AND. preferred < i .AND. !SqlExpressionAnalysis.IsNullLiteralExpression(args[preferred])
                    chosen := merged
                ENDIF
            ENDIF
            IF i == preferred
                chosen := branch
            ENDIF
            IF merged == NULL
                merged := Definition(branch:TypeCode, branch:Width, branch:Decimals)
            ELSEIF !SqlEngine.TryWidenFieldDefinitions(merged, branch, OUT merged)
                incompatible := TRUE
                RETURN NULL
            ENDIF
        NEXT
        IF chosen?:FieldType == DbFieldType.Character .AND. merged?:FieldType == DbFieldType.Character
            RETURN Definition("C", chosen:Width)
        ENDIF
        // Keep enough numeric precision for later rows. A narrow first fallback
        // can otherwise overflow the DBF result column on the next record.
        IF merged?:FieldType == DbFieldType.Integer .AND. (tokenType == XTokenType.FN_NVL .OR. tokenType == XTokenType.FN_EVL)
            RETURN Definition("N", 11)
        ENDIF
        IF merged == NULL .AND. sawNull
            RETURN Definition("L", 1)
        ENDIF
        RETURN merged

    PRIVATE METHOD NumericField(tokenType AS XTokenType, args AS IList<SqlExpressionContext>, argCount AS INT, ;
        integerResult OUT LOGIC) AS SqlFieldDefinition
        integerResult := FALSE
        SWITCH tokenType
        CASE XTokenType.FN_YEAR
            RETURN IIF(argCount == 1, SqlDialectEvaluator.Current:NumericFunctionField(tokenType, 4), NULL)
        CASE XTokenType.FN_MONTH
        CASE XTokenType.FN_DAY
        CASE XTokenType.FN_DOW
        CASE XTokenType.FN_WEEK
            RETURN IIF(argCount >= 1, SqlDialectEvaluator.Current:NumericFunctionField(tokenType, 2), NULL)
        CASE XTokenType.FN_HOUR
        CASE XTokenType.FN_MINUTE
        CASE XTokenType.FN_SEC
            integerResult := TRUE
            RETURN IIF(argCount >= 1, SqlDialectEvaluator.Current:NumericFunctionField(tokenType, 2), NULL)
        CASE XTokenType.FN_LEN
        CASE XTokenType.FN_RECNO
        CASE XTokenType.FN_RECCOUNT
        CASE XTokenType.FN_AT
        CASE XTokenType.FN_ATC
        CASE XTokenType.FN_RAT
        CASE XTokenType.FN_OCCURS
        CASE XTokenType.FN_ASC
        CASE XTokenType.FN_SIGN
            integerResult := TRUE
            RETURN SqlDialectEvaluator.Current:NumericFunctionField(tokenType, 10)
        CASE XTokenType.FN_INT
        CASE XTokenType.FN_FLOOR
        CASE XTokenType.FN_CEILING
            VAR source := IIF(argCount == 1, SELF:Argument(args[0]), NULL)
            integerResult := source?:FieldType != DbFieldType.Currency
            RETURN SqlDialectEvaluator.Current:NumericFunctionField(tokenType, 10, source)
        CASE XTokenType.FN_VAL
            RETURN IIF(argCount == 1, Definition("N", 20, 4), NULL)
        CASE XTokenType.FN_ABS
            IF argCount == 1
                VAR number := SELF:Argument(args[0])
                IF number != NULL .AND. SqlKeySemantics.IsNumeric(number:TypeCode)
                    RETURN Definition(number:TypeCode, number:Width, number:Decimals)
                ENDIF
                RETURN Definition("N", 20, 4)
            ENDIF
        CASE XTokenType.FN_ROUND
            IF argCount == 2
                RETURN RoundedField(SELF:Argument(args[0]), args[1])
            ENDIF
        CASE XTokenType.FN_MOD
            IF argCount == 2
                IF SqlFunctionMetadata.TryGetSqlScalarArity(tokenType, OUT VAR _, OUT VAR _)
                    VAR lhs := SELF:Operand(args[0])
                    VAR rhs := SELF:Operand(args[1])
                    integerResult := lhs:IntegerResult .AND. rhs:IntegerResult
                    RETURN SqlDialectEvaluator.Current:ArithmeticField(XTokenType.MOD, args[0], args[1], lhs:Field, rhs:Field)
                ENDIF
                RETURN SELF:Widen(tokenType, args, OUT VAR _, OUT VAR _) ?? Definition("N", 20, 4)
            ENDIF
        END SWITCH
        RETURN NULL

    PRIVATE STATIC METHOD RoundedField(number AS SqlFieldDefinition, precision AS SqlExpressionContext) AS SqlFieldDefinition
        IF number != NULL .AND. number:FieldType == DbFieldType.Currency
            RETURN Definition("Y", 8, 4)
        ENDIF
        LOCAL decimals := 4 AS INT
        IF SqlExpressionAnalysis.TryExtractIntLiteral(precision, OUT VAR count)
            decimals := Math.Min(10, Math.Max(0, count))
        ENDIF
        VAR width := IIF(number != NULL .AND. number:FieldType == DbFieldType.Number, number:Width + 1, 20)
        width := Math.Min(20, Math.Max(width, decimals + IIF(decimals > 0, 2, 1)))
        RETURN Definition("N", width, decimals)

    PRIVATE STATIC METHOD TryWidth(expression AS SqlExpressionContext, width OUT INT) AS LOGIC
        RETURN SqlExpressionAnalysis.TryExtractIntLiteral(expression, OUT width) .AND. width > 0 .AND. width <= 254

    PRIVATE METHOD CharacterField(tokenType AS XTokenType, args AS IList<SqlExpressionContext>, argCount AS INT) AS SqlFieldDefinition
        SWITCH tokenType
        CASE XTokenType.FN_UPPER
        CASE XTokenType.FN_LOWER
        CASE XTokenType.FN_PROPER
        CASE XTokenType.FN_ALLTRIM
        CASE XTokenType.FN_LTRIM
        CASE XTokenType.FN_RTRIM
        CASE XTokenType.FN_TRIM
            IF argCount >= 1
                VAR source := SELF:Argument(args[0])
                IF source != NULL .AND. (source:FieldType == DbFieldType.Character .OR. ;
                   source:FieldType == DbFieldType.VarChar .OR. source:FieldType == DbFieldType.Memo)
                    IF source:FieldType == DbFieldType.Memo .AND. RuntimeState.Dialect == XSharpDialect.FoxPro
                        RETURN SqlVfpDialectEvaluator.MemoText(args[0], source, SELF)
                    ENDIF
                    RETURN Definition(source:TypeCode, source:Width)
                ENDIF
            ENDIF
        CASE XTokenType.FN_LEFT
        CASE XTokenType.FN_RIGHT
            IF argCount == 2 .AND. TryWidth(args[1], OUT VAR sliceWidth)
                VAR source := SELF:Argument(args[0])
                IF source != NULL .AND. source:FieldType == DbFieldType.Character
                    sliceWidth := Math.Min(sliceWidth, Math.Max(1, source:Width))
                ENDIF
                RETURN Definition("C", sliceWidth)
            ENDIF
        CASE XTokenType.FN_SUBSTR
            IF argCount == 3 .AND. TryWidth(args[2], OUT VAR subWidth)
                IF SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR start) .AND. start > 0
                    VAR source := SELF:Argument(args[0])
                    IF source?:FieldType == DbFieldType.Character
                        subWidth := Math.Min(subWidth, Math.Max(1, source:Width - start + 1))
                    ENDIF
                ENDIF
                RETURN Definition("C", subWidth)
            ELSEIF argCount == 2 .AND. SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR startPos) .AND. startPos >= 1
                VAR source := SELF:Argument(args[0])
                IF source != NULL .AND. source:FieldType == DbFieldType.Character
                    RETURN Definition("C", Math.Min(254, Math.Max(1, source:Width - startPos + 1)))
                ENDIF
            ENDIF
        CASE XTokenType.FN_REPLICATE
            IF argCount == 2 .AND. SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR repeats) .AND. repeats > 0
                VAR source := SELF:Argument(args[0])
                IF source != NULL .AND. source:FieldType == DbFieldType.Character
                    VAR width := source:Width * repeats
                    RETURN IIF(width > 254, Definition("M", 4), Definition("C", Math.Max(1, width)))
                ENDIF
            ENDIF
        OTHERWISE
            RETURN FixedCharacterField(tokenType, args, argCount)
        END SWITCH
        RETURN NULL

    PRIVATE STATIC METHOD FixedCharacterField(tokenType AS XTokenType, args AS IList<SqlExpressionContext>, ;
        argCount AS INT) AS SqlFieldDefinition
        SWITCH tokenType
        CASE XTokenType.FN_CHR
        CASE XTokenType.FN_VARTYPE
        CASE XTokenType.FN_TYPE
            RETURN IIF(argCount >= 1, Definition("C", 1), NULL)
        CASE XTokenType.FN_DTOS
            RETURN IIF(argCount == 1, Definition("C", 8), NULL)
        CASE XTokenType.FN_DTOC
            IF argCount == 1
                RETURN Definition("C", 10)
            ELSEIF argCount == 2 .AND. SqlExpressionAnalysis.TryExtractIntLiteral(args[1], OUT VAR mode) .AND. mode == 1
                RETURN Definition("C", 8)
            ENDIF
        CASE XTokenType.FN_SPACE
            IF argCount == 1 .AND. TryWidth(args[0], OUT VAR spaceWidth)
                RETURN Definition("C", spaceWidth)
            ENDIF
        CASE XTokenType.FN_PADR
        CASE XTokenType.FN_PADL
        CASE XTokenType.FN_PADC
        CASE XTokenType.FN_STR
            IF tokenType == XTokenType.FN_STR .AND. argCount == 1
                RETURN Definition("C", 10)
            ELSEIF (argCount == 2 .OR. argCount == 3) .AND. TryWidth(args[1], OUT VAR width)
                RETURN Definition("C", width)
            ENDIF
        END SWITCH
        RETURN NULL
END STRUCTURE

END NAMESPACE
