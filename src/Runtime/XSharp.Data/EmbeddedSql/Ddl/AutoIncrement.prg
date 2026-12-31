//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data
USING XSharp.Parsers
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING System.Collections.Generic
USING System.Globalization
USING System.IO
USING System.Linq
USING System.Text
BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlAutoIncrement
    // Resolve options before opening or staging the target. Expressions see the
    // caller's current record, and a failed option must stop later evaluations.
    INTERNAL STATIC METHOD ResolveAutoIncrement(column AS FoxColumnContext) AS VOID
        IF !column:IsAutoIncrement
            RETURN
        ENDIF
        IF column:NextValueExpression != NULL
            column:NextValue := EvaluateAutoIncrement(column:NextValueExpression)
        ENDIF
        IF column:NextValue == Int32.MinValue
            THROW SqlErrors.Create(SqlErrorCode.NumericOverflow, "AUTOINC NEXTVALUE overflow")
        ENDIF
        IF column:StepExpression != NULL
            column:StepValue := EvaluateAutoIncrement(column:StepExpression)
        ENDIF
        IF column:StepValue < 1 .OR. column:StepValue > Byte.MaxValue
            THROW SqlErrors.Create(SqlErrorCode.InvalidFunctionArgument, "AUTOINC STEP must be between 1 and 255")
        ENDIF
        RETURN

    PRIVATE STATIC METHOD EvaluateAutoIncrement(expression AS SqlExpressionContext) AS LONG
        LOCAL value AS USUAL
        TRY
            VAR aliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
            VAR caller := RuntimeState.Workareas:CurrentWorkarea
            IF caller != NULL
                aliases:Add(caller:Alias, caller:Alias)
            ENDIF
            VAR context := SqlExpressionEvaluationContext{aliases, NULL, NULL, NULL, FALSE, SqlDialectEvaluator.AutoIncrement}
            context:UseSqlComparison := FALSE
            value := SqlExpressionExecutor.CompileValue(expression, context):Value()
        CATCH failure AS Error
            IF failure:Gencode == EG_NOVAR .OR. failure:SubCode == EDB_FIELDNAME
                THROW SqlErrors.Create(SqlErrorCode.VariableNotFound, failure:Message)
            ENDIF
            THROW
        END TRY
        IF IsNil(value) .OR. value:IsNull .OR. !value:IsNumeric
            THROW SqlErrors.Create(SqlErrorCode.InvalidFunctionArgument, "AUTOINC requires a numeric value")
        ENDIF
        // VFP truncates to a signed 64-bit integer and keeps its low 32 bits.
        // Values outside that conversion's range yield zero on both targets.
        VAR number := Math.Truncate((REAL8)value)
        IF Double.IsNaN(number) .OR. Double.IsInfinity(number)
            THROW SqlErrors.Create(SqlErrorCode.NumericOverflow, "AUTOINC numeric overflow")
        ENDIF
        IF number >= 9223372036854775808.0 .OR. number < -9223372036854775808.0
            RETURN 0
        ENDIF
        BEGIN UNCHECKED
            RETURN (LONG)(INT64)number
        END UNCHECKED

    INTERNAL STATIC METHOD InitializeAutoIncrementColumns(table AS FoxCreateTableContext, aliasName AS STRING) AS VOID
        FOR VAR index := 0 TO table:Columns:Count - 1
            VAR column := table:Columns[index]
            IF column:IsAutoIncrement .AND. (column:NextValue != 1 .OR. column:StepValue != 1)
                VAR rdd := SqlWorkarea.GetRddRequired(aliasName, "CREATE AUTOINC")
                LOCAL fieldPosition := index + 1 AS LONG
                IF column:NextValue != 1
                    rdd:FieldInfo(fieldPosition, DBS_COUNTER, column:NextValue)
                ENDIF
                IF column:StepValue != 1
                    rdd:FieldInfo(fieldPosition, DBS_STEP, column:StepValue)
                ENDIF
                IF System.Convert.ToInt32(rdd:FieldInfo(fieldPosition, DBS_COUNTER, NULL)) != column:NextValue .OR. ;
                    System.Convert.ToInt32(rdd:FieldInfo(fieldPosition, DBS_STEP, NULL)) != column:StepValue
                    THROW Error{"Could not initialize AUTOINC for " + column:Name}
                ENDIF
            ENDIF
        NEXT
        RETURN
END CLASS

END NAMESPACE
