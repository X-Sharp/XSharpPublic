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

// Evaluation is confined to this execution's alias and callback bindings.
INTERNAL STRUCTURE SqlMetadataSampler
    INTERNAL INITONLY Aliases AS IDictionary<STRING,STRING>
    PRIVATE INITONLY SampleBlank AS LOGIC
    INTERNAL Samples AS SqlProjectionSamples

    INTERNAL CONSTRUCTOR(aliases AS IDictionary<STRING,STRING>, sampleBlank AS LOGIC)
        SELF:Aliases := aliases
        SELF:SampleBlank := sampleBlank
        SELF:Samples := NULL

    // VFP sizes expressions from physical record one, even if WHERE
    // excludes it. Only bound result preparation can opt into host calls.
    PRIVATE STATIC METHOD CanSample(expression AS SqlExpressionContext, aliases AS SqlAliasScope, table REF STRING, host AS LOGIC) AS LOGIC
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
               !(RuntimeState.Dialect == XSharpDialect.FoxPro .AND. SqlFunctionClassification.IsPureFunction(fn))
                RETURN FALSE
            ENDIF
        ELSEIF !(expression IS SqlCompareExpressionContext .OR. expression IS SqlIsNullExpressionContext .OR. ;
                 expression IS SqlLogicExpressionContext .OR. expression IS SqlCastExpressionContext .OR. ;
                 (RuntimeState.Dialect == XSharpDialect.FoxPro .AND. (expression IS SqlBinaryExpressionContext .OR. expression IS SqlPrefixExpressionContext)))
            RETURN FALSE
        ENDIF
        VAR sourceTable := table
        VAR safe := TRUE
        expression:ForEachChild({ child => safe := safe .AND. CanSample(child, aliases, REF sourceTable, host) })
        table := sourceTable
        RETURN safe

    INTERNAL METHOD CanPrepare(expression AS SqlExpressionContext) AS LOGIC
        LOCAL table := NULL AS STRING
        IF expression IS SqlAggregateExpressionContext VAR agg
            expression := agg:Argument
        ENDIF
        RETURN CanSample(expression, (SELF:Aliases ASTYPE SqlAliasScope) ?? SqlAliasScope{SELF:Aliases}, REF table, TRUE)

    INTERNAL METHOD TrySample(expression AS SqlExpressionContext, value OUT USUAL) AS LOGIC
        IF SELF:Samples != NULL .AND. SqlProjectionSamples.HasCallback(expression)
            RETURN SELF:Samples:DefinitionValue(expression, OUT value)
        ENDIF
        RETURN SELF:EvaluateSample(expression, OUT value, FALSE, FALSE)

    INTERNAL METHOD EvaluateSample(expression AS SqlExpressionContext, value OUT USUAL, host AS LOGIC, required AS LOGIC) AS LOGIC
        value := NIL
        VAR aliases := (SELF:Aliases ASTYPE SqlAliasScope) ?? SqlAliasScope{SELF:Aliases}
        LOCAL table := NULL AS STRING
        IF !CanSample(expression, aliases, REF table, host)
            RETURN FALSE
        ENDIF
        VAR context := SqlExpressionEvaluationContext{aliases} { DirectFieldScope := aliases }
        VAR position := SqlSubqueryPosition{}
        LOCAL source := NULL AS IRdd
        IF table != NULL
            source := SqlWorkarea.TryGetRdd(table)
            IF !SqlSourceStability.HasStableFields(source) .OR. !SqlSourceStability.IsStableFieldSource(source, FALSE) .OR. ;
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
END STRUCTURE

END NAMESPACE
