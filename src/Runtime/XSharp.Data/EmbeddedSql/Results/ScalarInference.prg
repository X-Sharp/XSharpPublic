//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    // A materialized subquery must preserve the same expression value as a direct scan.
    PRIVATE STATIC METHOD SubqueryOutputField(expression AS SqlExpressionContext, column AS SqlFieldDefinition, inference AS SqlFunctionInference, ;
        kind := SqlInMemorySubqueryKind.Scalar AS SqlInMemorySubqueryKind) AS SqlFieldDefinition
        IF column == NULL
            RETURN NULL
        ENDIF
        VAR operand := SqlExpressionContext.Unwrap(expression)
        IF column:FieldType == DbFieldType.Character .AND. HasVariableTextResult(operand, inference)
            RETURN SqlFieldDefinition{column:Name, "V", column:Width, 0, column:Alias, (LONG)column:Flags}
        ENDIF
        // Membership uses raw row expressions but compares constants and aggregates at the projected scale.
        IF kind == SqlInMemorySubqueryKind.ValueList .AND. !(operand IS SqlAggregateExpressionContext) .AND. ;
           SqlSelectProjection.NumericConversion(operand, column) != NULL .AND. !IsConstantProjection(operand)
            RETURN SqlFieldDefinition{column:Name, "B", 8, 0, column:Alias, (LONG)column:Flags}
        ENDIF
        RETURN column

    PRIVATE STATIC METHOD IsConstantProjection(expression AS SqlExpressionContext) AS LOGIC
        IF expression IS SqlCastExpressionContext VAR castExpr
            expression := castExpr:Expr
        ENDIF
        RETURN SqlExpressionAnalysis.IsConstantArithmetic(expression)

    // Preserve the actual expression length through a temporary cursor. Explicit casts and
    // fixed-width fields already carry their padding, even inside another expression.
    PRIVATE STATIC METHOD HasVariableTextResult(expression AS SqlExpressionContext, inference AS SqlFunctionInference) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLiteralExpressionContext VAR literal
            RETURN literal:Token:Type == XTokenType.STRING_CONST .AND. literal:DecodeString():Length == 0
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregate
            RETURN HasVariableTextResult(aggregate:Argument, inference)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            RETURN HasVariableTextResult(binary:Left, inference) .OR. HasVariableTextResult(binary:Right, inference)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR fn
            IF RuntimeState.Dialect == XSharpDialect.FoxPro .AND. SqlVfpDialectEvaluator.VariableText(fn, inference)
                RETURN TRUE
            ENDIF
            SWITCH fn:FunctionToken:Type
            CASE XTokenType.FN_UPPER
            CASE XTokenType.FN_LOWER
            CASE XTokenType.FN_PROPER
            CASE XTokenType.FN_LEFT
            CASE XTokenType.FN_RIGHT
            CASE XTokenType.FN_REPLICATE
            CASE XTokenType.FN_SUBSTR
                RETURN fn:Exprs:Count > 0 .AND. HasVariableTextResult(fn:Exprs[0], inference)
            CASE XTokenType.FN_STUFF
            CASE XTokenType.FN_STRTRAN
                RETURN RuntimeState.Dialect == XSharpDialect.FoxPro .AND. fn:Exprs:Count > 0 .AND. HasVariableTextResult(fn:Exprs[0], inference)
            CASE XTokenType.FN_ALLTRIM
            CASE XTokenType.FN_LTRIM
            CASE XTokenType.FN_RTRIM
            CASE XTokenType.FN_TRIM
            CASE XTokenType.FN_IIF
            CASE XTokenType.FN_ICASE
            CASE XTokenType.FN_NVL
            CASE XTokenType.FN_EVL
                RETURN TRUE
            END SWITCH
        ENDIF
        RETURN FALSE

    // An independent UNION arm shares the outer scope for work-area isolation
    // but still samples its own first physical record.
    PRIVATE STATIC METHOD BranchInference(branch AS FoxSelectContext, outerScope AS SqlCorrelationScope) AS SqlFunctionInference
        VAR aliases := SqlAliasScope{branch:TableAliases, outerScope?:AliasScope}
        VAR inference := SqlFunctionInference{aliases, branch:DerivedTables, NULL, NULL}
        inference:SampleBlank := outerScope != NULL .AND. HasSingleBranchExternalReference(branch, outerScope, branch:WhereClause)
        RETURN inference

    PRIVATE STATIC METHOD InferCorrelatedScalarResultFieldDefinition(query AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope) AS SqlFieldDefinition
        IF query:SelectList:Count != 1
            RETURN NULL
        ENDIF
        VAR areaScope := SqlWorkAreaScope.Capture()
        VAR openedTables := List<SqlOwnedCursor>{}
        LOCAL statementFailure := NULL AS Exception
        TRY
            IF !OpenInferenceTables(query, openedTables)
                RETURN NULL
            ENDIF
            VAR inference := BranchInference(query, outerScope)
            VAR merged := inference:ProjectionField(query:SelectList[0], OUT VAR _, OUT VAR _)
            IF merged == NULL .OR. query:UnionBranches == NULL .OR. query:UnionBranches:Count == 0
                RETURN SubqueryOutputField(query:SelectList[0], merged, inference)
            ENDIF
            FOREACH VAR branch IN query:UnionBranches
                IF branch:SelectList:Count != 1 .OR. !OpenInferenceTables(branch, openedTables)
                    RETURN NULL
                ENDIF
                inference := BranchInference(branch, outerScope)
                VAR nextDef := inference:ProjectionField(branch:SelectList[0], OUT VAR _, OUT VAR _)
                IF nextDef == NULL .OR. !TryUnionField(merged, nextDef, OUT merged)
                    RETURN NULL
                ENDIF
            NEXT
            RETURN merged
        CATCH failure AS Exception
            statementFailure := failure
            THROW
        FINALLY
            CloseInferenceTables(openedTables, areaScope, statementFailure)
        END TRY

    PRIVATE STATIC METHOD CloseInferenceTables(openedTables AS List<SqlOwnedCursor>, ;
        areaScope AS SqlWorkAreaScope, statementFailure AS Exception) AS VOID
        TRY
            SqlTableFiles.CloseSources(openedTables, statementFailure)
        FINALLY
            areaScope:Restore()
        END TRY
        RETURN

    PRIVATE STATIC METHOD OpenInferenceTables(query AS FoxSelectContext, ;
        openedTables AS IList<SqlOwnedCursor>) AS LOGIC
        IF query == NULL
            RETURN TRUE
        ENDIF
        FOREACH VAR tableName IN query:TableList
            IF query:DerivedTables != NULL .AND. query:DerivedTables:TryGetValue(tableName, OUT VAR derivedQuery)
                IF !OpenInferenceTables(derivedQuery, openedTables)
                    RETURN FALSE
                ENDIF
            ELSEIF !SqlSelectSourceSet.TryAcquire(tableName, openedTables, "SQL column binding", OUT VAR _)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE
END CLASS

END NAMESPACE
