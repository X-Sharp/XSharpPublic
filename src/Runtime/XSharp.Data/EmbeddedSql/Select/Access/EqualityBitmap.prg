//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlFieldEquality
    INTERNAL FieldName AS STRING
    INTERNAL FieldPosition AS INT
    INTERNAL FieldType AS STRING
    INTERNAL Value AS USUAL
    INTERNAL FieldOnRight AS LOGIC
    INTERNAL NullableField AS LOGIC

    INTERNAL CONSTRUCTOR(fieldName AS STRING, fieldPosition AS INT, fieldType AS STRING, ;
        literalValue AS OBJECT, fieldOnRight AS LOGIC, nullableField AS LOGIC)
        SELF:FieldName := fieldName
        SELF:FieldPosition := fieldPosition
        SELF:FieldType := fieldType
        SELF:Value := (USUAL)literalValue
        SELF:FieldOnRight := fieldOnRight
        SELF:NullableField := nullableField

    INTERNAL METHOD Matches(area AS Workarea) AS LOGIC
        VAR fieldValue := SqlValue.FromField(area:GetValue(SELF:FieldPosition))
        IF SELF:FieldOnRight
            RETURN SqlExpressionPlan.CompareValues(SELF:Value, fieldValue, XTokenType.EQ) == SqlTriState.True
        ENDIF
        RETURN SqlExpressionPlan.CompareValues(fieldValue, SELF:Value, XTokenType.EQ) == SqlTriState.True
END CLASS

INTERNAL STATIC CLASS SqlEqualityBitmap
    PRIVATE STATIC METHOD CanUseEqualityBitmap(rdd AS IRdd, area OUT Workarea) AS LOGIC
        area := rdd ASTYPE Workarea
        RETURN RuntimeState.Optimize .AND. SqlSourceStability.IsStableFieldSource(rdd, FALSE) .AND. ;
            !area:BoF .AND. (area:Exclusive .OR. (LOGIC)DbInfo(DBI_ISTEMPORARY)) .AND. ;
            SqlIndexHelper.SupportsBinaryKeyOptimization(rdd) .AND. SqlWorkarea.GetOrderIntDirect(rdd, DBOI_NUMBER) == 0

    INTERNAL STATIC METHOD TryBuildIndexedOrSeed(selectCtx AS FoxSelectContext, tableName AS STRING, ;
        aliases AS IDictionary<STRING,STRING>) AS RecordBitmap
        LOCAL expression := SqlExpressionContext.Unwrap(selectCtx:WhereClause) AS SqlExpressionContext
        IF !(expression IS SqlLogicExpressionContext VAR disjunction) .OR. disjunction:Op:Type != XTokenType.OR .OR. ;
           !(SqlExpressionContext.Unwrap(disjunction:Left) IS SqlCompareExpressionContext) .OR. ;
           SqlExpressionSafety.ContainsPotentiallyVolatileExpression(disjunction:Right)
            RETURN NULL
        ENDIF
        IF SqlQueryFacts.HasVolatileOutput(selectCtx)
            RETURN NULL
        ENDIF

        IF !SqlWorkAreaScope.TryEnter(tableName, OUT VAR scope, OUT VAR rdd)
            RETURN NULL
        ENDIF
        TRY
            IF !CanUseEqualityBitmap(rdd, OUT VAR area)
                RETURN NULL
            ENDIF
            VAR equalities := List<SqlFieldEquality>{}
            IF !CollectFieldEqualities(disjunction:Left, aliases, tableName, equalities)
                RETURN NULL
            ENDIF
            VAR matches := TryBuildFieldEqualityBitmap(tableName, area, equalities[0])
            IF matches != NULL .AND. matches:Length > 0 .AND. (INT64)matches:CountMatches() * 4 >= matches:Length
                RETURN matches
            ENDIF
            RETURN NULL
        CATCH ex AS Exception
            IF SqlErrors.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    INTERNAL STATIC METHOD TryBuildNegatedBitmap(selectCtx AS FoxSelectContext, tableName AS STRING, ;
        aliases AS IDictionary<STRING,STRING>, bitmap OUT RecordBitmap, isExact OUT LOGIC) AS LOGIC
        bitmap := NULL
        isExact := FALSE
        IF selectCtx:TopExpression != NULL .OR. !String.IsNullOrEmpty(selectCtx:TopCount)
            RETURN FALSE
        ENDIF
        LOCAL expression := SqlExpressionContext.Unwrap(selectCtx:WhereClause) AS SqlExpressionContext
        IF !(expression IS SqlPrefixExpressionContext VAR negation) .OR. SqlExpressionAnalysis.CanonicalOperator(negation:Op:Type) != XTokenType.NOT
            RETURN FALSE
        ENDIF

        IF !SqlWorkAreaScope.TryEnter(tableName, OUT VAR areaScope, OUT VAR rdd)
            RETURN FALSE
        ENDIF
        TRY
            IF !CanUseEqualityBitmap(rdd, OUT VAR area)
                RETURN FALSE
            ENDIF
            VAR equalities := List<SqlFieldEquality>{}
            IF area:RecCount == 0 .OR. ;
               !CollectFieldEqualities(negation:Expr, aliases, tableName, equalities)
                RETURN FALSE
            ENDIF

            VAR saved := SqlRecordPosition{area}
            LOCAL readFailure := NULL AS Exception
            TRY
                LOCAL innerBitmap := NULL AS RecordBitmap
                LOCAL hasNullableField := FALSE AS LOGIC
                VAR residual := List<SqlFieldEquality>{}
                FOREACH VAR equality IN equalities
                    hasNullableField := hasNullableField .OR. equality:NullableField
                    VAR matches := TryBuildFieldEqualityBitmap(tableName, area, equality)
                    IF matches == NULL
                        residual:Add(equality)
                    ELSEIF innerBitmap == NULL
                        innerBitmap := matches
                    ELSE
                        innerBitmap:And(matches)
                    ENDIF
                NEXT
                IF innerBitmap == NULL .OR. innerBitmap:IsAllMatch()
                    RETURN FALSE
                ENDIF
                LOCAL recNo := innerBitmap:NextMatch(1) AS LONG
                IF recNo == 0
                    RETURN FALSE
                ENDIF

                IF residual:Count > 0
                    DO WHILE recNo != 0
                        SqlWorkarea.GoToChecked(area, (DWORD)recNo)
                        IF area:EoF
                            RETURN FALSE
                        ENDIF
                        FOREACH VAR equality IN residual
                            IF !equality:Matches(area)
                                innerBitmap:SetMatchState(recNo, RecordBitmap.RecordMatchState.NoMatch)
                                EXIT
                            ENDIF
                        NEXT
                        recNo := innerBitmap:NextMatch(recNo + 1)
                    ENDDO
                    IF innerBitmap:NextMatch(1) == 0
                        RETURN FALSE
                    ENDIF
                ENDIF

                innerBitmap:Not()
                bitmap := innerBitmap
                // With nullable operands the complement also includes UNKNOWN rows.
                isExact := !hasNullableField
                RETURN TRUE
            CATCH failure AS Exception
                readFailure := failure
                THROW
            FINALLY
                VAR focus := SqlOrderScope{}
                focus:RestoreProbe(saved, readFailure)
            END TRY
        FINALLY
            areaScope:Restore()
        END TRY

    PRIVATE STATIC METHOD CollectFieldEqualities(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, tableName AS STRING, equalities AS List<SqlFieldEquality>) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLogicExpressionContext VAR conjunction .AND. conjunction:Op:Type == XTokenType.AND
            RETURN CollectFieldEqualities(conjunction:Left, tableAliases, tableName, equalities) .AND. ;
                   CollectFieldEqualities(conjunction:Right, tableAliases, tableName, equalities)
        ENDIF
        IF !(expression IS SqlCompareExpressionContext VAR comparison) .OR. comparison:Op:Type != XTokenType.EQ .OR. ;
           !QueryOptimizer.TryExtractSimpleComparison(comparison, tableAliases, OUT VAR info) .OR. ;
           info:Target == NULL .OR. !info:Target:IsSimpleField .OR. ;
           !String.Equals(info:TableName, tableName, StringComparison.OrdinalIgnoreCase) .OR. ;
           !SqlKeySemantics.TryGetFieldMetadata(tableName, info:FieldName, OUT VAR fieldType, OUT VAR fieldLength)
            RETURN FALSE
        ENDIF

        IF !SqlExpressionAnalysis.IsIndexLiteral(info:InvariantExpression)
            RETURN FALSE
        ENDIF
        VAR value := SqlIndexInvariant.TryEvaluateIndexInvariant(info:InvariantExpression)
        IF value == NULL
            RETURN FALSE
        ENDIF
        VAR rdd := RuntimeState.DataSession:CurrentWorkarea
        LOCAL fieldPosition := IIF(rdd != NULL, rdd:FieldIndex(info:FieldName), (INT)FieldPos(info:FieldName)) AS INT
        IF fieldPosition <= 0
            RETURN FALSE
        ENDIF
        VAR fieldInfo := rdd?:GetField(fieldPosition)
        LOCAL nullableField := fieldInfo != NULL .AND. fieldInfo:Flags:HasFlag(DBFFieldFlags.Nullable) AS LOGIC
        // Reuse QueryOptimizer's binary-CDX seek validation (with exact-length ANSI guard for C).
        IF fieldType == "C"
            IF !(value IS STRING VAR keyText) .OR. keyText:Length != fieldLength .OR. ;
               !RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) .OR. !SqlKeySemantics.IsMachineCollation()
                RETURN FALSE
            ENDIF
        ENDIF
        VAR seekStatus := QueryOptimizer.TryPrepareEqualitySeekForField(rdd, fieldPosition, value, 0, FALSE, OUT VAR normalizedValue)
        IF seekStatus != SqlSeekValueStatus.Valid
            RETURN FALSE
        ENDIF
        equalities:Add(SqlFieldEquality{info:FieldName, fieldPosition, fieldType, normalizedValue, info:FieldOnRight, nullableField})
        RETURN TRUE

    // Select a complete tag in the current work area, then restore navigation
    // and deletion visibility before the caller uses the bitmap.
    PRIVATE STATIC METHOD TryBuildFieldEqualityBitmap(tableName AS STRING, area AS Workarea, ;
        equality AS SqlFieldEquality) AS RecordBitmap
        VAR orderNumber := SqlIndexHelper.FindSimpleFieldOrder(tableName, equality:FieldName, TRUE)
        IF orderNumber <= 0
            RETURN NULL
        ENDIF
        IF equality:FieldType == "C" .AND. !SqlIndexHelper.IsMachineTagCollation(orderNumber)
            RETURN NULL
        ENDIF
        VAR saved := SqlRecordPosition{area}
        VAR focus := SqlOrderScope{}
        LOCAL readFailure := NULL AS Exception
        LOCAL savedDeleted := SetDeleted() AS LOGIC
        TRY
            SetDeleted(FALSE)
            IF !focus:TryActivate(area, orderNumber, TRUE)
                RETURN NULL
            ENDIF
            LOCAL recordCount := (LONG)area:RecCount AS LONG
            IF !SqlIndexHelper.HasCompleteKeyCoverage(orderNumber, recordCount)
                RETURN NULL
            ENDIF
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            LOCAL refine := NULL AS Func<LOGIC>
            IF equality:FieldType != "I"
                refine := { => equality:Matches(area) }
            ENDIF
            RETURN SqlIndexHelper.TryBuildEqualityBitmap((OBJECT)equality:Value, recordCount, refine)
        CATCH ex AS Exception
            IF SqlErrors.IsFatalOrStorageException(ex)
                readFailure := ex
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            SetDeleted(savedDeleted)
            focus:RestoreProbe(saved, readFailure)
        END TRY
END CLASS

END NAMESPACE
