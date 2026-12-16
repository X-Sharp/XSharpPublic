//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Text
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    INTERNAL STATIC METHOD SelectVacatedArea(area AS DWORD) AS VOID
        IF RuntimeState.Workareas:GetRDD(area) != NULL
            THROW Error{"SELECT destination work area was reused"}
        ENDIF
        SqlWorkarea.SelectAreaFast(area)
        RETURN

    PRIVATE STATIC METHOD CheckResultTarget(aliasName AS STRING, expected AS IRdd) AS VOID
        IF !Object.ReferenceEquals(expected, SqlWorkarea.TryGetRdd(aliasName))
            THROW Error{"SELECT destination changed during execution: " + aliasName}
        ENDIF
        RETURN

    PRIVATE STATIC METHOD CreateSelectOutputCursor(outputPlan AS SqlSelectOutputPlan) AS VOID
        IF outputPlan:CursorCreated
            RETURN
        ENDIF
        // VFP replaces an INTO CURSOR target in its existing work area. Keep
        // that area number so the new result has the same observable identity.
        // When the target cursor is also a FROM source (SELECT ... FROM c INTO CURSOR c),
        // stage into a temporary alias and swap only after reading completes.
        VAR existingRdd := outputPlan:OriginalTarget
        CheckResultTarget(outputPlan:ResultTable, existingRdd)
        IF existingRdd != NULL
            outputPlan:ExistingResultArea := existingRdd:Area
            IF !outputPlan:SelfReplacing
                SqlTableFiles.CloseOwned(existingRdd)
                SelectVacatedArea(outputPlan:ExistingResultArea)
            ENDIF
        ENDIF

        LOCAL openInNewArea := outputPlan:SelfReplacing .OR. outputPlan:ExistingResultArea == 0 AS LOGIC
        outputPlan:WriteRdd := SqlDatabaseAdapter.CreateTemporaryCursor(outputPlan:FieldList, openInNewArea, ;
            outputPlan:WriteAlias, OUT VAR tempPath)
        outputPlan:TempPath := tempPath
        outputPlan:CursorCreated := TRUE
        outputPlan:ColumnFieldTypes := BuildColumnFieldTypes(outputPlan:FieldList)
        RETURN

    PRIVATE STATIC METHOD TryResolveDynamicProjectionValues(outputPlan AS SqlSelectOutputPlan, ;
        rowValues AS USUAL[]) AS LOGIC
        IF outputPlan:UnresolvedDynamicCount <= 0
            RETURN TRUE
        ENDIF
        VAR projections := outputPlan:Projections
        FOR LOCAL i := 0 AS INT TO projections:Count - 1
            VAR projection := projections[i]
            IF !projection:NeedsDynamicType
                LOOP
            ENDIF
            VAR inferred := InferFieldDefinitionFromRuntimeValue(rowValues[i + 1])
            IF inferred == NULL
                LOOP
            ENDIF
            projection:FieldDefinition := inferred
            projection:NeedsDynamicType := FALSE
            outputPlan:FieldList[i + 1] := BuildProjectionOutputField(projection, inferred, projection:IsNullable)
            outputPlan:UnresolvedDynamicCount--
        NEXT
        RETURN outputPlan:UnresolvedDynamicCount <= 0

    PRIVATE STATIC METHOD FlushPendingDynamicRows(outputPlan AS SqlSelectOutputPlan) AS VOID
        IF !outputPlan:CursorCreated
            CreateSelectOutputCursor(outputPlan)
        ENDIF
        IF outputPlan:PendingDynamicRows != NULL .AND. outputPlan:PendingDynamicRows:Count > 0
            FOREACH VAR pendingRow IN outputPlan:PendingDynamicRows
                AppendSelectResult(outputPlan:WriteRdd, outputPlan:ColumnFieldTypes, pendingRow)
                outputPlan:WrittenRowCount++
            NEXT
            outputPlan:PendingDynamicRows:Clear()
        ENDIF
        RETURN

    PRIVATE STATIC METHOD EmitStreamingSelectRow(outputPlan AS SqlSelectOutputPlan, ;
        rowValues AS USUAL[], restoreArea AS DWORD, ;
        writeRdd REF IRdd, columnFieldTypes REF STRING[]) AS VOID
        IF writeRdd != NULL
            AppendSelectResult(writeRdd, columnFieldTypes, rowValues)
            outputPlan:WrittenRowCount++
            RETURN
        ENDIF
        IF TryResolveDynamicProjectionValues(outputPlan, rowValues)
            FlushPendingDynamicRows(outputPlan)
            writeRdd := outputPlan:WriteRdd
            columnFieldTypes := outputPlan:ColumnFieldTypes
            AppendSelectResult(writeRdd, columnFieldTypes, rowValues)
            outputPlan:WrittenRowCount++
            IF restoreArea > 0
                SqlWorkarea.SelectAreaFast(restoreArea)
            ENDIF
        ELSE
            outputPlan:PendingDynamicRows:Add(rowValues)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD PrepareSelectOutputPlan(selectCtx AS FoxSelectContext, resultTable AS STRING, ;
        writeAlias AS STRING, selfReplacing AS LOGIC, ;
        fieldList AS SqlFieldDefinition[], projections AS List<SqlSelectProjection>, aggregateMode AS LOGIC, ;
        expressionContext AS SqlExpressionEvaluationContext, ;
        orderNeedsRefresh := NULL AS LOGIC[]) AS SqlSelectOutputPlan
        VAR plan := SqlSelectOutputPlan{}
        plan:ResultTable := resultTable
        plan:WriteAlias := writeAlias
        plan:SelfReplacing := selfReplacing
        plan:FieldList := fieldList
        plan:Projections := projections
        LOCAL dynamicCount := 0 AS INT
        FOREACH VAR projection IN projections
            IF projection:NeedsDynamicType
                dynamicCount++
            ENDIF
        NEXT
        plan:UnresolvedDynamicCount := dynamicCount
        plan:HasDynamicProjections := dynamicCount > 0
        IF plan:HasDynamicProjections
            plan:PendingDynamicRows := List<USUAL[]>{}
        ENDIF
        plan:IsDistinct := selectCtx:IsDistinct
        IF plan:IsDistinct
            plan:DistinctValues := HashSet<USUAL[]>{SqlEqualityKeyComparer{}}
        ENDIF

        EvaluateTopSpecification(selectCtx, expressionContext, OUT plan:MaxRecords, OUT plan:TopPercent, OUT plan:TopPercentValue)

        plan:HasOrderBy := selectCtx:OrderByClause:Count > 0
        plan:OrderCodeBlocks := List<SqlExpressionPlan>{}
        plan:OrderNeedsSubqueryRefresh := orderNeedsRefresh
        plan:OrderProjectionIndices := INT[]{selectCtx:OrderByClause:Count}
        plan:OrderedRows := List<SqlSelectResultRow>{}
        IF SqlOptimizationsEnabled() .AND. plan:HasOrderBy .AND. plan:MaxRecords > 0 .AND. ;
                !plan:TopPercent .AND. !plan:HasDynamicProjections .AND. !(aggregateMode .AND. plan:IsDistinct)
            plan:TopRows := SqlTopRows{plan, selectCtx:OrderByClause}
        ENDIF
        IF plan:HasOrderBy .AND. !aggregateMode
            FOR LOCAL orderIndex := 0 AS INT TO selectCtx:OrderByClause:Count - 1
                VAR orderItem := selectCtx:OrderByClause[orderIndex]
                VAR projIdx := ResolveOrderByProjectionIndex(orderItem:Expression, projections)
                plan:OrderProjectionIndices[orderIndex + 1] := projIdx
                IF projIdx > 0
                    plan:OrderCodeBlocks:Add(NULL)
                ELSE
                    plan:OrderCodeBlocks:Add(SqlExpressionExecutor.CompileValue( ;
                        orderItem:Expression, expressionContext))
                ENDIF
            NEXT
        ENDIF
        RETURN plan

    PRIVATE STATIC METHOD FinalizeSelectExecution(state AS SqlSelectExecutionState) AS VOID
        VAR outputPlan := state:OutputPlan
        outputPlan:TopRows?:Finish()
        IF outputPlan:HasOrderBy .OR. outputPlan:TopPercent
            IF !outputPlan:CursorCreated
                FOREACH VAR row IN outputPlan:OrderedRows
                    IF TryResolveDynamicProjectionValues(outputPlan, row:Values)
                        EXIT
                    ENDIF
                NEXT
                CreateSelectOutputCursor(outputPlan)
            ENDIF
            IF outputPlan:HasOrderBy
                outputPlan:OrderedRows:Sort(SqlSelectResultRowComparer{state:SelectContext:OrderByClause})
            ENDIF
            LOCAL totalRows := outputPlan:OrderedRows:Count AS LONG
            LOCAL rowsToWrite := totalRows AS LONG
            IF outputPlan:TopPercent
                rowsToWrite := (LONG)Math.Ceiling(totalRows * outputPlan:TopPercentValue / 100.0)
                rowsToWrite := Math.Min(totalRows, Math.Max(0, rowsToWrite))
            ELSEIF outputPlan:MaxRecords > 0
                rowsToWrite := Math.Min(totalRows, outputPlan:MaxRecords)
            ENDIF
            // VFP 9 TOP with ORDER BY includes all rows tying with the Nth sort key.
            IF outputPlan:HasOrderBy .AND. (outputPlan:MaxRecords > 0 .OR. outputPlan:TopPercent) .AND. ;
               rowsToWrite > 0 .AND. rowsToWrite < totalRows
                VAR boundaryRow := outputPlan:OrderedRows[(INT)rowsToWrite - 1]
                DO WHILE rowsToWrite < totalRows .AND. ;
                         SqlSelectResultRowComparer.AreSortKeysEqual(boundaryRow, outputPlan:OrderedRows[(INT)rowsToWrite])
                    rowsToWrite++
                ENDDO
            ENDIF
            FOR LOCAL rowIndex := 0 AS LONG UPTO rowsToWrite - 1
                AppendSelectResult(outputPlan:WriteRdd, outputPlan:ColumnFieldTypes, outputPlan:OrderedRows[(INT)rowIndex]:Values)
                outputPlan:WrittenRowCount++
            NEXT
        ELSEIF !outputPlan:CursorCreated
            FlushPendingDynamicRows(outputPlan)
        ENDIF

        IF outputPlan:SelfReplacing
            // The source set can own and close the original during disposal.
            CheckResultTarget(outputPlan:ResultTable, outputPlan:OriginalTarget)
        ENDIF
        state:SourceSet:CloseNewlyOpenedSources()
        state:SourceWorkAreaScope?:Dispose()

        VAR resultRdd := outputPlan:WriteRdd
        CheckResultTarget(outputPlan:WriteAlias, resultRdd)
        IF outputPlan:SelfReplacing
            // Clear delete-on-close before closing the staging alias so TempPath survives reopen.
            resultRdd:Info(DBI_ISTEMPORARY, FALSE)
            SqlTableFiles.CloseOwned(resultRdd)
            SqlTableFiles.CloseOwned(outputPlan:OriginalTarget)
            IF outputPlan:ExistingResultArea > 0
                SelectVacatedArea(outputPlan:ExistingResultArea)
            ENDIF
            IF !DbUseArea(outputPlan:ExistingResultArea == 0, SqlDatabaseAdapter.VfpDriver, outputPlan:TempPath, ;
                          outputPlan:ResultTable, FALSE, FALSE)
                SqlTableFiles.DeleteTableFiles(outputPlan:TempPath)
                THROW Error{"Could not reopen self-replaced SELECT cursor: " + outputPlan:ResultTable}
            ENDIF
            outputPlan:WriteAlias := outputPlan:ResultTable
            resultRdd := SqlWorkarea.GetRddRequired(outputPlan:ResultTable, "SELECT result cursor")
            resultRdd:Info(DBI_ISTEMPORARY, TRUE)
        ENDIF

        // Set the result table as the current work area, positioned at record 1.
        ApplyCursorFieldNames(resultRdd, outputPlan:FieldList)
        SqlWorkarea.SelectAreaFast(resultRdd:Area)
        SqlWorkarea.GoTopChecked(resultRdd)
        SetSqlTally(outputPlan:WrittenRowCount)
        RETURN

    INTERNAL STATIC METHOD BuildColumnFieldTypes(fieldList AS SqlFieldDefinition[]) AS STRING[]
        LOCAL count := fieldList:Length AS INT
        VAR types := STRING[]{count}
        FOR LOCAL i := 1 AS INT TO count
            types[i] := fieldList[i]:TypeCode
        NEXT
        RETURN types

    INTERNAL STATIC METHOD AppendSelectResult(resultRdd AS IRdd, columnFieldTypes AS STRING[], sourceValues AS USUAL[]) AS VOID
        SqlWorkarea.AppendChecked(resultRdd, TRUE)
        FOR LOCAL i := 1 AS INT TO sourceValues:Length
            // Explicitly set the null bit; append defaults vary by field type and RDD.
            VAR val := sourceValues[i]
            IF IsNil(val) .OR. val:IsNull
                SqlWorkarea.PutValueChecked(resultRdd, i, NULL)
            ELSEIF columnFieldTypes[i] == "C" .OR. columnFieldTypes[i] == "V" .OR. columnFieldTypes[i] == "M"
                SqlWorkarea.PutValueChecked(resultRdd, i, val:ToString())
            ELSEIF columnFieldTypes[i] == "Y" .AND. UsualType(val) != __UsualType.Currency .AND. val:IsNumeric
                SqlWorkarea.PutValueChecked(resultRdd, i, (CURRENCY)System.Convert.ToDecimal(val:Value, ;
                    System.Globalization.CultureInfo.InvariantCulture))
            ELSEIF columnFieldTypes[i] == "T" .AND. UsualType(val) == __UsualType.Date
                VAR d := (DATE)val
                SqlWorkarea.PutValueChecked(resultRdd, i, IIF(d:IsEmpty, System.DateTime.MinValue, (System.DateTime)d))
            ELSEIF columnFieldTypes[i] == "N" .AND. UsualType(val) == __UsualType.String .AND. ;
                   Double.TryParse(val:ToString():Trim(), System.Globalization.NumberStyles.Float, ;
                       System.Globalization.CultureInfo.InvariantCulture, OUT VAR numericValue)
                SqlWorkarea.PutValueChecked(resultRdd, i, numericValue)
            ELSE
                SqlWorkarea.PutValueChecked(resultRdd, i, (OBJECT)val)
            ENDIF
        NEXT
        RETURN

    STATIC METHOD AppendSelectResult(resultTable AS STRING, fieldList AS ARRAY, sourceValues AS USUAL[]) AS VOID
        VAR resultRdd := SqlWorkarea.GetRddRequired(resultTable, "SELECT result cursor")
        AppendSelectResult(resultRdd, BuildColumnFieldTypes(ReadLegacySchema(fieldList)), sourceValues)
        RETURN

END CLASS

END NAMESPACE
