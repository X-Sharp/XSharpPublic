//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine

    // The root SELECT is branch zero. Subsequent branches use the same order as UnionAll.
    PRIVATE STATIC METHOD UnionBranchAt(query AS FoxSelectContext, index AS INT) AS FoxSelectContext
        RETURN IIF(index == 0, query, query:UnionBranches[index - 1])

    PRIVATE STATIC METHOD ExecuteUnionSelect(selectCtx AS FoxSelectContext, subquery AS SqlSubqueryCursorExecution, ;
        outerScope := NULL AS SqlCorrelationScope, ;
        resolvedLongFieldNames := NULL AS List<STRING>) AS VOID
        VAR cursors := List<SqlOwnedCursor>{selectCtx:UnionBranches:Count + 1}
        LOCAL mergedStruct := NULL AS SqlFieldDefinition[]
        VAR resultAlias := SelectResultAlias(selectCtx)

        VAR original := SqlOwnedCursor{SqlWorkarea.TryGetRdd(resultAlias)}
        VAR result := SqlOwnedCursor{}
        LOCAL statementFailure := NULL AS Exception
        LOCAL failures := NULL AS List<Exception>
        VAR lastDistinct := selectCtx:UnionAll:LastIndexOf(FALSE) + 1
        LOCAL seen := NULL AS HashSet<USUAL[]>
        LOCAL equality := NULL AS SqlEqualityValueComparer
        VAR optimize := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
        // Finish reading all branches before closing an existing destination.
        VAR streamAll := original:Rdd == NULL .AND. selectCtx:OrderByClause:Count == 0 .AND. ;
            lastDistinct == 0 .AND. optimize
        // Preserve projected numbers and Varchar lengths in single-column subqueries.
        // Ordinary UNION cursors keep their normal RDD storage semantics.
        VAR capture := subquery != NULL .AND. subquery:Kind != SqlInMemorySubqueryKind.Exists .AND. ;
            RuntimeState.Dialect == XSharpDialect.FoxPro
        VAR rawBranches := IIF(capture .AND. streamAll, SqlScalarRows[]{selectCtx:UnionBranches:Count + 1}, NULL)
        VAR unionRows := IIF(streamAll, NULL, List<USUAL[]>{})
        // Streaming skips the row buffer but must still apply intermediate
        // conversions, e.g. N(6,0) UNION ALL B(0) UNION ALL N(6,2).
        VAR intermediate := IIF(streamAll .AND. selectCtx:UnionBranches:Count > 1, List<SqlFieldDefinition[]>{}, NULL)
        TRY
            FOR LOCAL branchIndex := 0 AS INT TO selectCtx:UnionBranches:Count
                VAR branchAlias := SqlTemporaryNames.NewAlias("UNION")

                // Branch 0's derived tables were already materialized by the
                // outer ExecuteSelect scope; branches 1..N materialize here.
                VAR branch := CopySelectBranch(UnionBranchAt(selectCtx, branchIndex), branchAlias, FALSE, branchIndex > 0)
                IF branchIndex == 0
                    branch:TargetDatabase := selectCtx:TargetDatabase
                ENDIF
                VAR output := IIF(capture, SqlSelectOutputPlan{} { UnionBranch := TRUE }, NULL)
                ExecuteSelect(branch, NULL, outerScope, IIF(branchIndex == 0, resolvedLongFieldNames, NULL), output, TRUE)
                VAR branchRdd := SqlWorkarea.GetRddRequired(branchAlias, "UNION branch cursor")
                cursors:Add(SqlOwnedCursor{branchRdd})
                SqlWorkarea.SelectAreaFast(branchRdd:Area)
                VAR branchStruct := SqlCursorSchema.Read(branchRdd)

                IF branchIndex == 0
                    mergedStruct := branchStruct
                ELSE
                    IF MergeUnionSchemas(mergedStruct, branchStruct, unionRows)
                        seen := NULL
                    ENDIF
                    IF !selectCtx:UnionAll[branchIndex - 1] .AND. !System.Array.TrueForAll(mergedStruct, { column => CanDeduplicateUnionField(column) })
                        THROW SqlErrors.Create(SqlErrorCode.InvalidLargeFieldOperation, "UNION cannot compare Memo, General or Blob fields")
                    ENDIF
                ENDIF
                IF streamAll
                    IF capture
                        rawBranches[branchIndex + 1] := output:RawValues
                    ENDIF
                    IF branchIndex > 0 .AND. branchIndex < selectCtx:UnionBranches:Count
                        intermediate:Add((SqlFieldDefinition[])mergedStruct:Clone())
                    ENDIF
                    LOOP
                ENDIF

                SqlWorkarea.GoTopChecked(branchRdd)
                DO WHILE !branchRdd:EoF
                    VAR values := USUAL[]{branchStruct:Length}
                    ReadNextUnionRow(branchRdd, values, mergedStruct, output?:RawValues)
                    unionRows:Add(values)
                ENDDO
                IF branchIndex > 0 .AND. !selectCtx:UnionAll[branchIndex - 1]
                    // A branch callback may have changed the collation since the previous UNION.
                    VAR current := SqlEqualityValueComparer.Instance
                    IF seen == NULL .OR. current != equality
                        equality := current
                        seen := HashSet<USUAL[]>{SqlEqualityKeyComparer{}}
                    ENDIF
                    DeduplicateUnionRows(unionRows, seen)
                    IF !optimize .OR. branchIndex == lastDistinct
                        seen := NULL
                    ENDIF
                ENDIF
            NEXT

            IF mergedStruct == NULL
                THROW Error{"UNION query did not produce a result schema"}
            ENDIF

            // Preserve existing work-area identity when replacing an open cursor.
            LOCAL existingResultArea := 0 AS DWORD
            CheckResultTarget(resultAlias, original)
            IF original:Rdd != NULL
                existingResultArea := original:Rdd:Area
                original:Close()
                SelectVacatedArea(existingResultArea)
            ENDIF

            VAR resultRdd := SqlCursor.CreateTemporaryCursor(mergedStruct, existingResultArea == 0, resultAlias)
            result := SqlOwnedCursor{resultRdd}
            SqlCursorSchema.ApplyFieldNames(resultRdd, mergedStruct)
            VAR plan := SqlSelectOutputPlan{}{FieldList := mergedStruct}
            IF capture
                plan:CaptureSubquery(subquery)
            ENDIF
            IF streamAll
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.StreamingUnionAll)
                VAR values := USUAL[]{mergedStruct:Length}
                FOR VAR branchIndex := 0 TO cursors:Count - 1
                    VAR source := cursors[branchIndex]:GetRddRequired()
                    VAR raw := IIF(capture, rawBranches[branchIndex + 1], NULL)
                    SqlWorkarea.GoTopChecked(source)
                    DO WHILE !source:EoF
                        ReadNextUnionRow(source, values, mergedStruct, raw, intermediate, branchIndex)
                        plan:AppendRow(resultRdd, values)
                    ENDDO
                NEXT
            ELSEIF selectCtx:OrderByClause:Count > 0
                WriteOrderedUnionRows(resultRdd, plan, unionRows, selectCtx:OrderByClause, resolvedLongFieldNames)
            ELSE
                FOREACH VAR row IN unionRows
                    plan:AppendRow(resultRdd, row)
                NEXT
            ENDIF

            SqlWorkarea.SelectAreaFast(resultRdd:Area)
            SqlWorkarea.GoTopChecked(resultRdd)
            SetSqlTally(plan:WrittenRowCount)
        CATCH failure AS Exception
            statementFailure := failure
            result:TryClose(REF failures)
            THROW
        FINALLY
            SqlTableFiles.CloseSources(cursors, REF failures)
            IF statementFailure == NULL .AND. failures != NULL
                // A failed branch close prevents publishing the result.
                result:TryClose(REF failures)
            ENDIF
            SqlCleanup.ThrowFailures(failures, statementFailure, TRUE)
        END TRY
        RETURN

    PRIVATE STATIC METHOD DeduplicateUnionRows(rows AS List<USUAL[]>, seen AS HashSet<USUAL[]>) AS VOID
        // The prefix already in seen is unique. Include any intervening UNION ALL rows now.
        VAR write := seen:Count
        FOR VAR i := write TO rows:Count - 1
            VAR row := rows[i]
            IF seen:Add(row)
                IF write != i
                    rows[write] := row
                ENDIF
                write++
            ENDIF
        NEXT
        rows:RemoveRange(write, rows:Count - write)
        RETURN

    // Blank padding is insignificant for ordering, but remains part of the value.
    PRIVATE STATIC METHOD UnionOrderKey(value AS USUAL, column AS SqlFieldDefinition) AS USUAL
        IF column:FieldType == DbFieldType.VarChar .AND. value:IsString
            RETURN ((STRING)value):TrimEnd(c' ')
        ENDIF
        RETURN value

    PRIVATE STATIC METHOD WriteOrderedUnionRows(resultRdd AS IRdd, plan AS SqlSelectOutputPlan, ;
        unionRows AS List<USUAL[]>, orderByClause AS IList<FoxOrderByItem>, ;
        longFieldNames := NULL AS List<STRING>) AS VOID
        LOCAL orderCount := orderByClause:Count AS INT
        LOCAL orderFieldIndices := INT[]{orderCount} AS INT[]
        FOR LOCAL orderIndex := 0 AS INT TO orderCount - 1
            VAR fieldIndex := ResolveUnionOrderField(orderByClause[orderIndex]:Expression, plan:FieldList, longFieldNames)
            orderFieldIndices[orderIndex + 1] := fieldIndex
        NEXT

        VAR orderedRows := List<INT>{unionRows:Count}
        FOR LOCAL rowIndex := 0 AS INT TO unionRows:Count - 1
            orderedRows:Add(rowIndex)
        NEXT
        orderedRows:Sort({ left, right =>
            VAR a := unionRows[left]
            VAR b := unionRows[right]
            FOR VAR i := 1 TO orderCount
                VAR field := orderFieldIndices[i]
                VAR column := plan:FieldList[field]
                VAR difference := SqlSelectResultRowComparer.CompareKeyValues(UnionOrderKey(a[field], column), UnionOrderKey(b[field], column))
                IF difference != 0
                    RETURN IIF(orderByClause[i - 1]:Descending, -difference, difference)
                ENDIF
            NEXT
            RETURN left:CompareTo(right)
        })
        FOREACH VAR orderedRow IN orderedRows
            plan:AppendRow(resultRdd, unionRows[orderedRow])
        NEXT
        RETURN

    PRIVATE STATIC METHOD ReadNextUnionRow(branchRdd AS IRdd, values AS USUAL[], schema AS SqlFieldDefinition[], ;
        raw AS SqlScalarRows, intermediate := NULL AS List<SqlFieldDefinition[]>, branchIndex := 0 AS INT) AS VOID
        FOR LOCAL fieldIndex := 1 AS INT TO values:Length
            VAR fieldValue := IIF(raw == NULL, SqlValue.FromField(branchRdd:GetValue(fieldIndex)), raw[(INT)branchRdd:RecNo - 1])
            IF IsNil(fieldValue) .OR. fieldValue:IsNull
                values[fieldIndex] := NULL
                LOOP
            ENDIF
            IF intermediate != NULL
                FOR VAR stepIndex := Math.Max(0, branchIndex - 1) TO intermediate:Count - 1
                    fieldValue := SqlSelectProjection.UnionValue(fieldValue, intermediate[stepIndex][fieldIndex])
                NEXT
            ENDIF
            values[fieldIndex] := SqlSelectProjection.UnionValue(fieldValue, schema[fieldIndex])
        NEXT
        SqlWorkarea.SkipChecked(branchRdd, 1)
        RETURN

    PRIVATE STATIC METHOD MergeUnionSchemas(mergedSchema AS SqlFieldDefinition[], nextSchema AS SqlFieldDefinition[], ;
        rows AS List<USUAL[]>) AS LOGIC
        LOCAL changed := FALSE AS LOGIC
        IF mergedSchema:Length != nextSchema:Length
            THROW SqlErrors.Create(SqlErrorCode.IncompatibleUnion, "UNION branches must return the same number of columns")
        ENDIF
        FOR LOCAL fieldIndex := 1 AS DWORD TO mergedSchema:Length
            LOCAL firstField := mergedSchema[fieldIndex] AS SqlFieldDefinition
            LOCAL nextField := nextSchema[fieldIndex] AS SqlFieldDefinition
            IF !TryUnionField(firstField, nextField, OUT VAR mergedField)
                LOCAL firstType := firstField:TypeCode AS STRING
                LOCAL nextType := nextField:TypeCode AS STRING
                THROW SqlErrors.Create(SqlErrorCode.IncompatibleUnion, ;
                    "UNION column " + fieldIndex:ToString() + " has incompatible types " + firstType + " and " + nextType)
            ENDIF
            IF rows != NULL .AND. (firstField:FieldType != mergedField:FieldType .OR. firstField:Width != mergedField:Width .OR. ;
               firstField:Decimals != mergedField:Decimals)
                // Discard the old hash keys whenever an earlier row is converted.
                changed := TRUE
                FOREACH VAR row IN rows
                    row[fieldIndex] := SqlSelectProjection.UnionValue(row[fieldIndex], mergedField)
                NEXT
            ENDIF
            mergedSchema[fieldIndex] := SqlFieldDefinition{firstField:Name, mergedField:Descriptor, ;
                mergedField:Width, mergedField:Decimals, firstField:Alias, (LONG)mergedField:Flags}
        NEXT
        RETURN changed

    PRIVATE STATIC METHOD ResolveUnionOrderField(expression AS SqlExpressionContext, schema AS SqlFieldDefinition[], ;
        longFieldNames := NULL AS List<STRING>) AS INT
        IF SqlExpressionAnalysis.TryOrdinal(expression, OUT VAR ordinal)
            IF ordinal >= 1 .AND. ordinal <= schema:Length
                RETURN ordinal
            ENDIF
            THROW SqlErrors.Create(SqlErrorCode.InvalidOrderByClause, "UNION ORDER BY ordinal is outside the result column range")
        ENDIF
        IF !(SqlExpressionContext.Unwrap(expression) IS SqlNameExpressionContext VAR nameExpression) .OR. ;
            !String.IsNullOrEmpty(nameExpression:Table)
            THROW SqlErrors.Create(SqlErrorCode.InvalidOrderByClause, ;
                "UNION ORDER BY must refer to a result column or ordinal: " + expression:ToString())
        ENDIF
        VAR requestedName := nameExpression:Name
        FOR LOCAL fieldIndex := 1 AS INT TO (INT)schema:Length
            LOCAL field := schema[fieldIndex] AS SqlFieldDefinition
            IF String.Equals(field:Name, requestedName, StringComparison.OrdinalIgnoreCase) .OR. ;
               (String.Equals(field:Alias, requestedName, StringComparison.OrdinalIgnoreCase)) .OR. ;
               (longFieldNames != NULL .AND. fieldIndex <= longFieldNames:Count .AND. ;
                String.Equals(longFieldNames[fieldIndex - 1], requestedName, StringComparison.OrdinalIgnoreCase))
                RETURN fieldIndex
            ENDIF
        NEXT
        THROW MissingColumn(requestedName)

END CLASS

END NAMESPACE
