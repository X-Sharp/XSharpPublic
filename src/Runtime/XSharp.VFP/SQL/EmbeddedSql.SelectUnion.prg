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

BEGIN NAMESPACE XSharp.VFP

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD ExecuteUnionSelect(selectCtx AS FoxSelectContext, ;
        outerScope := NULL AS SqlCorrelationScope, ;
        resolvedLongFieldNames := NULL AS List<STRING>) AS VOID
        LOCAL branchContexts := List<FoxSelectContext>{selectCtx:UnionBranches:Count + 1} AS List<FoxSelectContext>
        branchContexts:Add(selectCtx)
        branchContexts:AddRange(selectCtx:UnionBranches)

        LOCAL branchAliases := List<STRING>{branchContexts:Count} AS List<STRING>
        LOCAL branchPaths := List<STRING>{branchContexts:Count} AS List<STRING>
        LOCAL unionRows := NULL AS List<USUAL[]>
        LOCAL mergedStruct := NULL AS ARRAY
        LOCAL resultAlias := "QUERYRESULT" AS STRING
        IF !String.IsNullOrEmpty(AllTrim(selectCtx:TargetCursor))
            resultAlias := AllTrim(selectCtx:TargetCursor)
        ENDIF

        TRY
            FOR LOCAL branchIndex := 0 AS INT TO branchContexts:Count - 1
                VAR branchAlias := SqlTemporaryNames.NewAlias("UNION")
                branchAliases:Add(branchAlias)
                branchPaths:Add("")

                // Branch 0's derived tables were already materialized by the
                // outer ExecuteSelect scope; branches 1..N materialize here.
                VAR branch := CopySelectBranch(branchContexts[branchIndex], branchAlias, FALSE, branchIndex > 0)
                IF branchIndex == 0
                    branch:TargetDatabase := selectCtx:TargetDatabase
                ENDIF
                ExecuteSelect(branch, NULL, FALSE, outerScope, IIF(branchIndex == 0, resolvedLongFieldNames, NULL))
                VAR branchRdd := SqlWorkarea.GetRddRequired(branchAlias, "UNION branch cursor")
                branchPaths[branchIndex] := (STRING)branchRdd:Info(DBI_FULLPATH, NULL)
                SqlWorkarea.SelectAreaFast(branchRdd:Area)
                VAR branchStruct := DbStruct()

                IF branchIndex == 0
                    mergedStruct := CloneUnionSchema(branchStruct)
                    unionRows := ReadUnionRows(branchRdd, mergedStruct)
                ELSE
                    MergeUnionSchemas(mergedStruct, branchStruct)
                    VAR branchRows := ReadUnionRows(branchRdd, branchStruct)
                    IF selectCtx:UnionAll[branchIndex - 1]
                        unionRows:AddRange(branchRows)
                    ELSE
                        unionRows := DeduplicateUnionRows(unionRows, branchRows)
                    ENDIF
                ENDIF
            NEXT

            IF mergedStruct == NULL .OR. unionRows == NULL
                THROW Error{"UNION query did not produce a result schema"}
            ENDIF

            // Preserve existing work-area identity when replacing an open cursor.
            LOCAL existingResultArea := 0 AS DWORD
            VAR existingRdd := SqlWorkarea.TryGetRdd(resultAlias)
            IF existingRdd != NULL
                existingResultArea := existingRdd:Area
                RuntimeState.Workareas:CloseArea(existingResultArea)
                SqlWorkarea.SelectAreaFast(existingResultArea)
            ENDIF

            LOCAL tempPath := SqlTemporaryNames.NewTemporaryPath("", ".dbf") AS STRING
            TRY
                IF !DbCreate(tempPath, mergedStruct, "DBFVFP", existingResultArea == 0, resultAlias)
                    THROW Error{"Could not create UNION result table: " + resultAlias}
                ENDIF

                VAR resultRdd := SqlWorkarea.GetRddRequired(resultAlias, "UNION result cursor")
                VAR columnTypes := BuildColumnFieldTypes(mergedStruct)
                IF selectCtx:OrderByClause:Count > 0
                    WriteOrderedUnionRows(resultRdd, mergedStruct, columnTypes, unionRows, selectCtx:OrderByClause, resolvedLongFieldNames)
                ELSE
                    FOREACH VAR row IN unionRows
                        AppendSelectResult(resultRdd, columnTypes, row)
                    NEXT
                ENDIF

                SqlWorkarea.SelectAreaFast(resultRdd:Area)
                resultRdd:GoTop()
                SetSqlTally(unionRows:Count)
            CATCH
                SqlTableFiles.CloseAndDeleteCursor(resultAlias, tempPath)
                THROW
            END TRY
        FINALLY
            FOR LOCAL i := branchAliases:Count - 1 AS INT DOWNTO 0
                SqlTableFiles.CloseAndDeleteCursor(branchAliases[i], branchPaths[i])
            NEXT
        END TRY
        RETURN

    PRIVATE STATIC METHOD DeduplicateUnionRows(existingRows AS List<USUAL[]>, ;
        branchRows AS List<USUAL[]>) AS List<USUAL[]>
        VAR seen := HashSet<USUAL[]>{SqlEqualityKeyComparer{}}
        VAR uniqueRows := List<USUAL[]>{existingRows:Count + branchRows:Count}
        FOREACH VAR row IN existingRows
            IF seen:Add(row)
                uniqueRows:Add(row)
            ENDIF
        NEXT
        FOREACH VAR row IN branchRows
            IF seen:Add(row)
                uniqueRows:Add(row)
            ENDIF
        NEXT
        RETURN uniqueRows

    PRIVATE STATIC METHOD WriteOrderedUnionRows(resultRdd AS IRdd, firstStruct AS ARRAY, ;
        columnTypes AS STRING[], unionRows AS List<USUAL[]>, orderByClause AS IList<FoxOrderByItem>, ;
        longFieldNames := NULL AS List<STRING>) AS VOID
        LOCAL orderCount := orderByClause:Count AS INT
        LOCAL orderFieldIndices := INT[]{orderCount} AS INT[]
        FOR LOCAL orderIndex := 0 AS INT TO orderCount - 1
            orderFieldIndices[orderIndex + 1] := ResolveUnionOrderField(orderByClause[orderIndex]:Expression, firstStruct, longFieldNames)
        NEXT

        VAR orderedRows := List<SqlSelectResultRow>{unionRows:Count}
        FOR LOCAL rowIndex := 0 AS INT TO unionRows:Count - 1
            VAR row := unionRows[rowIndex]
            LOCAL sortValues := USUAL[]{orderCount} AS USUAL[]
            FOR LOCAL orderIndex := 1 AS INT TO orderCount
                sortValues[orderIndex] := row[orderFieldIndices[orderIndex]]
            NEXT
            orderedRows:Add(SqlSelectResultRow{row, sortValues, rowIndex})
        NEXT
        orderedRows:Sort(SqlSelectResultRowComparer{orderByClause})
        FOREACH VAR orderedRow IN orderedRows
            AppendSelectResult(resultRdd, columnTypes, orderedRow:Values)
        NEXT
        RETURN

    PRIVATE STATIC METHOD ReadUnionRows(branchRdd AS IRdd, schema AS ARRAY) AS List<USUAL[]>
        LOCAL rows := List<USUAL[]>{} AS List<USUAL[]>
        LOCAL fieldCount := (INT)ALen(schema) AS INT
        branchRdd:GoTop()
        DO WHILE !branchRdd:EoF
            LOCAL values := USUAL[]{fieldCount} AS USUAL[]
            FOR LOCAL fieldIndex := 1 AS INT TO fieldCount
                VAR fieldValue := USUAL{branchRdd:GetValue(fieldIndex)}
                IF IsNull(fieldValue)
                    values[fieldIndex] := NULL
                ELSE
                    values[fieldIndex] := fieldValue
                ENDIF
            NEXT
            rows:Add(values)
            branchRdd:Skip(1)
        ENDDO
        RETURN rows

    PRIVATE STATIC METHOD CloneUnionSchema(sourceSchema AS ARRAY) AS ARRAY
        LOCAL cloned := {} AS ARRAY
        FOR LOCAL i := 1 AS DWORD TO sourceSchema:Length
            LOCAL field := (ARRAY)sourceSchema[i] AS ARRAY
            LOCAL flags := IIF(field:Length >= 6, (LONG)field[6], 0) AS LONG
            LOCAL caption := IIF(field:Length >= 5, field[5], field[1]) AS USUAL
            AAdd(cloned, {field[1], field[2], field[3], field[4], caption, flags})
        NEXT
        RETURN cloned

    PRIVATE STATIC METHOD MergeUnionSchemas(mergedSchema AS ARRAY, nextSchema AS ARRAY) AS VOID
        IF mergedSchema:Length != nextSchema:Length
            THROW Error{"UNION branches must return the same number of columns"}
        ENDIF
        FOR LOCAL fieldIndex := 1 AS DWORD TO mergedSchema:Length
            LOCAL firstField := (ARRAY)mergedSchema[fieldIndex] AS ARRAY
            LOCAL nextField := (ARRAY)nextSchema[fieldIndex] AS ARRAY
            IF !TryWidenFieldDefinitions(firstField, nextField, OUT VAR mergedField)
                LOCAL firstType := ((STRING)firstField[2]):ToUpperInvariant() AS STRING
                LOCAL nextType := ((STRING)nextField[2]):ToUpperInvariant() AS STRING
                THROW Error{"UNION column " + fieldIndex:ToString() + " has incompatible types " + firstType + " and " + nextType}
            ENDIF
            firstField[2] := mergedField[2]
            firstField[3] := mergedField[3]
            firstField[4] := mergedField[4]
            firstField[6] := mergedField[6]
        NEXT
        RETURN

    PRIVATE STATIC METHOD ResolveUnionOrderField(expression AS SqlExpressionContext, schema AS ARRAY, ;
        longFieldNames := NULL AS List<STRING>) AS INT
        LOCAL requestedName := AllTrim(expression:ToString()) AS STRING
        IF Int32.TryParse(requestedName, OUT VAR ordinal)
            IF ordinal >= 1 .AND. ordinal <= ALen(schema)
                RETURN ordinal
            ENDIF
            THROW Error{"UNION ORDER BY ordinal is outside the result column range"}
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpression
            requestedName := nameExpression:Name
        ENDIF
        FOR LOCAL fieldIndex := 1 AS INT TO (INT)schema:Length
            LOCAL field := (ARRAY)schema[fieldIndex] AS ARRAY
            IF String.Equals((STRING)field[1], requestedName, StringComparison.OrdinalIgnoreCase) .OR. ;
               (field:Length >= 5 .AND. field[5] IS STRING VAR fieldAlias .AND. ;
                String.Equals(fieldAlias, requestedName, StringComparison.OrdinalIgnoreCase)) .OR. ;
               (longFieldNames != NULL .AND. fieldIndex <= longFieldNames:Count .AND. ;
                String.Equals(longFieldNames[fieldIndex - 1], requestedName, StringComparison.OrdinalIgnoreCase))
                RETURN fieldIndex
            ENDIF
        NEXT
        THROW Error{"UNION ORDER BY must refer to a result column or ordinal: " + requestedName}

END CLASS

END NAMESPACE
