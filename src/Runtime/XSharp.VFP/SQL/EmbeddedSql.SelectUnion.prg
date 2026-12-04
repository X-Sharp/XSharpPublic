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

    PRIVATE STATIC METHOD ExecuteUnionSelect(selectCtx AS FoxSelectContext) AS VOID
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
                ExecuteSelect(branch)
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
                    WriteOrderedUnionRows(resultRdd, mergedStruct, columnTypes, unionRows, selectCtx:OrderByClause)
                ELSE
                    FOREACH VAR row IN unionRows
                        AppendSelectResult(resultRdd, columnTypes, row)
                    NEXT
                ENDIF

                SqlWorkarea.SelectAreaFast(resultRdd:Area)
                resultRdd:GoTop()
                RuntimeState.Tally := unionRows:Count
                _TALLY := unionRows:Count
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
        columnTypes AS STRING[], unionRows AS List<USUAL[]>, orderByClause AS IList<FoxOrderByItem>) AS VOID
        LOCAL orderCount := orderByClause:Count AS INT
        LOCAL orderFieldIndices := INT[]{orderCount} AS INT[]
        FOR LOCAL orderIndex := 0 AS INT TO orderCount - 1
            orderFieldIndices[orderIndex + 1] := ResolveUnionOrderField(orderByClause[orderIndex]:Expression, firstStruct)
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
            LOCAL firstType := ((STRING)firstField[2]):ToUpperInvariant() AS STRING
            LOCAL nextType := ((STRING)nextField[2]):ToUpperInvariant() AS STRING
            LOCAL firstCode := firstType:Substring(0, 1) AS STRING
            LOCAL nextCode := nextType:Substring(0, 1) AS STRING

            LOCAL firstFlags := IIF(firstField:Length >= 6, (LONG)firstField[6], 0) AS LONG
            LOCAL nextFlags := IIF(nextField:Length >= 6, (LONG)nextField[6], 0) AS LONG
            LOCAL mergedFlags := firstFlags | (nextFlags & (LONG)DBFFieldFlags.Nullable) AS LONG
            firstField[6] := mergedFlags

            LOCAL firstNumeric := "NIYFB":Contains(firstCode) AS LOGIC
            LOCAL nextNumeric := "NIYFB":Contains(nextCode) AS LOGIC
            LOCAL firstText := firstCode == "C" .OR. firstCode == "V" .OR. firstCode == "M" AS LOGIC
            LOCAL nextText := nextCode == "C" .OR. nextCode == "V" .OR. nextCode == "M" AS LOGIC

            IF firstText .AND. nextText
                IF firstCode == "M" .OR. nextCode == "M"
                    firstField[2] := "M"
                    firstField[3] := 4
                    firstField[4] := 0
                ELSE
                    LOCAL maxWidth := Math.Max((INT)firstField[3], (INT)nextField[3]) AS INT
                    IF maxWidth > 254
                        firstField[2] := "M"
                        firstField[3] := 4
                        firstField[4] := 0
                    ELSE
                        firstField[2] := IIF(firstCode == "V" .OR. nextCode == "V", "V", "C")
                        firstField[3] := maxWidth
                        firstField[4] := 0
                    ENDIF
                ENDIF
                LOOP
            ENDIF

            IF firstNumeric .AND. nextNumeric
                IF firstCode == nextCode .AND. firstCode == "I"
                    LOOP
                ENDIF
                IF firstCode == "Y" .AND. nextCode == "Y"
                    LOOP
                ENDIF
                LOCAL w1 := IIF(firstCode == "I", 11, IIF(firstCode == "Y", 16, (INT)firstField[3])) AS INT
                LOCAL d1 := IIF(firstCode == "I", 0, IIF(firstCode == "Y", 4, (INT)firstField[4])) AS INT
                LOCAL w2 := IIF(nextCode == "I", 11, IIF(nextCode == "Y", 16, (INT)nextField[3])) AS INT
                LOCAL d2 := IIF(nextCode == "I", 0, IIF(nextCode == "Y", 4, (INT)nextField[4])) AS INT
                LOCAL int1 := w1 - IIF(d1 > 0, d1 + 1, 0) AS INT
                LOCAL int2 := w2 - IIF(d2 > 0, d2 + 1, 0) AS INT
                LOCAL mergedDec := Math.Max(d1, d2) AS INT
                LOCAL mergedInt := Math.Max(int1, int2) AS INT
                LOCAL mergedWidth := Math.Min(20, mergedInt + IIF(mergedDec > 0, mergedDec + 1, 0)) AS INT
                firstField[2] := "N"
                firstField[3] := Math.Max(mergedWidth, mergedDec + IIF(mergedDec > 0, 2, 1))
                firstField[4] := mergedDec
                LOOP
            ENDIF

            IF firstCode != nextCode
                THROW Error{"UNION column " + fieldIndex:ToString() + " has incompatible types " + firstType + " and " + nextType}
            ENDIF
        NEXT
        RETURN

    PRIVATE STATIC METHOD ResolveUnionOrderField(expression AS SqlExpressionContext, schema AS ARRAY) AS INT
        LOCAL requestedName := AllTrim(expression:ToString()) AS STRING
        LOCAL ordinal AS INT
        IF Int32.TryParse(requestedName, OUT ordinal)
            IF ordinal >= 1 .AND. ordinal <= ALen(schema)
                RETURN ordinal
            ENDIF
            THROW Error{"UNION ORDER BY ordinal is outside the result column range"}
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpression
            requestedName := nameExpression:Name
        ENDIF
        FOR LOCAL fieldIndex := 1 AS INT TO ALen(schema)
            IF String.Equals((STRING)schema[fieldIndex][1], requestedName, StringComparison.OrdinalIgnoreCase)
                RETURN fieldIndex
            ENDIF
        NEXT
        THROW Error{"UNION ORDER BY must refer to a result column or ordinal: " + requestedName}

END CLASS

END NAMESPACE
