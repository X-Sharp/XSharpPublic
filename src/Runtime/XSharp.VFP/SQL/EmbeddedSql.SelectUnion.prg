//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.VFP

/// <summary>
/// Row equality comparer for UNION deduplication matching USUAL CompareTo semantics
/// (NULL == NULL, cross-type numeric equality, trailing-space-tolerant string hashing).
/// </summary>
INTERNAL CLASS SqlUnionRowComparer IMPLEMENTS IEqualityComparer<USUAL[]>
    INTERNAL STATIC INITONLY Instance := SqlUnionRowComparer{} AS SqlUnionRowComparer

    PUBLIC METHOD Equals(left AS USUAL[], right AS USUAL[]) AS LOGIC
        IF left == right
            RETURN TRUE
        ENDIF
        IF left == NULL .OR. right == NULL .OR. left:Length != right:Length
            RETURN FALSE
        ENDIF
        FOR LOCAL fieldIndex := 1 AS INT TO left:Length
            IF left[fieldIndex]:IsNull .OR. right[fieldIndex]:IsNull
                IF left[fieldIndex]:IsNull != right[fieldIndex]:IsNull
                    RETURN FALSE
                ENDIF
            ELSEIF left[fieldIndex]:CompareTo(right[fieldIndex]) != 0
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PUBLIC METHOD GetHashCode(values AS USUAL[]) AS INT
        IF values == NULL
            RETURN 0
        ENDIF
        LOCAL hash := 17 AS LONG
        FOR LOCAL fieldIndex := 1 AS INT TO values:Length
            LOCAL componentHash AS INT
            VAR value := values[fieldIndex]
            IF value:IsNull
                componentHash := 0
            ELSEIF UsualType(value) == __UsualType.String .OR. UsualType(value) == __UsualType.Memo
                componentHash := StringComparer.Ordinal:GetHashCode(value:ToString():TrimEnd())
            ELSEIF value:IsNumeric
                componentHash := Convert.ToDouble(value:Value):GetHashCode()
            ELSE
                componentHash := EqualityComparer<USUAL>.Default:GetHashCode(value)
            ENDIF
            hash := (hash * 31 + componentHash) % 2147483647
        NEXT
        RETURN (INT)hash
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD ExecuteUnionSelect(selectCtx AS FoxSelectContext) AS VOID
        LOCAL branchContexts := List<FoxSelectContext>{selectCtx:UnionBranches:Count + 1} AS List<FoxSelectContext>
        branchContexts:Add(selectCtx)
        branchContexts:AddRange(selectCtx:UnionBranches)

        LOCAL branchAliases := List<STRING>{branchContexts:Count} AS List<STRING>
        LOCAL branchPaths := List<STRING>{branchContexts:Count} AS List<STRING>
        LOCAL unionRows := NULL AS List<USUAL[]>
        LOCAL firstStruct := NULL AS ARRAY
        LOCAL resultAlias := "QUERYRESULT" AS STRING
        IF !String.IsNullOrEmpty(AllTrim(selectCtx:TargetCursor))
            resultAlias := AllTrim(selectCtx:TargetCursor)
        ENDIF

        TRY
            FOR LOCAL branchIndex := 0 AS INT TO branchContexts:Count - 1
                VAR branchAlias := SqlTemporaryNames.NewAlias("UNION")
                branchAliases:Add(branchAlias)
                branchPaths:Add("")

                VAR branch := CopySelectBranch(branchContexts[branchIndex], branchAlias)
                ExecuteSelect(branch)
                IF Used(branchAlias)
                    branchPaths[branchIndex] := (STRING)(branchAlias)->DbInfo(DBI_FULLPATH)
                ENDIF

                IF branchIndex == 0
                    firstStruct := (branchAlias)->DbStruct()
                    unionRows := ReadUnionRows(branchAlias, firstStruct)
                ELSE
                    VAR branchStruct := (branchAlias)->DbStruct()
                    ValidateUnionSchema(firstStruct, branchStruct)
                    VAR branchRows := ReadUnionRows(branchAlias, branchStruct)
                    IF selectCtx:UnionAll[branchIndex - 1]
                        unionRows:AddRange(branchRows)
                    ELSE
                        unionRows := DeduplicateUnionRows(unionRows, branchRows)
                    ENDIF
                ENDIF
            NEXT

            IF firstStruct == NULL .OR. unionRows == NULL
                THROW Error{"UNION query did not produce a result schema"}
            ENDIF

            // Preserve existing work-area identity when replacing an open cursor.
            LOCAL existingResultArea := 0 AS DWORD
            IF Used(resultAlias)
                existingResultArea := (DWORD)Select(resultAlias)
                (resultAlias)->DbCloseArea()
                DbSelectArea(existingResultArea)
            ENDIF

            LOCAL tempPath := SqlTemporaryNames.NewTemporaryPath("", ".dbf") AS STRING
            TRY
                IF !DbCreate(tempPath, firstStruct, "DBFVFP", existingResultArea == 0, resultAlias)
                    THROW Error{"Could not create UNION result table: " + resultAlias}
                ENDIF

                IF selectCtx:OrderByClause:Count > 0
                    WriteOrderedUnionRows(resultAlias, firstStruct, unionRows, selectCtx:OrderByClause)
                ELSE
                    FOREACH VAR row IN unionRows
                        AppendSelectResult(resultAlias, firstStruct, row)
                    NEXT
                ENDIF

                DbSelectArea(resultAlias)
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
        VAR seen := HashSet<USUAL[]>{SqlUnionRowComparer.Instance}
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

    PRIVATE STATIC METHOD WriteOrderedUnionRows(resultAlias AS STRING, firstStruct AS ARRAY, ;
        unionRows AS List<USUAL[]>, orderByClause AS IList<FoxOrderByItem>) AS VOID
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
            AppendSelectResult(resultAlias, firstStruct, orderedRow:Values)
        NEXT
        RETURN

    PRIVATE STATIC METHOD ReadUnionRows(alias AS STRING, schema AS ARRAY) AS List<USUAL[]>
        LOCAL rows := List<USUAL[]>{} AS List<USUAL[]>
        LOCAL fieldCount := (INT)ALen(schema) AS INT
        DbSelectArea(alias)
        DbGoTop()
        DO WHILE !Eof()
            LOCAL values := USUAL[]{fieldCount} AS USUAL[]
            FOR LOCAL fieldIndex := 1 AS INT TO fieldCount
                VAR fieldValue := FieldGet(fieldIndex)
                IF IsNull(fieldValue)
                    values[fieldIndex] := NULL
                ELSE
                    values[fieldIndex] := fieldValue
                ENDIF
            NEXT
            rows:Add(values)
            DbSkip(1)
        ENDDO
        RETURN rows

    PRIVATE STATIC METHOD ValidateUnionSchema(firstSchema AS ARRAY, nextSchema AS ARRAY) AS VOID
        IF ALen(firstSchema) != ALen(nextSchema)
            THROW Error{"UNION branches must return the same number of columns"}
        ENDIF
        FOR LOCAL fieldIndex := 1 AS INT TO ALen(firstSchema)
            LOCAL firstType := ((STRING)firstSchema[fieldIndex][2]):ToUpper() AS STRING
            LOCAL nextType := ((STRING)nextSchema[fieldIndex][2]):ToUpper() AS STRING
            IF firstType == nextType
                LOOP
            ENDIF
            LOCAL firstCode := firstType:Substring(0, 1) AS STRING
            LOCAL nextCode := nextType:Substring(0, 1) AS STRING
            LOCAL firstNumeric := "NIYFB":Contains(firstCode) AS LOGIC
            LOCAL nextNumeric := "NIYFB":Contains(nextCode) AS LOGIC
            LOCAL firstCharacter := firstCode == "C" .OR. firstCode == "V" AS LOGIC
            LOCAL nextCharacter := nextCode == "C" .OR. nextCode == "V" AS LOGIC
            IF !(firstNumeric .AND. nextNumeric) .AND. !(firstCharacter .AND. nextCharacter)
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
