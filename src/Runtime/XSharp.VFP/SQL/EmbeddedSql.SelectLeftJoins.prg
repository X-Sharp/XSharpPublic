//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using XSharp.Data
using XSharp.Data.Query
using XSharp.Parsers
using XSharp.Internal
using XSharp.RDD
using XSharp.RDD.Support
using XSharp.RDD.Enums
using System.Collections.Generic
using System.IO
using System.Linq
using System.Text
using System.Text.RegularExpressions

BEGIN NAMESPACE XSharp.VFP

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD ExecuteLeftOuterJoinSelect(source AS FoxSelectContext) AS VOID
        LOCAL temporaryAliases := List<STRING>{} AS List<STRING>
        LOCAL temporaryPaths := List<STRING>{} AS List<STRING>
        LOCAL execution AS FoxSelectContext
        TRY
            execution := CreateLeftJoinExecutionContext(source, OUT temporaryAliases, OUT temporaryPaths)
            execution:OuterJoinRows := BuildLeftJoinRows(execution)
            ExecuteSelect(execution)
        FINALLY
            FOREACH VAR temporaryAlias IN temporaryAliases
                IF Used(temporaryAlias)
                    (temporaryAlias)->DbCloseArea()
                ENDIF
            NEXT
            FOREACH VAR temporaryPath IN temporaryPaths
                IF System.IO.File.Exists(temporaryPath)
                    System.IO.File.Delete(temporaryPath)
                ENDIF
                VAR memoPath := System.IO.Path.ChangeExtension(temporaryPath, ".fpt")
                IF System.IO.File.Exists(memoPath)
                    System.IO.File.Delete(memoPath)
                ENDIF
            NEXT
        END TRY
        RETURN

    PRIVATE STATIC METHOD CreateLeftJoinExecutionContext(source AS FoxSelectContext, ;
                                                          temporaryAliases OUT List<STRING>, ;
                                                          temporaryPaths OUT List<STRING>) AS FoxSelectContext
        temporaryAliases := List<STRING>{}
        temporaryPaths := List<STRING>{}
        IF source:Joins:Count != source:TableList:Count - 1
            THROW Error{"LEFT JOIN requires an ordered FROM source list"}
        ENDIF

        VAR execution := CopySelectBranch(source, source:TargetCursor)
        execution:OuterJoinRows := NULL
        execution:WorkAreaRecordSnapshot := source:WorkAreaRecordSnapshot
        execution:TableList := List<STRING>{}
        execution:TableAliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR tableName IN source:TableList
            execution:TableList:Add(tableName)
        NEXT
        FOREACH VAR aliasEntry IN source:TableAliases
            execution:TableAliases[aliasEntry:Key] := aliasEntry:Value
        NEXT

        execution:Joins := List<FoxSelectJoinContext>{}
        FOR LOCAL joinIndex := 0 AS INT TO source:Joins:Count - 1
            VAR sourceJoin := source:Joins[joinIndex]
            VAR executionJoin := FoxSelectJoinContext{}
            executionJoin:TableName := sourceJoin:TableName
            executionJoin:Alias := sourceJoin:Alias
            executionJoin:Kind := sourceJoin:Kind
            executionJoin:OnClause := sourceJoin:OnClause
            executionJoin:NullRecordNumber := 0
            executionJoin:IsCommaSource := sourceJoin:IsCommaSource

            IF sourceJoin:Kind == FoxSelectJoinKind.Left
                LOCAL nullRecordNumber AS LONG
                LOCAL temporaryPath AS STRING
                VAR temporaryAlias := CreateNullableOuterJoinCopy(sourceJoin:TableName, OUT nullRecordNumber, OUT temporaryPath)
                temporaryAliases:Add(temporaryAlias)
                temporaryPaths:Add(temporaryPath)
                execution:TableList[joinIndex + 1] := temporaryAlias
                execution:TableAliases[sourceJoin:Alias] := temporaryAlias
                executionJoin:TableName := temporaryAlias
                executionJoin:NullRecordNumber := nullRecordNumber
            ENDIF
            execution:Joins:Add(executionJoin)
        NEXT
        RETURN execution

    PRIVATE STATIC METHOD CreateNullableOuterJoinCopy(sourceAlias AS STRING, nullRecordNumber OUT LONG, ;
                                                        temporaryPath OUT STRING) AS STRING
        LOCAL previousArea := DbSelect() AS DWORD
        LOCAL sourceWasOpen := DbSelectArea(sourceAlias) AS LOGIC
        IF !sourceWasOpen .AND. !FoxEmbeddedSQL.OpenArea(sourceAlias)
            THROW Error{"Could not open LEFT JOIN source table: " + sourceAlias}
        ENDIF

        VAR temporaryAlias := "FOXOUTER" + Guid.NewGuid():ToString("N"):Substring(0, 8):ToUpper()
        temporaryPath := System.IO.Path.Combine(System.IO.Path.GetTempPath(), ;
            "foxouter_" + Guid.NewGuid():ToString("N") + ".dbf")
        LOCAL temporaryCreated := FALSE AS LOGIC
        nullRecordNumber := 0
        TRY
            VAR sourceSchema := (sourceAlias)->DbStruct()
            LOCAL nullableSchema := ArrayNew(ALen(sourceSchema)) AS ARRAY
            FOR LOCAL fieldIndex := 1 AS INT TO ALen(sourceSchema)
                nullableSchema[fieldIndex] := AClone(sourceSchema[fieldIndex])
                nullableSchema[fieldIndex][6] := (LONG)nullableSchema[fieldIndex][6] | (LONG)DBFFieldFlags.Nullable
            NEXT
            IF !DbCreate(temporaryPath, nullableSchema, "DBFVFP", TRUE, temporaryAlias)
                THROW Error{"Could not create LEFT JOIN work table: " + temporaryAlias}
            ENDIF
            temporaryCreated := TRUE

            (sourceAlias)->DbGoTop()
            DO WHILE !(sourceAlias)->Eof()
                (temporaryAlias)->DbAppend()
                FOR LOCAL fieldIndex := 1 AS INT TO ALen(sourceSchema)
                    VAR sourceValue := (USUAL)(sourceAlias)->FieldGet(fieldIndex)
                    IF IsNull(sourceValue)
                        (temporaryAlias)->FieldPut(fieldIndex, NULL)
                    ELSE
                        (temporaryAlias)->FieldPut(fieldIndex, sourceValue)
                    ENDIF
                NEXT
                (sourceAlias)->DbSkip(1)
            ENDDO

            // An all-NULL record is the explicit row used for an unmatched LEFT JOIN.
            (temporaryAlias)->DbAppend()
            FOR LOCAL fieldIndex := 1 AS INT TO ALen(sourceSchema)
                (temporaryAlias)->FieldPut(fieldIndex, NULL)
            NEXT
            nullRecordNumber := (LONG)(temporaryAlias)->RecNo()
            RETURN temporaryAlias
        CATCH
            IF temporaryCreated .AND. Used(temporaryAlias)
                (temporaryAlias)->DbCloseArea()
            ENDIF
            THROW
        FINALLY
            IF !sourceWasOpen .AND. Used(sourceAlias)
                (sourceAlias)->DbCloseArea()
            ENDIF
            IF previousArea > 0
                DbSelectArea(previousArea)
            ENDIF
        END TRY

    PRIVATE STATIC METHOD BuildLeftJoinRows(selectCtx AS FoxSelectContext) AS List<LONG[]>
        LOCAL rows := List<LONG[]>{} AS List<LONG[]>
        IF selectCtx:TableList:Count == 0
            RETURN rows
        ENDIF

        LOCAL tableNames AS ARRAY
        tableNames := {}
        FOREACH VAR sourceTable IN selectCtx:TableList
            AAdd(tableNames, sourceTable)
        NEXT
        LOCAL joinCodeBlocks := List<SqlExpressionPlan>{} AS List<SqlExpressionPlan>
        LOCAL expressionEvaluationContext := SqlExpressionEvaluationContext{selectCtx:TableAliases} AS SqlExpressionEvaluationContext
        FOR LOCAL joinIndex := 0 AS INT TO selectCtx:Joins:Count - 1
            VAR joinContext := selectCtx:Joins[joinIndex]
            IF joinContext:Kind != FoxSelectJoinKind.Cross
                PrepareSubqueryExpression(joinContext:OnClause, selectCtx:TableAliases)
                VAR joinCodeBlock := SqlExpressionExecutor.CompileValue( ;
                    joinContext:OnClause, expressionEvaluationContext)
                joinCodeBlocks:Add(joinCodeBlock)
            ELSE
                joinCodeBlocks:Add(NULL)
            ENDIF
        NEXT

        LOCAL firstTable := (STRING)tableNames[1] AS STRING
        (firstTable)->DbGoTop()
        DO WHILE !(firstTable)->Eof()
            LOCAL row := LONG[]{ALen(tableNames)} AS LONG[]
            row[1] := (LONG)(firstTable)->RecNo()
            AppendLeftJoinRows(selectCtx, tableNames, joinCodeBlocks, 2, row, rows)
            (firstTable)->DbGoto(row[1])
            (firstTable)->DbSkip(1)
        ENDDO
        RETURN rows

    PRIVATE STATIC METHOD AppendLeftJoinRows(selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
                                               joinCodeBlocks AS List<SqlExpressionPlan>, tableIndex AS INT, ;
                                               row AS LONG[], rows AS List<LONG[]>) AS VOID
        IF tableIndex > ALen(tableNames)
            LOCAL completedRow AS LONG[]
            completedRow := LONG[]{row:Length}
            FOR LOCAL i := 1 AS INT TO row:Length
                completedRow[i] := row[i]
            NEXT
            rows:Add(completedRow)
            RETURN
        ENDIF

        VAR joinContext := selectCtx:Joins[tableIndex - 2]
        VAR tableName := (STRING)tableNames[tableIndex]
        LOCAL foundMatch := FALSE AS LOGIC
        (tableName)->DbGoTop()
        DO WHILE !(tableName)->Eof()
            VAR candidateRecordNumber := (LONG)(tableName)->RecNo()
            IF joinContext:Kind == FoxSelectJoinKind.Left .AND. ;
               candidateRecordNumber == joinContext:NullRecordNumber
                (tableName)->DbSkip(1)
                LOOP
            ENDIF
            row[tableIndex] := candidateRecordNumber
            FOR LOCAL previousTable := 1 AS INT TO tableIndex - 1
                DbGoto(row[previousTable], tableNames[previousTable])
            NEXT

            LOCAL matches := joinContext:Kind == FoxSelectJoinKind.Cross AS LOGIC
            IF !matches
                TRY
                    RestoreOutOfScopeJoinSources(selectCtx, tableIndex - 2)
                    matches := joinCodeBlocks[tableIndex - 2]:Evaluate() == 1
                CATCH AS Exception
                    matches := FALSE
                END TRY
            ENDIF
            IF matches
                foundMatch := TRUE
                AppendLeftJoinRows(selectCtx, tableNames, joinCodeBlocks, tableIndex + 1, row, rows)
            ENDIF
            (tableName)->DbGoto(candidateRecordNumber)
            (tableName)->DbSkip(1)
        ENDDO

        IF !foundMatch .AND. joinContext:Kind == FoxSelectJoinKind.Left
            row[tableIndex] := joinContext:NullRecordNumber
            AppendLeftJoinRows(selectCtx, tableNames, joinCodeBlocks, tableIndex + 1, row, rows)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD CaptureWorkAreaRecordNumbers(selectCtx AS FoxSelectContext) AS Dictionary<STRING,LONG>
        VAR result := Dictionary<STRING,LONG>{StringComparer.OrdinalIgnoreCase}
        VAR previousArea := DbSelect()
        FOREACH VAR sourceName IN selectCtx:TableList
            IF Used(sourceName) .AND. !result:ContainsKey(sourceName)
                result[sourceName] := (LONG)(sourceName)->RecNo()
            ENDIF
        NEXT
        IF previousArea > 0
            DbSelectArea(previousArea)
        ENDIF
        RETURN result

    PRIVATE STATIC METHOD RestoreOutOfScopeJoinSources(selectCtx AS FoxSelectContext, joinIndex AS INT) AS VOID
        IF !EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled() .OR. ;
           selectCtx:WorkAreaRecordSnapshot == NULL .OR. joinIndex < 0 .OR. joinIndex >= selectCtx:Joins:Count
            RETURN
        ENDIF
        // A comma starts a new table expression. Earlier comma groups are outside
        // the operands of joins in the current group and VFP reads their current row.
        LOCAL scopeStart := 0 AS INT
        FOR LOCAL previousJoin := joinIndex - 1 AS INT DOWNTO 0
            IF selectCtx:Joins[previousJoin]:IsCommaSource
                scopeStart := previousJoin + 1
                EXIT
            ENDIF
        NEXT
        IF scopeStart == 0
            RETURN
        ENDIF
        VAR dependencies := selectCtx:Joins[joinIndex]:OnClause:GetTableDependencies(selectCtx:TableAliases)
        FOREACH VAR dependency IN dependencies
            LOCAL sourceIndex := -1 AS INT
            FOR LOCAL candidateIndex := 0 AS INT TO selectCtx:TableList:Count - 1
                IF String.Equals((STRING)selectCtx:TableList[candidateIndex], dependency, StringComparison.OrdinalIgnoreCase)
                    sourceIndex := candidateIndex
                    EXIT
                ENDIF
            NEXT
            IF sourceIndex >= 0 .AND. sourceIndex < scopeStart
                LOCAL recordNumber AS LONG
                IF selectCtx:WorkAreaRecordSnapshot:TryGetValue(dependency, OUT recordNumber) .AND. recordNumber > 0
                    DbGoto(recordNumber, dependency)
                ENDIF
            ENDIF
        NEXT
        RETURN


END CLASS

END NAMESPACE
