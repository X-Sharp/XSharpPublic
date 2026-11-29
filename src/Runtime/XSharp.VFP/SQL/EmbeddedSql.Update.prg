// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.

USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlUpdateAssignment
    INTERNAL ColumnName AS STRING
    INTERNAL Expression AS SqlExpressionContext
    INTERNAL Evaluator AS CODEBLOCK
    INTERNAL HasSubquery AS LOGIC
END CLASS

INTERNAL CLASS SqlUpdateDerivedExecution
    INTERNAL Query AS FoxSelectContext
    INTERNAL SourceIndex AS INT
    INTERNAL Alias AS STRING
    INTERNAL CursorName AS STRING
    INTERNAL OriginalTableName AS STRING
    INTERNAL OriginalAliasTarget AS STRING
    INTERNAL OriginalJoinTableName AS STRING
    INTERNAL OriginalTargetCursor AS STRING
    INTERNAL CursorPath AS STRING
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    INTERNAL STATIC METHOD ExecuteUpdate(updateContext AS FoxUpdateContext) AS LOGIC
        LOCAL savedArea := VoDbGetSelect() AS DWORD
        LOCAL updatedCount := 0 AS LONG
        LOCAL targetAlias := AllTrim(updateContext:TableName) AS STRING
        LOCAL targetArea := targetAlias AS STRING
        LOCAL targetSourceIndex := -1 AS INT
        LOCAL setSubqueryCount := 0 AS INT
        LOCAL sourceContext := updateContext:FromContext AS FoxSelectContext
        LOCAL executionContext := NULL AS FoxSelectContext
        LOCAL sourceRows := List<LONG[]>{} AS List<LONG[]>
        LOCAL derivedExecutions := List<SqlUpdateDerivedExecution>{} AS List<SqlUpdateDerivedExecution>
        LOCAL outerAliases := List<STRING>{} AS List<STRING>
        LOCAL outerPaths := List<STRING>{} AS List<STRING>
        LOCAL aliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING,STRING>
        LOCAL assignments := List<SqlUpdateAssignment>{} AS List<SqlUpdateAssignment>
        LOCAL whereBlock := NULL AS CODEBLOCK
        LOCAL whereHasSubquery := FALSE AS LOGIC

        TRY
            IF sourceContext != NULL
                IF sourceContext:TableAliases:TryGetValue(targetAlias, OUT VAR targetSourceName)
                    IF sourceContext:DerivedTables:ContainsKey(targetAlias)
                        THROW Error{"VFP UPDATE cannot target a derived table result"}
                    ENDIF
                    targetArea := targetSourceName
                    FOR LOCAL sourceIndex := 0 AS INT TO sourceContext:TableList:Count - 1
                        IF String.Equals((STRING)sourceContext:TableList[sourceIndex], targetSourceName, ;
                                         StringComparison.OrdinalIgnoreCase)
                            targetSourceIndex := sourceIndex
                            EXIT
                        ENDIF
                    NEXT
                    IF targetSourceIndex < 0
                        THROW Error{"UPDATE target alias was not found in its FROM source list"}
                    ENDIF
                    IF sourceContext:HasNestedJoinGroups
                        LOCAL targetFound AS LOGIC
                        LOCAL targetInFullJoin AS LOGIC
                        VAR targetNullable := IsUpdateTargetNullable(sourceContext:FromRoot, targetSourceIndex, ;
                            FALSE, OUT targetFound, OUT targetInFullJoin)
                        IF targetInFullJoin
                            THROW Error{"VFP UPDATE target cannot participate in a FULL OUTER JOIN"}
                        ELSEIF targetFound .AND. targetNullable
                            THROW Error{"VFP UPDATE target cannot be the secondary source of an outer join"}
                        ENDIF
                    ELSE
                        FOR LOCAL joinIndex := 0 AS INT TO sourceContext:Joins:Count - 1
                            VAR joinKind := sourceContext:Joins[joinIndex]:Kind
                            IF joinKind == FoxSelectJoinKind.Left .AND. joinIndex + 1 == targetSourceIndex
                                THROW Error{"VFP UPDATE target cannot be the secondary source of an outer join"}
                            ELSEIF joinKind == FoxSelectJoinKind.Right .AND. targetSourceIndex <= joinIndex
                                THROW Error{"VFP UPDATE target cannot be the secondary source of an outer join"}
                            ELSEIF joinKind == FoxSelectJoinKind.Full .AND. targetSourceIndex <= joinIndex + 1
                                THROW Error{"VFP UPDATE target cannot participate in a FULL OUTER JOIN"}
                            ENDIF
                        NEXT
                    ENDIF
                ENDIF
            ENDIF

            IF !OpenArea(targetArea)
                THROW Error{"Could not open UPDATE target table: " + targetArea}
            ENDIF
            aliases[targetAlias] := targetArea

            IF sourceContext != NULL
                PrepareUpdateDerivedTables(sourceContext, derivedExecutions)
                FOR LOCAL sourceIndex := 0 AS INT TO sourceContext:TableList:Count - 1
                    VAR sourceName := (STRING)sourceContext:TableList[sourceIndex]
                    IF !OpenArea(sourceName)
                        THROW Error{"Could not open UPDATE source table: " + sourceName}
                    ENDIF
                NEXT

                LOCAL hasOuterJoin := FALSE AS LOGIC
                FOREACH VAR joinContext IN sourceContext:Joins
                    IF joinContext:Kind == FoxSelectJoinKind.Left .OR. ;
                       joinContext:Kind == FoxSelectJoinKind.Right .OR. ;
                       joinContext:Kind == FoxSelectJoinKind.Full
                        hasOuterJoin := TRUE
                        EXIT
                    ENDIF
                NEXT
                IF hasOuterJoin
                    executionContext := CreateOuterJoinExecutionContext(sourceContext, targetSourceIndex, TRUE, ;
                        OUT outerAliases, OUT outerPaths)
                ELSE
                    executionContext := sourceContext
                ENDIF

                FOREACH VAR aliasEntry IN executionContext:TableAliases
                    aliases[aliasEntry:Key] := aliasEntry:Value
                NEXT
                IF targetSourceIndex >= 0
                    targetArea := executionContext:TableAliases[targetAlias]
                    aliases[targetAlias] := targetArea
                ENDIF
                sourceRows := BuildLeftJoinRows(executionContext, TRUE)
            ELSE
                // UPDATE without FROM still visits each target row once.
                sourceRows:Add(LONG[]{0})
            ENDIF

            DbSelectArea(targetArea)
            FOR LOCAL assignmentIndex := 0 AS INT TO updateContext:ColumnList:Count - 1
                VAR expression := updateContext:ValueList[assignmentIndex]
                VAR analysis := SqlExpressionAnalysis.Analyze(expression)
                VAR assignment := SqlUpdateAssignment{}
                assignment:ColumnName := updateContext:ColumnList[assignmentIndex]
                assignment:Expression := expression
                assignment:HasSubquery := analysis:ContainsSubquery
                IF FieldPos(assignment:ColumnName) == 0
                    THROW Error{"UPDATE target column not found: " + assignment:ColumnName}
                ENDIF
                IF assignment:HasSubquery
                    setSubqueryCount += analysis:SubqueryCount
                    PrepareSubqueryExpression(expression, aliases, SqlSubqueryPreparationMode.DeferCorrelated)
                ELSE
                    VAR assignmentText := expression:ToResolvedString(aliases)
                    assignment:Evaluator := MCompile(assignmentText)
                    IF assignment:Evaluator == NULL
                        THROW Error{"Could not compile UPDATE assignment: " + assignmentText}
                    ENDIF
                ENDIF
                assignments:Add(assignment)
            NEXT

            IF setSubqueryCount > 1
                THROW Error{"VFP UPDATE supports at most one subquery in the SET list"}
            ENDIF
            IF setSubqueryCount > 0 .AND. updateContext:WhereClause != NULL .AND. ;
               SqlExpressionAnalysis.Analyze(updateContext:WhereClause):ContainsSubquery
                THROW Error{"VFP UPDATE cannot combine a SET subquery with a WHERE subquery"}
            ENDIF

            IF updateContext:WhereClause != NULL
                VAR whereAnalysis := SqlExpressionAnalysis.Analyze(updateContext:WhereClause)
                whereHasSubquery := whereAnalysis:ContainsSubquery
                IF !whereHasSubquery
                    VAR whereText := updateContext:WhereClause:ToResolvedString(aliases)
                    whereBlock := MCompile(whereText)
                    IF whereBlock == NULL
                        THROW Error{"Could not compile UPDATE WHERE expression: " + whereText}
                    ENDIF
                ENDIF
            ENDIF

            DbSelectArea(targetArea)
            LOCAL targetRowCount := (LONG)RecCount() AS LONG
            IF targetRowCount > 0
                DbGoTop()
                FOR LOCAL targetIndex := 1 AS LONG TO targetRowCount
                    LOCAL targetRecord := (LONG)RecNo() AS LONG
                    LOCAL matched := FALSE AS LOGIC

                    FOR LOCAL sourceRowIndex := 0 AS INT TO sourceRows:Count - 1
                        VAR sourceRow := sourceRows[sourceRowIndex]
                        IF targetSourceIndex >= 0 .AND. sourceRow[targetSourceIndex + 1] != targetRecord
                            LOOP
                        ENDIF
                        IF targetSourceIndex >= 0 .AND. executionContext != NULL .AND. ;
                           IsUnmatchedRightJoinTarget(executionContext, targetSourceIndex, sourceRow)
                            LOOP
                        ENDIF

                        IF executionContext != NULL
                            FOR LOCAL sourceIndex := 0 AS INT TO executionContext:TableList:Count - 1
                                DbGoto(sourceRow[sourceIndex + 1], executionContext:TableList[sourceIndex])
                            NEXT
                        ENDIF
                        DbGoto(targetRecord, targetArea)
                        DbSelectArea(targetArea)

                        IF updateContext:WhereClause == NULL
                            matched := TRUE
                        ELSE
                            IF whereHasSubquery
                                PrepareSubqueryExpression(updateContext:WhereClause, aliases, ;
                                    SqlSubqueryPreparationMode.RefreshCorrelated)
                                VAR whereText := updateContext:WhereClause:ToResolvedString(aliases)
                                whereBlock := MCompile(whereText)
                                IF whereBlock == NULL
                                    THROW Error{"Could not compile UPDATE WHERE expression: " + whereText}
                                ENDIF
                            ENDIF
                            VAR matchValue := (USUAL)whereBlock:Eval()
                            matched := !IsNil(matchValue) .AND. !matchValue:IsNull .AND. (LOGIC)matchValue
                        ENDIF

                        IF matched
                            DbAutoLock()
                            TRY
                                FOREACH VAR assignment IN assignments
                                    LOCAL assignmentBlock := assignment:Evaluator AS CODEBLOCK
                                    IF assignment:HasSubquery
                                        PrepareSubqueryExpression(assignment:Expression, aliases, ;
                                            SqlSubqueryPreparationMode.RefreshCorrelated)
                                        VAR assignmentText := assignment:Expression:ToResolvedString(aliases)
                                        assignmentBlock := MCompile(assignmentText)
                                        IF assignmentBlock == NULL
                                            THROW Error{"Could not compile UPDATE subquery assignment: " + assignmentText}
                                        ENDIF
                                    ENDIF
                                    __FieldSet(assignment:ColumnName, assignmentBlock:Eval())
                                NEXT
                            FINALLY
                                DbAutoUnLock()
                            END TRY
                            updatedCount++
                            EXIT
                        ENDIF
                    NEXT

                    DbGoto(targetRecord, targetArea)
                    IF targetIndex < targetRowCount
                        DbSkip(1)
                    ENDIF
                NEXT
            ENDIF

            RuntimeState.Tally := updatedCount
            _TALLY := updatedCount
            RETURN TRUE
        FINALLY
            CleanupUpdateSource(sourceContext, outerAliases, outerPaths, derivedExecutions)
            IF savedArea > 0
                DbSelectArea(savedArea)
            ENDIF
        END TRY

    PRIVATE STATIC METHOD PrepareUpdateDerivedTables(source AS FoxSelectContext, ;
        executions AS List<SqlUpdateDerivedExecution>) AS VOID
        IF source:DerivedTables == NULL .OR. source:DerivedTables:Count == 0
            RETURN
        ENDIF

        FOR LOCAL sourceIndex := 0 AS INT TO source:TableList:Count - 1
            VAR sourceAlias := (STRING)source:TableList[sourceIndex]
            IF !source:DerivedTables:TryGetValue(sourceAlias, OUT VAR query)
                LOOP
            ENDIF

            VAR execution := SqlUpdateDerivedExecution{}
            execution:Query := query
            execution:SourceIndex := sourceIndex
            execution:Alias := sourceAlias
            execution:CursorName := SqlTemporaryNames.NewAlias("UPD")
            execution:OriginalTableName := source:TableList[sourceIndex]
            execution:OriginalAliasTarget := source:TableAliases[sourceAlias]
            execution:OriginalTargetCursor := query:TargetCursor
            IF sourceIndex > 0 .AND. !source:HasNestedJoinGroups
                execution:OriginalJoinTableName := source:Joins[sourceIndex - 1]:TableName
            ENDIF
            executions:Add(execution)

            ExpandDatabaseViews(query, HashSet<STRING>{StringComparer.OrdinalIgnoreCase})
            query:TargetCursor := execution:CursorName
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.DerivedTableExecutions)
            ExecuteSelect(query)
            IF !Used(execution:CursorName)
                THROW Error{"UPDATE derived table did not produce a result cursor"}
            ENDIF
            execution:CursorPath := DBF(execution:CursorName)
            source:TableList[sourceIndex] := execution:CursorName
            source:TableAliases[sourceAlias] := execution:CursorName
            IF sourceIndex > 0 .AND. !source:HasNestedJoinGroups
                source:Joins[sourceIndex - 1]:TableName := execution:CursorName
            ENDIF
        NEXT
        RETURN

    PRIVATE STATIC METHOD IsUnmatchedRightJoinTarget(source AS FoxSelectContext, targetSourceIndex AS INT, ;
        sourceRow AS LONG[]) AS LOGIC
        IF source:HasNestedJoinGroups
            RETURN IsUnmatchedRightJoinTargetInNode(source:FromRoot, targetSourceIndex, sourceRow, ;
                                                    source:OuterNullRecordNumbers)
        ENDIF
        FOR LOCAL joinIndex := 0 AS INT TO source:Joins:Count - 1
            IF source:Joins[joinIndex]:Kind != FoxSelectJoinKind.Right .OR. ;
               targetSourceIndex != joinIndex + 1
                LOOP
            ENDIF
            FOR LOCAL leftSourceIndex := 0 AS INT TO joinIndex
                IF source:OuterNullRecordNumbers == NULL .OR. ;
                   source:OuterNullRecordNumbers[leftSourceIndex + 1] == 0 .OR. ;
                   sourceRow[leftSourceIndex + 1] != source:OuterNullRecordNumbers[leftSourceIndex + 1]
                    RETURN FALSE
                ENDIF
            NEXT
            // VFP does not update a target row that was produced only by the
            // preserved side of a RIGHT JOIN with no matching source row.
            RETURN TRUE
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD IsUpdateTargetNullable(node AS FoxSelectFromNode, targetSourceIndex AS INT, ;
        inheritedNullable AS LOGIC, targetFound OUT LOGIC, targetInFullJoin OUT LOGIC) AS LOGIC
        targetFound := FALSE
        targetInFullJoin := FALSE
        IF node == NULL
            RETURN FALSE
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            targetFound := node:LeafIndex == targetSourceIndex
            RETURN inheritedNullable .AND. targetFound
        ENDIF

        LOCAL leftFound AS LOGIC
        LOCAL rightFound AS LOGIC
        LOCAL leftFull AS LOGIC
        LOCAL rightFull AS LOGIC
        LOCAL leftNullable := inheritedNullable AS LOGIC
        LOCAL rightNullable := inheritedNullable AS LOGIC
        IF node:JoinKind == FoxSelectJoinKind.Left
            rightNullable := TRUE
        ELSEIF node:JoinKind == FoxSelectJoinKind.Right
            leftNullable := TRUE
        ELSEIF node:JoinKind == FoxSelectJoinKind.Full
            leftNullable := TRUE
            rightNullable := TRUE
        ENDIF
        LOCAL nullableLeft := IsUpdateTargetNullable(node:LeftNode, targetSourceIndex, ;
            leftNullable, OUT leftFound, OUT leftFull) AS LOGIC
        LOCAL nullableRight := IsUpdateTargetNullable(node:RightNode, targetSourceIndex, ;
            rightNullable, OUT rightFound, OUT rightFull) AS LOGIC
        targetFound := leftFound .OR. rightFound
        targetInFullJoin := leftFull .OR. rightFull .OR. ;
            (node:JoinKind == FoxSelectJoinKind.Full .AND. targetFound)
        RETURN nullableLeft .OR. nullableRight

    PRIVATE STATIC METHOD IsUnmatchedRightJoinTargetInNode(node AS FoxSelectFromNode, ;
        targetSourceIndex AS INT, sourceRow AS LONG[], nullRecordNumbers AS LONG[]) AS LOGIC
        IF node == NULL .OR. node:Kind == FoxSelectFromNodeKind.Source
            RETURN FALSE
        ENDIF
        IF node:JoinKind == FoxSelectJoinKind.Right .AND. ;
           JoinNodeContainsSource(node:RightNode, targetSourceIndex) .AND. ;
           JoinNodeIsNullExtended(node:LeftNode, sourceRow, nullRecordNumbers)
            RETURN TRUE
        ENDIF
        RETURN IsUnmatchedRightJoinTargetInNode(node:LeftNode, targetSourceIndex, sourceRow, nullRecordNumbers) .OR. ;
               IsUnmatchedRightJoinTargetInNode(node:RightNode, targetSourceIndex, sourceRow, nullRecordNumbers)

    PRIVATE STATIC METHOD JoinNodeContainsSource(node AS FoxSelectFromNode, sourceIndex AS INT) AS LOGIC
        IF node == NULL
            RETURN FALSE
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            RETURN node:LeafIndex == sourceIndex
        ENDIF
        RETURN JoinNodeContainsSource(node:LeftNode, sourceIndex) .OR. ;
               JoinNodeContainsSource(node:RightNode, sourceIndex)

    PRIVATE STATIC METHOD JoinNodeIsNullExtended(node AS FoxSelectFromNode, sourceRow AS LONG[], ;
        nullRecordNumbers AS LONG[]) AS LOGIC
        IF node == NULL
            RETURN TRUE
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            LOCAL nullRecord AS LONG
            IF nullRecordNumbers == NULL
                RETURN FALSE
            ENDIF
            nullRecord := nullRecordNumbers[node:LeafIndex + 1]
            RETURN nullRecord > 0 .AND. sourceRow[node:LeafIndex + 1] == nullRecord
        ENDIF
        RETURN JoinNodeIsNullExtended(node:LeftNode, sourceRow, nullRecordNumbers) .AND. ;
               JoinNodeIsNullExtended(node:RightNode, sourceRow, nullRecordNumbers)

    PRIVATE STATIC METHOD CleanupUpdateSource(executionContext AS FoxSelectContext, ;
        outerAliases AS List<STRING>, outerPaths AS List<STRING>, ;
        derivedExecutions AS List<SqlUpdateDerivedExecution>) AS VOID
        IF outerAliases != NULL
            FOREACH VAR aliasName IN outerAliases
                IF Used(aliasName)
                    DbCloseArea(aliasName)
                ENDIF
            NEXT
        ENDIF
        IF outerPaths != NULL
            FOREACH VAR path IN outerPaths
                DeleteUpdateCursorFiles(path)
            NEXT
        ENDIF

        IF derivedExecutions != NULL
            FOR LOCAL executionIndex := derivedExecutions:Count - 1 AS INT DOWNTO 0
                VAR execution := derivedExecutions[executionIndex]
                IF Used(execution:CursorName)
                    DbCloseArea(execution:CursorName)
                ENDIF
                IF !String.IsNullOrEmpty(execution:CursorPath)
                    DeleteUpdateCursorFiles(execution:CursorPath)
                ENDIF
                execution:Query:TargetCursor := execution:OriginalTargetCursor
                IF executionContext != NULL
                    executionContext:TableList[execution:SourceIndex] := execution:OriginalTableName
                    executionContext:TableAliases[execution:Alias] := execution:OriginalAliasTarget
                    IF execution:SourceIndex > 0 .AND. !executionContext:HasNestedJoinGroups
                        executionContext:Joins[execution:SourceIndex - 1]:TableName := execution:OriginalJoinTableName
                    ENDIF
                ENDIF
            NEXT
        ENDIF
        RETURN

    PRIVATE STATIC METHOD DeleteUpdateCursorFiles(path AS STRING) AS VOID
        IF String.IsNullOrEmpty(path)
            RETURN
        ENDIF
        FOREACH VAR extension IN <STRING>{".DBF", ".FPT", ".CDX"}
            VAR fileName := System.IO.Path.ChangeExtension(path, extension)
            IF System.IO.File.Exists(fileName)
                System.IO.File.Delete(fileName)
            ENDIF
        NEXT
        RETURN

END CLASS

END NAMESPACE
