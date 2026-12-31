//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Parsers
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    INTERNAL STATIC METHOD InsertValues(sTable AS STRING, fields AS STRING[], valuesList AS IList<USUAL>) AS LOGIC
        RETURN SqlInsertExecution.SingleRow(sTable, SqlInsertInput{}{Fields := fields, Values := valuesList})

    INTERNAL STATIC METHOD InsertNamedRow(sTable AS STRING, source AS OBJECT, fromMemvar AS LOGIC, ;
        readProperties := NULL AS Action<IRdd, Dictionary<INT,USUAL>>) AS LOGIC
        IF !fromMemvar .AND. source == NULL_OBJECT
            THROW Error{"INSERT FROM NAME requires a non-null object"}
        ENDIF
        RETURN SqlInsertExecution.SingleRow(sTable, SqlInsertInput{}{Source := source, FromMemvar := fromMemvar, ReadProperties := readProperties})

    INTERNAL STATIC METHOD InsertArray(sTable AS STRING, aValues AS ARRAY, tally REF LONG, ;
        rowCount := 0 AS INT, columnCount := 0 AS INT, readCell := NULL AS Func<INT,INT,USUAL>, ;
        invalidRow := NULL AS Func<Error>) AS LOGIC
        RETURN SqlInsertExecution.InsertArray(sTable, aValues, REF tally, rowCount, columnCount, readCell, invalidRow)

    INTERNAL STATIC METHOD InsertSelect(sTable AS STRING, fields AS STRING[], sSelect AS STRING, tally REF LONG) AS LOGIC
        RETURN SqlInsertExecution.InsertSelect(sTable, fields, sSelect, REF tally)

    STATIC METHOD TryGetInsertMemVar(field AS RddFieldInfo, value OUT USUAL) AS LOGIC
        IF !String.IsNullOrEmpty(field:Alias) .AND. XSharp.MemVar.TryGet(field:Alias, OUT value)
            RETURN !IsNil(value)
        ENDIF
        RETURN XSharp.MemVar.TryGet(field:Name, OUT value) .AND. !IsNil(value)
END CLASS

INTERNAL STATIC CLASS SqlInsertExecution
    INTERNAL STATIC METHOD SingleRow(sTable AS STRING, input AS SqlInsertInput) AS LOGIC
        VAR previous := RuntimeState.Tally
        USING VAR operation := DbTransactionManager.CurrentSession?:BeginRddOperation()
        USING VAR areaScope := SqlWorkAreaScope.Capture()
        TRY
            VAR targetRdd := SqlWriteTarget.Open(sTable, "INSERT")
            IF targetRdd == NULL
                RETURN FALSE
            ENDIF
            VAR values := input:Bind(targetRdd, sTable)
            SqlInsertWriter.AppendSingleRow(targetRdd, values)
            RETURN TRUE
        FINALLY
            RuntimeState.Tally := previous
        END TRY

    INTERNAL STATIC METHOD InsertArray(sTable AS STRING, aValues AS ARRAY, tally REF LONG, ;
        rowCount AS INT, columnCount AS INT, readCell AS Func<INT,INT,USUAL>, ;
        invalidRow AS Func<Error>) AS LOGIC
        IF aValues == NULL_ARRAY
            THROW Error{"INSERT FROM ARRAY requires a non-null array"}
        ENDIF
        USING VAR operation := DbTransactionManager.CurrentSession?:BeginRddOperation()
        USING VAR areaScope := SqlWorkAreaScope.Capture()
        VAR targetRdd := SqlWriteTarget.Open(sTable, "INSERT")
        IF targetRdd == NULL
            RETURN FALSE
        ENDIF
        LOCAL fieldCount := targetRdd:FieldCount AS LONG
        LOCAL insertedCount := 0 AS LONG

        TRY
            VAR rectangular := readCell != NULL
            VAR length := IIF(rectangular, columnCount, (INT)ALen(aValues))
            VAR nested := !rectangular .AND. length > 0 .AND. IsArray(aValues[1])
            VAR converted := OBJECT[]{fieldCount}
            VAR rows := IIF(rectangular, rowCount, IIF(nested .OR. length == 0, length, 1))
            FOR LOCAL row := 1 AS INT TO rows
                LOCAL values := aValues AS ARRAY
                IF nested
                    VAR element := aValues[(DWORD)row]
                    values := IIF(IsArray(element), (ARRAY)element, NULL_ARRAY)
                    length := IIF(values == NULL_ARRAY, 0, (INT)ALen(values))
                ENDIF
                IF length == 0
                    IF invalidRow != NULL
                        THROW invalidRow()
                    ENDIF
                    THROW Error{"Expected a non-empty array row"}
                ENDIF
                VAR count := Math.Min(fieldCount, length)
                insertedCount++
                FOR LOCAL col := 1 AS INT TO count
                    VAR value := IIF(rectangular, readCell(row, col), values[(DWORD)col])
                    VAR field := targetRdd:GetField(col)
                    IF !SqlAssignmentConversion.Generated(targetRdd, field)
                        converted[col] := SqlAssignmentConversion.BatchValue(field, value)
                    ENDIF
                NEXT
                SqlInsertWriter.AppendArrayRow(targetRdd, converted, count)
                // FROM ARRAY leaves its final row pending, like INSERT VALUES.
                IF row < rows
                    SqlInsertWriter.FinishBatchRow(targetRdd, FALSE)
                ENDIF
            NEXT
        CATCH ex AS Exception
            // NULL and AUTOINC rejections count completed rows. Key and CHECK failures count the attempt.
            IF insertedCount > 0
                SqlInsertWriter.PositionRejectedInsert(targetRdd, ex)
                VAR rejected := ex IS Error VAR err .AND. ((SqlErrorCode)err:SubCode == SqlErrorCode.FieldDoesNotAcceptNull .OR. ;
                    (SqlErrorCode)err:SubCode == SqlErrorCode.FieldReadOnly)
                tally := IIF(rejected, insertedCount - 1, insertedCount)
                SqlEngine.SetSqlTally(tally)
            ENDIF
            THROW
        END TRY
        tally := insertedCount
        SqlEngine.SetSqlTally(tally)
        RETURN Used()

    INTERNAL STATIC METHOD InsertSelect(sTable AS STRING, fields AS STRING[], sSelect AS STRING, tally REF LONG) AS LOGIC
        USING VAR operation := DbTransactionManager.CurrentSession?:BeginRddOperation()
        USING VAR areaScope := SqlWorkAreaScope.Capture()
        VAR sourceCursor := SqlOwnedCursor{}
        LOCAL statementFailure := NULL AS Exception
        // Preserve both previous counters until a result count or insert count applies.
        tally := -1
        VAR previousTally := RuntimeState.Tally
        TRY
            VAR selectContext := SqlEngine.ParseSqlSelect(sSelect)
            IF selectContext == NULL
                THROW Error{"Invalid SELECT clause in INSERT command: " + sSelect}
            ENDIF

            IF SqlCommandPolicy.GuardWrites .AND. (!String.IsNullOrEmpty(selectContext:TargetArray) .OR. ;
                    !String.IsNullOrEmpty(selectContext:TargetCursor) .OR. !String.IsNullOrEmpty(selectContext:TargetTable))
                THROW Error{"INSERT SELECT cannot specify another destination"}
            ENDIF

            // Resolve names before evaluating the source, then run SELECT in the caller's area.
            USING VAR statement := SqlCommandPolicy.EnterStatement()
            USING VAR checkedReads := DbStatementReads.BeginCheckedReads()
            VAR targetRdd := SqlWriteTarget.Open(sTable, "INSERT")
            IF targetRdd == NULL
                THROW Error{"Could not open INSERT target: " + sTable}
            ENDIF
            VAR targetAlias := targetRdd:Alias
            areaScope:Restore()
            VAR columns := SqlInsertColumn.Bind(targetRdd, fields, TRUE)
            ExecuteInsertSource(selectContext, REF sourceCursor)
            VAR resultRdd := sourceCursor:Rdd
            LOCAL resultColumnCount := resultRdd:FieldCount AS LONG
            LOCAL rowCount := (LONG)resultRdd:RecCount AS LONG
            IF resultColumnCount != columns:Length
                tally := rowCount
                THROW SqlErrors.Create(SqlErrorCode.InsertSelectColumnCountMismatch, ;
                    "The number of SELECT values doesn't match the number of INSERT columns")
            ENDIF

            // A source expression can close or replace the bound target.
            IF !Object.ReferenceEquals(SqlWorkarea.TryGetRdd(targetAlias), targetRdd)
                THROW Error{"INSERT target changed during SELECT: " + sTable}
            ENDIF
            SqlWorkarea.SelectAreaFast(targetRdd:Area)
            SqlInsertWriter.AppendSelect(targetRdd, columns, resultRdd, rowCount, REF tally)
            RETURN TRUE
        CATCH failure AS Exception
            statementFailure := failure
            THROW
        FINALLY
            IF tally >= 0
                SqlEngine.SetSqlTally(tally)
            ELSE
                RuntimeState.Tally := previousTally
            ENDIF
            sourceCursor:Close(statementFailure)
        END TRY

    // SELECT restores source positions, but navigation can clear FOUND(). The target
    // can itself be a source, so restore the flags before starting the append phase.
    PRIVATE STATIC METHOD ExecuteInsertSource(query AS FoxSelectContext, sourceCursor REF SqlOwnedCursor) AS VOID
        VAR name := SqlTemporaryNames.NewAlias("SQLINSERT")
        USING VAR target := SqlSelectTargetScope{query, name}
        VAR saved := Dictionary<IRdd, LOGIC>{}
        CaptureInsertSourceFlags(query, saved)
        TRY
            sourceCursor := SqlNestedSelectExecution.Execute(query, name, SqlNestedSelectOptions{}, ;
                "INSERT SELECT did not produce a result cursor")
        FINALLY
            FOREACH VAR entry IN saved
                VAR rdd := entry:Key
                IF Object.ReferenceEquals(SqlWorkarea.TryGetRdd(rdd:Alias), rdd)
                    rdd:Found := entry:Value
                ENDIF
            NEXT
        END TRY
        RETURN

    PRIVATE STATIC METHOD CaptureInsertSourceFlags(query AS FoxSelectContext, saved AS Dictionary<IRdd, LOGIC>) AS VOID
        FOREACH VAR name IN query:TableList
            IF query:DerivedTables != NULL .AND. query:DerivedTables:TryGetValue(name, OUT VAR derived)
                CaptureInsertSourceFlags(derived, saved)
            ELSE
                VAR rdd := SqlWorkarea.TryGetRdd(name)
                IF rdd != NULL
                    saved[rdd] := rdd:Found
                ENDIF
            ENDIF
        NEXT
        IF query:UnionBranches != NULL
            FOREACH VAR branch IN query:UnionBranches
                CaptureInsertSourceFlags(branch, saved)
            NEXT
        ENDIF
        RETURN
END CLASS

END NAMESPACE
