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
        VAR previous := RuntimeState.Tally
        USING VAR operation := DbTransactionManager.CurrentSession?:BeginRddOperation()
        USING VAR areaScope := SqlWorkAreaScope.Capture()
        TRY
            VAR targetRdd := SqlWriteTarget.Open(sTable, "INSERT")
            IF targetRdd == NULL
                RETURN FALSE
            ENDIF
            VAR columns := SqlInsertColumn.Bind(targetRdd, fields, SqlCommandPolicy.GuardWrites)
            VAR count := columns:Length
            IF valuesList:Count != count
                VAR tooFew := valuesList:Count < count
                THROW SqlErrors.Create(IIF(tooFew, SqlErrorCode.TooFewInsertValues, SqlErrorCode.TooManyArguments), ;
                    IIF(tooFew, "Not enough", "Too many") + " values specified for INSERT INTO " + sTable)
            ENDIF
            // VFP validates only the last assignment to a repeated column.
            VAR values := Dictionary<INT,USUAL>{count}
            FOR LOCAL i := 1 AS INT TO count
                values[columns[i]:Position] := valuesList[i - 1]
            NEXT
            SqlInsertWriter.AppendSingleRow(targetRdd, values)
            RETURN TRUE
        FINALLY
            RuntimeState.Tally := previous
        END TRY

    INTERNAL STATIC METHOD InsertSelect(sTable AS STRING, fields AS STRING[], sSelect AS STRING, tally REF LONG) AS LOGIC
        USING VAR operation := DbTransactionManager.CurrentSession?:BeginRddOperation()
        USING VAR areaScope := SqlWorkAreaScope.Capture()
        VAR sourceCursor := SqlOwnedCursor{}
        LOCAL statementFailure := NULL AS Exception
        // Preserve both previous counters until a result count or insert count applies.
        tally := -1
        VAR previousTally := RuntimeState.Tally
        TRY
            VAR selectContext := ParseSqlSelect(sSelect)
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
                SetSqlTally(tally)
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
