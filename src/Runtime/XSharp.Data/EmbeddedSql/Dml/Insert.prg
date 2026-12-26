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
USING System.Globalization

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
            VAR columns := BindInsertColumns(targetRdd, fields, SqlCommandPolicy.GuardWrites)
            VAR count := columns:Length
            IF valuesList:Count != count
                VAR tooFew := valuesList:Count < count
                THROW SqlErrors.Create(IIF(tooFew, SqlErrorCode.TooFewInsertValues, SqlErrorCode.TooManyArguments), ;
                    IIF(tooFew, "Not enough", "Too many") + " values specified for INSERT INTO " + sTable)
            ENDIF
            // VFP validates only the last assignment to a repeated column.
            VAR values := Dictionary<INT,USUAL>{count}
            FOR LOCAL i := 1 AS INT TO count
                values[columns[i]:Key] := valuesList[i - 1]
            NEXT
            AppendSingleRow(targetRdd, values)
            RETURN TRUE
        FINALLY
            RuntimeState.Tally := previous
        END TRY

    INTERNAL STATIC METHOD InsertSelect(sTable AS STRING, fields AS STRING[], sSelect AS STRING, tally REF LONG) AS LOGIC
        USING VAR operation := DbTransactionManager.CurrentSession?:BeginRddOperation()
        USING VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL resultAlias := "" AS STRING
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
            VAR columns := BindInsertColumns(targetRdd, fields, TRUE)
            resultAlias := SqlTemporaryNames.NewAlias("SQLINSERT")
            selectContext:TargetCursor := resultAlias
            ExecuteInsertSource(selectContext)
            VAR resultRdd := SqlWorkarea.TryGetRdd(resultAlias)
            IF resultRdd == NULL
                THROW Error{"INSERT SELECT did not produce a result cursor"}
            ENDIF
            sourceCursor := SqlOwnedCursor{resultRdd}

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
            VAR suppliedMask := BuildSuppliedFieldMask(targetRdd:FieldCount, columns)
            LOCAL suppliedPredicate := { position => position >= 1 .AND. position <= suppliedMask:Length .AND. suppliedMask[position] } AS System.Predicate<INT>

            // VFP starts at the physical end even if no row is selected or the first append fails.
            VAR lastRecord := targetRdd:RecCount
            IF lastRecord > 0 .AND. (targetRdd:RecNo != lastRecord .OR. targetRdd:BoF .OR. targetRdd:EoF)
                VAR wasFound := targetRdd:Found
                SqlWorkarea.GoToChecked(targetRdd, lastRecord)
                targetRdd:Found := wasFound
            ENDIF
            tally := 0
            IF rowCount > 0
                VAR values := OBJECT[]{resultColumnCount}
                // Memo and binary columns can also arrive as strings. Keep the projected type for batch conversions.
                VAR sourceFields := RddFieldInfo[]{resultColumnCount}
                FOR LOCAL col := 1 AS INT TO resultColumnCount
                    sourceFields[col] := resultRdd:GetField(col)
                NEXT
                SqlWorkarea.GoTopChecked(resultRdd)
                FOR LOCAL rowIndex := 1 AS LONG TO rowCount
                    FOR LOCAL columnIndex := 1 AS LONG TO resultColumnCount
                        // INSERT SELECT rejects NULL before the append reserves AUTOINC values.
                        VAR fieldInfo := columns[columnIndex]:Value
                        VAR value := BatchInsertValue(fieldInfo, SqlValue.FromField(resultRdd:GetValue(columnIndex)), sourceFields[columnIndex])
                        values[columnIndex] := CheckInsertNull(fieldInfo, value)
                        CheckMemoValue(targetRdd, fieldInfo, value)
                    NEXT

                    AppendInsertRow(targetRdd, suppliedPredicate, { =>
                        FOR LOCAL columnIndex := 1 AS LONG TO resultColumnCount
                            SqlWorkarea.PutValueChecked(targetRdd, columns[columnIndex]:Key, values[columnIndex])
                        NEXT
                    })
                    tally++

                    IF rowIndex < rowCount
                        SqlWorkarea.SkipChecked(resultRdd, 1)
                    ENDIF
                NEXT
            ENDIF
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
    PRIVATE STATIC METHOD ExecuteInsertSource(query AS FoxSelectContext) AS VOID
        VAR saved := Dictionary<IRdd, LOGIC>{}
        CaptureInsertSourceFlags(query, saved)
        TRY
            ExecuteSelect(query)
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

    PRIVATE STATIC METHOD BuildSuppliedFieldMask(fieldCount AS INT, columns AS KeyValuePair<INT,RddFieldInfo>[]) AS LOGIC[]
        VAR mask := LOGIC[]{fieldCount}
        FOR LOCAL i := 1 AS INT TO columns:Length
            LOCAL pos := columns[i]:Key AS INT
            IF pos >= 1 .AND. pos <= fieldCount
                mask[pos] := TRUE
            ENDIF
        NEXT
        RETURN mask

    PRIVATE STATIC METHOD BindInsertColumns(targetRdd AS IRdd, fields AS STRING[], resolveNames AS LOGIC) AS KeyValuePair<INT,RddFieldInfo>[]
        VAR explicitCount := IIF(fields == NULL, 0, fields:Length)
        VAR count := IIF(explicitCount > 0, explicitCount, targetRdd:FieldCount)
        VAR columns := KeyValuePair<INT,RddFieldInfo>[]{count}
        FOR LOCAL i := 1 AS INT TO count
            LOCAL position := i AS INT
            IF explicitCount > 0
                VAR name := fields[i]
                IF resolveNames
                    name := ResolveName(name)
                ENDIF
                position := targetRdd:FieldIndex(name)
                IF position == 0
                    THROW SqlErrors.Create(SqlErrorCode.VariableNotFound, "INSERT target column not found: " + name)
                ENDIF
            ENDIF
            columns[i] := KeyValuePair<INT,RddFieldInfo>{position, targetRdd:GetField(position)}
        NEXT
        RETURN columns

    INTERNAL STATIC METHOD AppendSingleRow(rdd AS IRdd, values AS Dictionary<INT,USUAL>) AS VOID
        SqlWriteTarget.Check(rdd)
        LOCAL supplied := { pos => values:ContainsKey(pos) } AS Predicate<INT>
        IF rdd IS IVfpValidatedAppend VAR staged
            RuntimeState.LastRddError := NULL
            VAR ok := staged:AppendValidatedValues(supplied, { pos => SingleAssignmentValue(rdd:GetField(pos), values[pos]) })
            FinishInsert(rdd, ok, TRUE)
            RETURN
        ENDIF

        // Drivers without staged validation must reject bad values before appending.
        VAR converted := OBJECT[]{rdd:FieldCount}
        TRY
            FOR LOCAL pos := 1 AS INT TO converted:Length
                IF values:TryGetValue(pos, OUT VAR raw)
                    VAR field := rdd:GetField(pos)
                    converted[pos] := SingleAssignmentValue(field, raw)
                    CheckMemoValue(rdd, field, converted[pos])
                ENDIF
            NEXT
        CATCH ex AS Error WHEN IsInsertValueError((SqlErrorCode)ex:SubCode)
            PositionRejectedInsert(rdd, ex)
            THROW
        END TRY
        AppendInsertRow(rdd, supplied, { =>
            FOREACH VAR pos IN values:Keys
                SqlWorkarea.PutValueChecked(rdd, pos, converted[pos])
            NEXT
        }, TRUE)
        RETURN

    PRIVATE STATIC METHOD SingleAssignmentValue(fieldInfo AS RddFieldInfo, value AS USUAL) AS OBJECT
        IF value:IsNull .OR. IsNil(value)
            RETURN CheckInsertNull(fieldInfo, NULL)
        ENDIF
        LOCAL compatible := TRUE AS LOGIC
        SWITCH fieldInfo:FieldType
        CASE DbFieldType.Integer
            IF value:IsNumeric
                RETURN System.Convert.ToInt32(Math.Truncate(System.Convert.ToDouble(value:Value, CultureInfo.InvariantCulture)))
            ENDIF
            compatible := FALSE
        CASE DbFieldType.Number
        CASE DbFieldType.Float
        CASE DbFieldType.Double
        CASE DbFieldType.Currency
            compatible := value:IsNumeric
        CASE DbFieldType.Logic
            compatible := value:IsLogic
        CASE DbFieldType.Date
        CASE DbFieldType.DateTime
            compatible := value:IsDate .OR. value:IsDateTime
        CASE DbFieldType.Character
        CASE DbFieldType.VarChar
        CASE DbFieldType.Memo
        CASE DbFieldType.VarBinary
        CASE DbFieldType.Blob
            LOCAL bytes := NULL AS BYTE[]
            IF UsualType(value) == __UsualType.Binary
                bytes := (BINARY)value
            ELSEIF value:Value IS BYTE[] VAR rawBytes
                bytes := rawBytes
            ELSEIF UsualType(value) != __UsualType.String .AND. UsualType(value) != __UsualType.Memo
                THROW SqlErrors.Create(SqlErrorCode.DataTypeMismatch, "Data type mismatch for " + fieldInfo:Name)
            ENDIF
            IF fieldInfo:FieldType == DbFieldType.Blob .OR. (fieldInfo:FieldType == DbFieldType.Memo .AND. fieldInfo:IsBinary)
                RETURN IIF(bytes != NULL, bytes, RuntimeState.WinEncoding:GetBytes(value:ToString()))
            ENDIF
            RETURN IIF(bytes != NULL, RuntimeState.WinEncoding:GetString(bytes), value:ToString())
        END SWITCH
        IF !compatible
            THROW SqlErrors.Create(SqlErrorCode.DataTypeMismatch, "Data type mismatch for " + fieldInfo:Name)
        ENDIF
        RETURN (OBJECT)ConvertForField(fieldInfo, value)

    INTERNAL STATIC METHOD PositionRejectedInsert(rdd AS IRdd, failure AS Exception) AS VOID
        TRY
            SqlWriteTarget.Check(rdd)
            SqlWorkarea.GoToChecked(rdd, 0)
        CATCH cleanup AS Exception
            THROW AggregateException{"INSERT rejection and positioning failed", failure, cleanup}
        END TRY
        RETURN

    PRIVATE STATIC METHOD IsInsertValueError(code AS SqlErrorCode) AS LOGIC
        RETURN code == SqlErrorCode.DataTypeMismatch .OR. code == SqlErrorCode.FieldDoesNotAcceptNull

    PRIVATE STATIC METHOD FinishInsert(rdd AS IRdd, ok AS LOGIC, singleRow AS LOGIC) AS VOID
        IF !ok
            VAR failure := RuntimeState.LastRddError
            IF singleRow .AND. failure IS Error VAR err
                VAR code := (SqlErrorCode)err:SubCode
                IF IsInsertValueError(code) .OR. code == SqlErrorCode.IndexUniquenessViolation .OR. ;
                   code == SqlErrorCode.FieldRuleViolation .OR. code == SqlErrorCode.RecordRuleViolation
                    PositionRejectedInsert(rdd, failure)
                    RuntimeState.LastRddError := failure
                ENDIF
            ENDIF
            SqlWorkarea.ThrowRddError("DbAppend", rdd:Alias)
        ENDIF
        IF rdd:Shared .AND. !rdd:UnLock(rdd:RecNo)
            SqlWorkarea.ThrowRddError("Unlock INSERT", rdd:Alias)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD AppendInsertRow(rdd AS IRdd, supplied AS System.Predicate<INT>, assignments AS System.Action, ;
            singleRow := FALSE AS LOGIC) AS VOID
        SqlWriteTarget.Check(rdd)
        IF rdd IS IDbWriteRules VAR rules
            RuntimeState.LastRddError := NULL
            FinishInsert(rdd, rules:AppendValues(assignments), singleRow)
            RETURN
        ENDIF
        SqlWorkarea.AppendChecked(rdd, FALSE, supplied)
        VAR appended := rdd:RecNo
        LOCAL writeFailure := NULL AS Exception
        TRY
            assignments()
            IF SqlCommandPolicy.GuardWrites .AND. !rdd:GoCold()
                SqlWorkarea.ThrowRddError("INSERT", rdd:Alias)
            ENDIF
        CATCH failure AS Exception
            writeFailure := failure
            THROW
        FINALLY
            IF rdd:Shared
                SqlWriteTarget.Unlock(rdd, appended, writeFailure)
            ENDIF
        END TRY
        RETURN

    // Check before appending or assigning. The DBT driver also checks the encoded bytes.
    PRIVATE STATIC METHOD CheckMemoValue(rdd AS IRdd, field AS RddFieldInfo, value AS OBJECT) AS VOID
        IF field:FieldType == DbFieldType.Memo .AND. (rdd:Driver == "DBFNTX" .OR. rdd:Driver == "DBFDBT") .AND. ;
                value IS STRING VAR text .AND. text:IndexOf((CHAR)26) >= 0
            THROW SqlErrors.Create(SqlErrorCode.DataTypeMismatch, "Cannot store CHR(26) in a DBT memo")
        ENDIF
        RETURN

    PRIVATE STATIC METHOD CheckInsertNull(fieldInfo AS RddFieldInfo, value AS OBJECT) AS OBJECT
        IF value == NULL .AND. !fieldInfo:IsNullable
            THROW SqlErrors.Create(SqlErrorCode.FieldDoesNotAcceptNull, ;
                "Field does not accept NULL values: " + fieldInfo:Name)
        ENDIF
        RETURN value

    INTERNAL STATIC METHOD BatchInsertValue(fieldInfo AS RddFieldInfo, value AS USUAL, ;
            source := NULL AS RddFieldInfo) AS OBJECT
        IF value:IsNull .OR. IsNil(value)
            RETURN NULL
        ENDIF
        VAR sourceType := IIF(source == NULL, DbFieldType.Unknown, source:FieldType)
        VAR target := fieldInfo:FieldType
        IF target == DbFieldType.Blob .OR. (target == DbFieldType.Memo .AND. fieldInfo:IsBinary)
            RETURN SingleAssignmentValue(fieldInfo, value)
        ENDIF
        SWITCH target
        CASE DbFieldType.Character
        CASE DbFieldType.VarChar
            SWITCH sourceType
            CASE DbFieldType.Integer
            CASE DbFieldType.Number
            CASE DbFieldType.Float
            CASE DbFieldType.Double
                VAR width := IIF(fieldInfo:IsUnicode, fieldInfo:Length / 2, fieldInfo:Length)
                RETURN VfpNumericText.Format((REAL8)value, (INT)width, source:Decimals)
            END SWITCH
        CASE DbFieldType.Logic
            IF value:IsLogic
                RETURN (LOGIC)value
            ENDIF
            // VFP checks only the first character, without trimming or folding case.
            VAR text := BatchInsertText(value, sourceType)
            RETURN !String.IsNullOrEmpty(text) .AND. (text[0] == c'T' .OR. text[0] == c'Y')
        CASE DbFieldType.Date
        CASE DbFieldType.DateTime
            IF !value:IsDate .AND. !value:IsDateTime
                VAR stamp := ParseSqlDate(BatchInsertText(value, sourceType), target == DbFieldType.DateTime)
                IF target == DbFieldType.Date
                    RETURN DATE{stamp}
                ENDIF
                RETURN stamp
            ENDIF
        END SWITCH
        RETURN (OBJECT)ConvertForField(fieldInfo, value)

    PRIVATE STATIC METHOD BatchInsertText(value AS USUAL, sourceType AS DbFieldType) AS STRING
        IF sourceType == DbFieldType.Character .OR. sourceType == DbFieldType.VarChar .OR. ;
                (sourceType == DbFieldType.Unknown .AND. UsualType(value) == __UsualType.String)
            RETURN (STRING)value
        ENDIF
        RETURN String.Empty

    INTERNAL STATIC METHOD AppendArrayRow(rdd AS IRdd, values AS OBJECT[], count AS INT) AS VOID
        SqlWriteTarget.Check(rdd)
        LOCAL supplied := { pos => pos <= count } AS Predicate<INT>
        IF rdd IS IVfpValidatedAppend VAR staged
            // FROM ARRAY checks NULL after AUTOINC reservation, in field order.
            RuntimeState.LastRddError := NULL
            VAR ok := staged:AppendValidatedValues(supplied, { pos => CheckInsertNull(rdd:GetField(pos), values[pos]) })
            FinishInsert(rdd, ok, FALSE)
            RETURN
        ENDIF
        FOR LOCAL pos := 1 AS INT TO count
            VAR field := rdd:GetField(pos)
            CheckInsertNull(field, values[pos])
            CheckMemoValue(rdd, field, values[pos])
        NEXT
        AppendInsertRow(rdd, supplied, { =>
            FOR LOCAL pos := 1 AS INT TO count
                SqlWorkarea.PutValueChecked(rdd, pos, values[pos])
            NEXT
        })
        RETURN

END CLASS
END NAMESPACE
