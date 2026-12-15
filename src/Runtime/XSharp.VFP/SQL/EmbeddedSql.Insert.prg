//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data.Sql
USING XSharp.Data
USING XSharp.Parsers
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING System.Collections.Generic
USING System.Globalization
USING System.IO
USING System.Linq
USING System.Text
[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlInsertMemVar(sTable AS STRING) AS LOGIC
    USING VAR areaScope := SqlWorkAreaScope.Capture()
    USING VAR previousTally := SqlDmlTally.Capture()
    VAR targetRdd := FoxEmbeddedSQL.OpenInsertTarget(sTable)
    IF targetRdd == NULL
        RETURN FALSE
    ENDIF
    VAR values := Dictionary<INT,USUAL>{}
    FOR LOCAL pos := 1 AS INT TO targetRdd:FieldCount
        IF FoxEmbeddedSQL.TryGetInsertMemVar(targetRdd:GetField(pos), OUT VAR value)
            values[pos] := value
        ENDIF
    NEXT
    FoxEmbeddedSQL.AppendSingleRow(targetRdd, values)
    RETURN Used()

FUNCTION __SqlInsertFromObject(sTable AS STRING, oValues AS OBJECT) AS LOGIC
    IF oValues == NULL_OBJECT
        THROW Error{"INSERT FROM NAME requires a non-null object"}
    ENDIF
    USING VAR areaScope := SqlWorkAreaScope.Capture()
    USING VAR previousTally := SqlDmlTally.Capture()
    VAR targetRdd := FoxEmbeddedSQL.OpenInsertTarget(sTable)
    IF targetRdd == NULL
        RETURN FALSE
    ENDIF
    VAR values := Dictionary<INT,USUAL>{}
    IF oValues IS XSharp.VFP.Empty VAR emptyValue
        FOREACH VAR prop IN emptyValue:Properties
            VAR pos := targetRdd:FieldIndex(prop:Name)
            IF pos > 0
                values[pos] := prop:Value
            ENDIF
        NEXT
    ELSE
        FOREACH VAR propName IN FoxEmbeddedSQL.CollectObjectPropertyNames(oValues)
            VAR pos := targetRdd:FieldIndex(propName)
            IF pos > 0
                values[pos] := IVarGet(oValues, propName)
            ENDIF
        NEXT
    ENDIF
    FoxEmbeddedSQL.AppendSingleRow(targetRdd, values)
    RETURN Used()

FUNCTION __SqlInsertFromArray(sTable AS STRING, aValues AS ARRAY) AS LOGIC
    // Supports 1D arrays, multi-dimensional __FoxArray, and nested 2D arrays.
    IF aValues == NULL_ARRAY
        THROW Error{"INSERT FROM ARRAY requires a non-null array"}
    ENDIF
    USING VAR areaScope := SqlWorkAreaScope.Capture()
    VAR targetRdd := FoxEmbeddedSQL.OpenInsertTarget(sTable)
    IF targetRdd == NULL
        RETURN FALSE
    ENDIF
    LOCAL fieldCount := targetRdd:FieldCount AS LONG
    LOCAL insertedCount := 0 AS LONG

    TRY
        VAR matrix := aValues ASTYPE __FoxArray
        VAR rectangular := matrix != NULL .AND. matrix:MultiDimensional
        VAR nested := !rectangular .AND. ALen(aValues) > 0 .AND. IsArray(aValues[1])
        VAR converted := OBJECT[]{fieldCount}
        VAR rows := IIF(rectangular, matrix:Rows, IIF(nested, (INT)ALen(aValues), 1))
        FOR LOCAL row := 1 AS INT TO rows
            LOCAL values := aValues AS ARRAY
            IF nested
                VAR element := aValues[(DWORD)row]
                IF !IsArray(element)
                    THROW Error{__VfpStr(VFPErrors.VFP_MULTI_DIM_EXPECTED, nameof(aValues))}
                ENDIF
                values := (ARRAY)element
            ENDIF
            VAR count := Math.Min(fieldCount, IIF(rectangular, matrix:Columns, (INT)ALen(values)))
            insertedCount++
            FOR LOCAL col := 1 AS INT TO count
                VAR value := IIF(rectangular, matrix[row, col], values[(DWORD)col])
                converted[col] := FoxEmbeddedSQL.BatchInsertValue(targetRdd:GetField(col), value)
            NEXT
            FoxEmbeddedSQL.AppendArrayRow(targetRdd, converted, count)
        NEXT
    CATCH ex AS Exception
        // NULL rejection counts only completed rows. Key and CHECK failures count the attempt.
        IF insertedCount > 0
            FoxEmbeddedSQL.PositionRejectedInsert(targetRdd, ex)
            VAR rejectedNull := ex IS Error VAR err .AND. err:SubCode == 1581u
            FoxEmbeddedSQL.SetSqlTally(IIF(rejectedNull, insertedCount - 1, insertedCount))
        ENDIF
        THROW
    END TRY
    FoxEmbeddedSQL.SetSqlTally(insertedCount)
    RETURN Used()

FUNCTION __SqlInsertValues(sTable AS STRING, aFields AS ARRAY, aValues AS ARRAY) AS LOGIC
    USING VAR areaScope := SqlWorkAreaScope.Capture()
    USING VAR previousTally := SqlDmlTally.Capture()
    VAR targetRdd := FoxEmbeddedSQL.OpenInsertTarget(sTable)
    IF targetRdd == NULL
        RETURN FALSE
    ENDIF
    VAR columns := FoxEmbeddedSQL.BindInsertColumns(targetRdd, aFields)
    VAR count := columns:Length
    IF ALen(aValues) != count
        VAR tooFew := ALen(aValues) < count
        THROW FoxEmbeddedSQL.InsertError(IIF(tooFew, 94u, 1230u), ;
            IIF(tooFew, "Not enough", "Too many") + " values specified for INSERT INTO " + sTable)
    ENDIF
    // VFP validates only the last assignment to a repeated column.
    VAR values := Dictionary<INT,USUAL>{count}
    FOR LOCAL i := 1 AS INT TO count
        values[columns[i]:Key] := aValues[(DWORD)i]
    NEXT
    FoxEmbeddedSQL.AppendSingleRow(targetRdd, values)
    RETURN TRUE

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlInsertFromSQL(cUdc AS STRING, sTable AS STRING, aFields AS ARRAY, sSelect AS STRING) AS LOGIC
    USING VAR areaScope := SqlWorkAreaScope.Capture()
    LOCAL resultAlias := "" AS STRING
    VAR sourceCursor := SqlOwnedCursor{}
    // Preserve both previous counters until a result count or insert count applies.
    LOCAL tally := -1 AS LONG

    VAR previousTally := SqlDmlTally.Capture()
    TRY
        VAR selectContext := FoxEmbeddedSQL.ParseSqlSelect(sSelect)
        IF selectContext == NULL
            THROW Error{"Invalid SELECT clause in INSERT command: " + sSelect}
        ENDIF

        // Resolve names before evaluating the source, then run SELECT in the caller's area.
        USING VAR checkedReads := DbStatementReads.BeginCheckedReads()
        VAR targetRdd := FoxEmbeddedSQL.OpenInsertTarget(sTable)
        IF targetRdd == NULL
            THROW Error{"Could not open INSERT target: " + sTable}
        ENDIF
        VAR targetAlias := targetRdd:Alias
        areaScope:Restore()
        VAR columns := FoxEmbeddedSQL.BindInsertColumns(targetRdd, aFields, TRUE)
        resultAlias := SqlTemporaryNames.NewAlias("SQLINSERT")
        selectContext:TargetCursor := resultAlias
        FoxEmbeddedSQL.ExecuteInsertSource(selectContext)
        VAR resultRdd := SqlWorkarea.TryGetRdd(resultAlias)
        IF resultRdd == NULL
            THROW Error{"INSERT SELECT did not produce a result cursor"}
        ENDIF
        sourceCursor := SqlOwnedCursor{resultRdd}

        LOCAL resultColumnCount := resultRdd:FieldCount AS LONG
        LOCAL rowCount := (LONG)resultRdd:RecCount AS LONG
        IF resultColumnCount != columns:Length
            tally := rowCount
            THROW FoxEmbeddedSQL.InsertError(2119u, "The number of SELECT values doesn't match the number of INSERT columns")
        ENDIF

        // A source expression can close or replace the bound target.
        IF !Object.ReferenceEquals(SqlWorkarea.TryGetRdd(targetAlias), targetRdd)
            THROW Error{"INSERT target changed during SELECT: " + sTable}
        ENDIF
        SqlWorkarea.SelectAreaFast(targetRdd:Area)
        VAR suppliedMask := FoxEmbeddedSQL.BuildSuppliedFieldMask(targetRdd:FieldCount, columns)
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
                    VAR value := FoxEmbeddedSQL.BatchInsertValue(fieldInfo, USUAL{resultRdd:GetValue(columnIndex)}, sourceFields[columnIndex])
                    values[columnIndex] := FoxEmbeddedSQL.CheckInsertNull(fieldInfo, value)
                NEXT

                FoxEmbeddedSQL.AppendInsertRow(targetRdd, suppliedPredicate, { =>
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
    FINALLY
        IF tally >= 0
            FoxEmbeddedSQL.SetSqlTally(tally)
        ELSE
            previousTally:Restore()
        ENDIF
        sourceCursor:Close()
    END TRY

BEGIN NAMESPACE XSharp.VFP

PARTIAL STATIC CLASS FoxEmbeddedSQL

    // SELECT restores source positions, but navigation can clear FOUND(). The target
    // can itself be a source, so restore the flags before starting the append phase.
    INTERNAL STATIC METHOD ExecuteInsertSource(query AS FoxSelectContext) AS VOID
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

    // Keep an automatically opened table available under its resolved alias.
    INTERNAL STATIC METHOD OpenInsertTarget(tableSpec AS STRING) AS IRdd
        IF !SqlDatabaseAdapter.OpenTable(tableSpec, FALSE, OUT VAR resolvedAlias)
            RETURN NULL
        ENDIF
        RETURN SqlWorkarea.GetRddRequired(resolvedAlias, "INSERT target")

    INTERNAL STATIC METHOD BuildSuppliedFieldMask(fieldCount AS INT, columns AS KeyValuePair<INT,RddFieldInfo>[]) AS LOGIC[]
        VAR mask := LOGIC[]{fieldCount}
        FOR LOCAL i := 1 AS INT TO columns:Length
            LOCAL pos := columns[i]:Key AS INT
            IF pos >= 1 .AND. pos <= fieldCount
                mask[pos] := TRUE
            ENDIF
        NEXT
        RETURN mask

    INTERNAL STATIC METHOD BindInsertColumns(targetRdd AS IRdd, fields AS ARRAY, resolveNames := FALSE AS LOGIC) AS KeyValuePair<INT,RddFieldInfo>[]
        VAR explicitCount := (INT)ALen(fields)
        VAR count := IIF(explicitCount > 0, explicitCount, targetRdd:FieldCount)
        VAR columns := KeyValuePair<INT,RddFieldInfo>[]{count}
        FOR LOCAL i := 1 AS INT TO count
            LOCAL position := i AS INT
            IF explicitCount > 0
                LOCAL name := (STRING)fields[(DWORD)i] AS STRING
                IF resolveNames
                    name := __SqlResolveName(name)
                ENDIF
                position := targetRdd:FieldIndex(name)
                IF position == 0
                    THROW InsertError(12u, "INSERT target column not found: " + name)
                ENDIF
            ENDIF
            columns[i] := KeyValuePair<INT,RddFieldInfo>{position, targetRdd:GetField(position)}
        NEXT
        RETURN columns

    INTERNAL STATIC METHOD InsertError(code AS DWORD, message AS STRING) AS Error
        VAR failure := Error{message}
        failure:SubCode := code
        RETURN failure

    INTERNAL STATIC METHOD AppendSingleRow(rdd AS IRdd, values AS Dictionary<INT,USUAL>) AS VOID
        CheckWriteTarget(rdd)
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
                    converted[pos] := SingleAssignmentValue(rdd:GetField(pos), raw)
                ENDIF
            NEXT
        CATCH ex AS Error WHEN ex:SubCode == 9u .OR. ex:SubCode == 1581u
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
                THROW InsertError(9u, "Data type mismatch for " + fieldInfo:Name)
            ENDIF
            IF fieldInfo:FieldType == DbFieldType.Blob .OR. (fieldInfo:FieldType == DbFieldType.Memo .AND. fieldInfo:IsBinary)
                RETURN IIF(bytes != NULL, bytes, RuntimeState.WinEncoding:GetBytes(value:ToString()))
            ENDIF
            RETURN IIF(bytes != NULL, RuntimeState.WinEncoding:GetString(bytes), value:ToString())
        END SWITCH
        IF !compatible
            THROW InsertError(9u, "Data type mismatch for " + fieldInfo:Name)
        ENDIF
        RETURN (OBJECT)ConvertForField(fieldInfo, value)

    INTERNAL STATIC METHOD PositionRejectedInsert(rdd AS IRdd, failure AS Exception) AS VOID
        TRY
            CheckWriteTarget(rdd)
            SqlWorkarea.GoToChecked(rdd, 0)
        CATCH cleanup AS Exception
            THROW AggregateException{"INSERT rejection and positioning failed", failure, cleanup}
        END TRY
        RETURN

    PRIVATE STATIC METHOD FinishInsert(rdd AS IRdd, ok AS LOGIC, singleRow AS LOGIC) AS VOID
        IF !ok
            VAR failure := RuntimeState.LastRddError
            IF singleRow .AND. failure IS Error VAR err .AND. ;
                    (err:SubCode == 9u .OR. err:SubCode == 1581u .OR. err:SubCode == 1884u .OR. ;
                    err:SubCode == 1582u .OR. err:SubCode == 1583u)
                PositionRejectedInsert(rdd, failure)
                RuntimeState.LastRddError := failure
            ENDIF
            SqlWorkarea.ThrowRddError("DbAppend", rdd:Alias)
        ENDIF
        IF rdd:Shared .AND. !rdd:UnLock(rdd:RecNo)
            SqlWorkarea.ThrowRddError("Unlock INSERT", rdd:Alias)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD AppendInsertRow(rdd AS IRdd, supplied AS System.Predicate<INT>, assignments AS System.Action, ;
            singleRow := FALSE AS LOGIC) AS VOID
        CheckWriteTarget(rdd)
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
        CATCH failure AS Exception
            writeFailure := failure
            THROW
        FINALLY
            IF rdd:Shared
                UnlockWrittenRecord(rdd, appended, writeFailure)
            ENDIF
        END TRY
        RETURN

    INTERNAL STATIC METHOD CheckInsertNull(fieldInfo AS RddFieldInfo, value AS OBJECT) AS OBJECT
        IF value == NULL .AND. !fieldInfo:IsNullable
            THROW InsertError(1581u, "Field does not accept NULL values: " + fieldInfo:Name)
        ENDIF
        RETURN value

    INTERNAL STATIC METHOD BatchInsertValue(fieldInfo AS RddFieldInfo, value AS USUAL, ;
            source := NULL AS RddFieldInfo) AS OBJECT
        IF value:IsNull .OR. IsNil(value)
            RETURN NULL
        ENDIF
        VAR sourceType := IIF(source == NULL, DbFieldType.Unknown, source:FieldType)
        VAR target := fieldInfo:FieldType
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
                VAR stamp := ParseInsertDate(BatchInsertText(value, sourceType), target == DbFieldType.DateTime)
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
        CheckWriteTarget(rdd)
        LOCAL supplied := { pos => pos <= count } AS Predicate<INT>
        IF rdd IS IVfpValidatedAppend VAR staged
            // FROM ARRAY checks NULL after AUTOINC reservation, in field order.
            RuntimeState.LastRddError := NULL
            VAR ok := staged:AppendValidatedValues(supplied, { pos => CheckInsertNull(rdd:GetField(pos), values[pos]) })
            FinishInsert(rdd, ok, FALSE)
            RETURN
        ENDIF
        FOR LOCAL pos := 1 AS INT TO count
            CheckInsertNull(rdd:GetField(pos), values[pos])
        NEXT
        AppendInsertRow(rdd, supplied, { =>
            FOR LOCAL pos := 1 AS INT TO count
                SqlWorkarea.PutValueChecked(rdd, pos, values[pos])
            NEXT
        })
        RETURN

    INTERNAL STATIC METHOD CollectObjectPropertyNames(oValues AS OBJECT) AS List<STRING>
        VAR names := List<STRING>{}
        VAR seen := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        IF oValues IS XSharp.IDynamicProperties VAR dynamicProperties
            AddObjectMemberNames(dynamicProperties:GetPropertyNames():Select({name => name:ToUpper()}), seen, names)
        ENDIF
        AddObjectMemberNames(OOPHelpers.IVarNames(oValues:GetType()), seen, names)
        RETURN names

    PRIVATE STATIC METHOD AddObjectMemberNames(members AS IEnumerable<STRING>, seen AS HashSet<STRING>, ;
        names AS List<STRING>) AS VOID
        IF members == NULL
            RETURN
        ENDIF
        FOREACH VAR name IN members
            IF !String.IsNullOrEmpty(name) .AND. seen:Add(name)
                names:Add(name)
            ENDIF
        NEXT
        RETURN

    STATIC METHOD TryGetInsertMemVar(field AS RddFieldInfo, value OUT USUAL) AS LOGIC
        IF !String.IsNullOrEmpty(field:Alias) .AND. XSharp.MemVar.TryGet(field:Alias, OUT value)
            RETURN !IsNil(value)
        ENDIF
        RETURN XSharp.MemVar.TryGet(field:Name, OUT value) .AND. !IsNil(value)

END CLASS

END NAMESPACE
