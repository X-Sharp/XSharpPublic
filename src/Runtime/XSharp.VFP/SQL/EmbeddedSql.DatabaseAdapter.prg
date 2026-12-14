//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Text
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.VFP

/// <summary>
/// Single isolation boundary between Embedded SQL (FoxEmbeddedSQL) and the
/// embedded database / RDD / DBC catalog subsystem.
/// </summary>
INTERNAL STATIC CLASS SqlDatabaseAdapter
    INTERNAL CONST VfpDriver := "DBFVFP" AS STRING

    STATIC CONSTRUCTOR()
        DbRuleEvaluation.CompilePredicate := FoxEmbeddedSQL.CompileCheckPredicate
        RETURN

    INTERNAL STATIC METHOD EnsureRuleEvaluatorRegistered() AS VOID
        IF DbRuleEvaluation.CompilePredicate == NULL
            DbRuleEvaluation.CompilePredicate := FoxEmbeddedSQL.CompileCheckPredicate
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ToRddFields(fields AS IEnumerable<SqlFieldDefinition>) AS RddFieldInfo[]
        VAR list := List<RddFieldInfo>{}
        LOCAL nullableCount := 0 AS INT
        LOCAL hasNullFlags := FALSE AS LOGIC
        FOREACH VAR field IN fields
            VAR rddField := RddFieldInfo{field:Name, field:Descriptor, field:Width, field:Decimals}
            rddField:Flags := field:Flags
            IF !String.IsNullOrEmpty(field:Alias)
                rddField:Alias := field:Alias
            ENDIF
            IF rddField:IsNullable .OR. rddField:NeedsNullColumn
                nullableCount++
            ENDIF
            IF rddField:FieldType == DbFieldType.NullFlags
                hasNullFlags := TRUE
            ENDIF
            list:Add(rddField)
        NEXT
        IF nullableCount > 0 .AND. !hasNullFlags
            list:Add(RddFieldInfo{"_NullFlags", "0", (nullableCount + 7) / 8, 0})
        ENDIF
        RETURN list:ToArray()

    INTERNAL STATIC METHOD CreateTableFile(filePath AS STRING, fields AS IEnumerable<SqlFieldDefinition>, ;
        openInNewArea AS LOGIC, aliasName AS STRING, keepOpen := TRUE AS LOGIC, codePage := -1 AS INT) AS LOGIC
        EnsureRuleEvaluatorRegistered()
        VAR rddFields := ToRddFields(fields)
        RETURN CoreDb.Create(filePath, rddFields, VfpDriver, openInNewArea, aliasName, "", keepOpen, FALSE, codePage)

    INTERNAL STATIC METHOD CreateTemporaryCursor(fields AS IEnumerable<SqlFieldDefinition>, ;
        openInNewArea AS LOGIC, aliasName AS STRING, tempPath OUT STRING) AS IRdd
        tempPath := SqlTemporaryNames.NewTemporaryPath("", ".dbf")
        IF !CreateTableFile(tempPath, fields, openInNewArea, aliasName, TRUE)
            SqlTableFiles.DeleteTableFiles(tempPath)
            THROW Error{"Could not create result cursor: " + aliasName}
        ENDIF
        VAR rdd := SqlWorkarea.GetRddRequired(aliasName, "temporary SQL cursor")
        rdd:Info(DBI_ISTEMPORARY, TRUE)
        RETURN rdd

    INTERNAL STATIC METHOD ReopenCursorReadOnly(aliasName AS STRING, schema AS SqlFieldDefinition[]) AS IRdd
        VAR cursorRdd := SqlWorkarea.GetRddRequired(aliasName, "SELECT read-only cursor")
        LOCAL cursorArea := cursorRdd:Area AS DWORD
        LOCAL cursorPath := (STRING)cursorRdd:Info(DBI_FULLPATH, NULL) AS STRING
        // Temporarily clear delete-on-close so the backing file survives close/reopen.
        cursorRdd:Info(DBI_ISTEMPORARY, FALSE)
        SqlTableFiles.CloseOwned(cursorRdd)
        TRY
            IF cursorArea > 0
                FoxEmbeddedSQL.SelectVacatedArea(cursorArea)
            ENDIF
            IF !DbUseArea(cursorArea == 0, VfpDriver, cursorPath, aliasName, TRUE, TRUE)
                THROW Error{"Could not reopen SELECT cursor as read-only: " + aliasName}
            ENDIF
            VAR reopened := SqlWorkarea.GetRddRequired(aliasName, "reopened SELECT cursor")
            reopened:Info(DBI_ISTEMPORARY, TRUE)
            FoxEmbeddedSQL.ApplyCursorFieldNames(reopened, schema)
            RETURN reopened
        CATCH
            SqlTableFiles.CloseAndDeleteCursor(aliasName, cursorPath)
            THROW
        END TRY

    INTERNAL STATIC METHOD CaptureFieldSnapshot(rdd AS IRdd) AS RddFieldInfo[]
        IF rdd == NULL
            RETURN NULL
        ENDIF
        LOCAL count := rdd:FieldCount AS INT
        VAR fields := RddFieldInfo[]{count}
        FOR LOCAL index := 1 AS INT TO count
            fields[index] := rdd:GetField(index)
        NEXT
        RETURN fields

    INTERNAL STATIC METHOD ApplyRestoredFieldMetadata(targetRdd AS IRdd, oldFields AS RddFieldInfo[], ;
        wasTemporary AS LOGIC, addedColumnName := NULL AS STRING, addedColumnCaption := NULL AS STRING, ;
        addedColumnProperties := NULL AS DatabasePropertyCollection, ;
        alteredColumnName := NULL AS STRING, alteredColumnCaption := NULL AS STRING, ;
        alteredColumnProperties := NULL AS DatabasePropertyCollection) AS VOID
        IF targetRdd == NULL
            RETURN
        ENDIF
        FOR LOCAL pos := 1 AS INT TO targetRdd:FieldCount
            VAR field := targetRdd:GetField(pos)
            IF field == NULL
                LOOP
            ENDIF
            LOCAL oldField := NULL AS RddFieldInfo
            IF oldFields != NULL
                FOREACH VAR candidate IN oldFields
                    IF candidate != NULL .AND. String.Equals(candidate:Name, field:Name, StringComparison.OrdinalIgnoreCase)
                        oldField := candidate
                        EXIT
                    ENDIF
                NEXT
            ENDIF
            IF oldField != NULL
                field:Caption := oldField:Caption
                IF wasTemporary .AND. oldField:HasProperties
                    field:Properties := oldField:Properties
                ENDIF
            ENDIF
            IF !String.IsNullOrEmpty(addedColumnName) .AND. ;
               String.Equals(field:Name, addedColumnName, StringComparison.OrdinalIgnoreCase)
                IF !String.IsNullOrEmpty(addedColumnCaption)
                    field:Caption := addedColumnCaption
                ENDIF
                IF wasTemporary .AND. addedColumnProperties != NULL
                    field:Properties := addedColumnProperties
                ENDIF
            ELSEIF !String.IsNullOrEmpty(alteredColumnName) .AND. ;
                   String.Equals(field:Name, alteredColumnName, StringComparison.OrdinalIgnoreCase)
                IF !String.IsNullOrEmpty(alteredColumnCaption)
                    field:Caption := alteredColumnCaption
                ENDIF
                IF wasTemporary .AND. alteredColumnProperties != NULL
                    field:Properties := alteredColumnProperties
                ENDIF
            ENDIF
        NEXT
        RETURN

    INTERNAL STATIC METHOD GetLinkedCatalogPath(rdd AS IRdd) AS STRING
        IF rdd IS IDbCatalogLink VAR catalogLink
            RETURN catalogLink:CatalogName
        ENDIF
        RETURN ""

    INTERNAL STATIC METHOD WriteRelativeBacklink(rdd AS IRdd, catalogPath AS STRING) AS VOID
        IF !(rdd IS IDbCatalogLink VAR catalogLink)
            THROW Error{"Table driver does not support database catalog backlinks"}
        ENDIF
        catalogLink:WriteRelativeBacklink(catalogPath)
        IF !rdd:Flush()
            THROW Error{"Could not flush the table database backlink"}
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ClearBacklink(rdd AS IRdd) AS VOID
        IF !(rdd IS IDbCatalogLink VAR catalogLink)
            THROW Error{"Table driver does not support clearing database catalog backlinks"}
        ENDIF
        catalogLink:ClearBacklink()
        IF !rdd:Flush()
            THROW Error{"Could not flush the detached table backlink"}
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ThrowIfTargetInTransaction(commandName AS STRING, targetDbc AS DbcDatabase, ;
        tablePath AS STRING, openAlias := "" AS STRING) AS VOID
        IF DbTransactionManager.CurrentLevel <= 0
            RETURN
        ENDIF
        IF targetDbc != NULL_OBJECT
            DbTransactionManager.ThrowIfInTransaction(commandName)
        ENDIF
        IF !String.IsNullOrEmpty(openAlias)
            VAR openRdd := MatchingArea(openAlias, tablePath)
            IF openRdd != NULL .AND. DbTransactionManager.IsRddTransactable(openRdd)
                DbTransactionManager.ThrowIfInTransaction(commandName)
            ENDIF
        ENDIF
        IF !String.IsNullOrEmpty(tablePath) .AND. DbTransactionManager.IsPathTransactable(tablePath)
            DbTransactionManager.ThrowIfInTransaction(commandName)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD DeriveAliasFromSpec(tableSpec AS STRING) AS STRING
        LOCAL trimmed := AllTrim(tableSpec) AS STRING
        IF String.IsNullOrEmpty(trimmed)
            RETURN ""
        ENDIF
        LOCAL bangIndex := trimmed:IndexOf(c'!') AS INT
        IF bangIndex >= 0 .AND. bangIndex + 1 < trimmed:Length
            trimmed := trimmed:Substring(bangIndex + 1):Trim()
        ENDIF
        LOCAL baseName := Path.GetFileNameWithoutExtension(trimmed) AS STRING
        IF String.IsNullOrEmpty(baseName)
            RETURN ""
        ENDIF
        VAR sb := StringBuilder{baseName:Length}
        FOREACH VAR ch IN baseName
            IF Char.IsLetterOrDigit(ch) .OR. ch == c'_'
                sb:Append(ch)
            ELSE
                sb:Append(c'_')
            ENDIF
        NEXT
        IF sb:Length == 0 .OR. Char.IsDigit(sb[0])
            sb:Insert(0, c'_')
        ENDIF
        RETURN sb:ToString()

    INTERNAL STATIC METHOD IsFilePathSpec(tableSpec AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(tableSpec)
            RETURN FALSE
        ENDIF
        RETURN tableSpec:IndexOf(Path.DirectorySeparatorChar) >= 0 .OR. ;
               tableSpec:IndexOf(Path.AltDirectorySeparatorChar) >= 0 .OR. ;
               tableSpec:IndexOf(c':') >= 0 .OR. ;
               tableSpec:IndexOf(c'.') >= 0

    INTERNAL STATIC METHOD MatchingArea(aliasName AS STRING, path AS STRING) AS IRdd
        VAR rdd := SqlWorkarea.TryGetRdd(aliasName)
        IF rdd != NULL
            VAR actual := (STRING)rdd:Info(DBI_FULLPATH, NULL)
            IF !String.IsNullOrEmpty(actual) .AND. String.Equals(Path.GetFullPath(actual), Path.GetFullPath(path), StringComparison.OrdinalIgnoreCase)
                RETURN rdd
            ENDIF
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD FindOpenTable(path AS STRING) AS IRdd
        FOREACH VAR aliasName IN RuntimeState.Workareas:OpenAliases:Keys
            VAR rdd := MatchingArea(aliasName, path)
            IF rdd != NULL
                RETURN rdd
            ENDIF
        NEXT
        RETURN NULL

    INTERNAL STATIC METHOD DestinationAlias(aliasName AS STRING, path AS STRING) AS STRING
        IF Used(aliasName) .AND. MatchingArea(aliasName, path) == NULL
            RETURN SqlTemporaryNames.NewAlias("SQLTBL")
        ENDIF
        RETURN aliasName

    INTERNAL STATIC METHOD CheckRegistration(path AS STRING, allowed AS DbcTable) AS VOID
        LOCAL owner := NULL AS DbcDatabase
        FOREACH VAR database IN DbcManager.Databases
            VAR registered := FindRegistrationByPath(database, path)
            IF registered != NULL .AND. !Object.ReferenceEquals(registered, allowed)
                THROW Error{"Table belongs to another database registration: " + path}
            ENDIF
            IF registered != NULL
                owner := database
            ENDIF
        NEXT
        IF !File.Exists(path)
            RETURN
        ENDIF

        // A closed catalog is absent from Databases. Inspect the backlink before replacing its DBF.
        VAR openTable := FindOpenTable(path)
        IF openTable != NULL
            ValidateLink(openTable, owner)
            RETURN
        ENDIF
        USING VAR scope := SqlWorkAreaScope.Capture()
        VAR previous := DbcManager.ActiveDatabase
        LOCAL probe := NULL AS IRdd
        TRY
            VAR aliasName := SqlTemporaryNames.NewAlias("SQLCHECK")
            IF !DbUseArea(TRUE, VfpDriver, path, aliasName, TRUE, TRUE)
                VAR failure := Error{"Cannot verify table before schema change: " + path}
                failure:SubCode := 1705u
                THROW failure
            ENDIF
            probe := SqlWorkarea.GetRddRequired(aliasName, "schema check")
            ValidateLink(probe, owner)
        CATCH failure AS RddError WHEN failure:GetBaseException() IS IOException
            THROW failure:GetBaseException()
        FINALLY
            DbcManager.Activate(previous)
            SqlTableFiles.CloseOwned(probe)
        END TRY
        RETURN

    PRIVATE STATIC METHOD ValidateLink(rdd AS IRdd, owner AS DbcDatabase) AS VOID
        VAR link := GetLinkedCatalogPath(rdd)
        IF IIF(owner == NULL, !String.IsNullOrEmpty(link), String.IsNullOrEmpty(link) .OR. ;
                !String.Equals(Path.GetFullPath(link), Path.GetFullPath(owner:FileName), StringComparison.OrdinalIgnoreCase))
            THROW Error{"Unexpected database backlink for " + rdd:Alias}
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ResolveDatabaseOrOpen(databaseSpec AS STRING, openedDatabase OUT LOGIC) AS DbcDatabase
        openedDatabase := FALSE
        LOCAL trimmed := AllTrim(databaseSpec) AS STRING
        IF String.IsNullOrEmpty(trimmed)
            THROW Error{"Database name is required"}
        ENDIF
        LOCAL dbAlias := Path.GetFileNameWithoutExtension(trimmed) AS STRING
        LOCAL dbPath := SqlTableFiles.ResolveDatabasePath(trimmed) AS STRING
        LOCAL targetDbc := IIF(IsFilePathSpec(trimmed), NULL, DbcManager.FindDatabaseByName(dbAlias)) AS DbcDatabase
        IF targetDbc == NULL_OBJECT
            targetDbc := DbcManager.FindDatabase(dbPath)
        ENDIF
        IF targetDbc == NULL_OBJECT
            IF !File.Exists(dbPath)
                VAR missing := Error{"Database not found: " + databaseSpec}
                missing:SubCode := 1u
                THROW missing
            ENDIF
            IF !DbcManager.Open(dbPath, !DbSchemaChange.Enabled, FALSE, FALSE)
                THROW Error{"Could not open database: " + databaseSpec}
            ENDIF
            openedDatabase := TRUE
            targetDbc := DbcManager.FindDatabase(dbPath)
            IF targetDbc == NULL_OBJECT
                THROW Error{"Could not locate opened database: " + databaseSpec}
            ENDIF
        ENDIF
        RETURN targetDbc

    INTERNAL STATIC METHOD ResolveSourceSpec(tableSpec AS STRING, openPath OUT STRING, targetAlias OUT STRING) AS VOID
        LOCAL trimmed := AllTrim(tableSpec) AS STRING
        openPath := trimmed
        targetAlias := trimmed

        // 1. Database!Table specification
        LOCAL bangIndex := trimmed:IndexOf(c'!') AS INT
        IF bangIndex > 0 .AND. bangIndex + 1 < trimmed:Length
            LOCAL dbPart := trimmed:Substring(0, bangIndex):Trim() AS STRING
            LOCAL tblPart := trimmed:Substring(bangIndex + 1):Trim() AS STRING
            VAR previous := DbcManager.ActiveDatabase
            LOCAL database AS DbcDatabase
            TRY
                database := ResolveDatabaseOrOpen(dbPart, OUT VAR _)
            FINALLY
                DbcManager.Activate(previous)
            END TRY
            VAR dbcTable := database:FindTable(tblPart)
            IF dbcTable == NULL
                THROW Error{"Table not found: " + trimmed}
            ENDIF
            openPath := DbcManager.ResolveTablePath(database, dbcTable, tblPart)
            targetAlias := DeriveAliasFromSpec(tblPart)
        ELSEIF !IsFilePathSpec(trimmed)
            // 2. Active DBC logical table name (handles OBJECTNAME != filename and DBC-directory paths)
            VAR activeDbc := DbcManager.ActiveDatabase
            IF activeDbc != NULL_OBJECT
                VAR dbcTable := activeDbc:FindTable(trimmed)
                IF dbcTable != NULL_OBJECT
                    openPath := DbcManager.ResolveTablePath(activeDbc, dbcTable, trimmed)
                ENDIF
            ENDIF
        ELSE
            // 3. Explicit path or .dbf filename
            openPath := SqlTableFiles.ResolveTablePath(trimmed)
            targetAlias := DeriveAliasFromSpec(trimmed)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD OpenTable(tableSpec AS STRING, forReadOnly := FALSE AS LOGIC) AS LOGIC
        RETURN OpenTable(tableSpec, forReadOnly, OUT VAR _)

    INTERNAL STATIC METHOD OpenTable(tableSpec AS STRING, forReadOnly AS LOGIC, resolvedAlias OUT STRING) AS LOGIC
        RETURN OpenTable(tableSpec, forReadOnly, OUT resolvedAlias, OUT VAR _)

    INTERNAL STATIC METHOD OpenTable(tableSpec AS STRING, forReadOnly AS LOGIC, resolvedAlias OUT STRING, opened OUT LOGIC) AS LOGIC
        opened := FALSE
        EnsureRuleEvaluatorRegistered()
        resolvedAlias := AllTrim(tableSpec)
        IF String.IsNullOrEmpty(resolvedAlias)
            RETURN FALSE
        ENDIF
        IF Used(resolvedAlias)
            RETURN DbSelectArea(resolvedAlias)
        ENDIF

        ResolveSourceSpec(resolvedAlias, OUT VAR openPath, OUT VAR targetAlias)

        IF String.IsNullOrEmpty(targetAlias)
            RETURN FALSE
        ENDIF

        IF Used(targetAlias)
            VAR path := SqlTableFiles.ResolveTablePath(openPath)
            VAR existing := MatchingArea(targetAlias, path)
            IF existing == NULL
                IF !IsFilePathSpec(tableSpec) .AND. !tableSpec:Contains("!")
                    RETURN FALSE
                ENDIF
                // Repeated writes must reuse the alias chosen on the first collision.
                existing := FindOpenTable(path)
            ENDIF
            IF existing != NULL
                resolvedAlias := existing:Alias
                SqlWorkarea.SelectAreaFast(existing:Area)
                RETURN TRUE
            ENDIF
            targetAlias := SqlTemporaryNames.NewAlias("SQLSRC")
        ENDIF

        resolvedAlias := targetAlias
        opened := DbUseArea(TRUE, VfpDriver, openPath, targetAlias, TRUE, forReadOnly)
        RETURN opened .AND. Used(targetAlias)

    INTERNAL STATIC METHOD CompileRuleValue(rdd AS IRdd, expression AS STRING) AS ICodeblock
        IF String.IsNullOrWhiteSpace(expression)
            RETURN NULL
        ENDIF
        VAR block := rdd:Compile(expression)
        IF block == NULL
            THROW Error{"Invalid DEFAULT or ERROR expression: " + expression}
        ENDIF
        RETURN block

    /// <summary>
    /// Copies rows between two DBFVFP tables during schema mutation while preserving
    /// soft-deleted record flags, existing AUTOINC values/counters, and type conversions.
    /// </summary>
    INTERNAL STATIC METHOD CopyTableRowsPreservingDeleted(sourcePath AS STRING, targetPath AS STRING, ;
        targetAlias AS STRING, change AS SqlSchemaChange, index AS INT) AS VOID
        VAR table := change:Command
        VAR column := table:ColumnInfo
        VAR added := table:Mode == FoxAlterMode.AddColumn
        VAR targetFields := change:Fields
        VAR sourceAlias := SqlTemporaryNames.NewAlias("SQLSRC")
        LOCAL sourceOpened := FALSE AS LOGIC
        LOCAL targetOpened := FALSE AS LOGIC
        LOCAL savedDeleted := SetDeleted() AS LOGIC
        LOCAL savedAutoOrder := RuntimeState.AutoOrder AS LONG
        TRY
            SetDeleted(FALSE)
            RuntimeState.AutoOrder := 0
            IF !DbUseArea(TRUE, VfpDriver, sourcePath, sourceAlias, FALSE, TRUE)
                THROW Error{"Could not open original table while altering schema: " + sourcePath}
            ENDIF
            sourceOpened := TRUE
            IF !DbUseArea(TRUE, VfpDriver, targetPath, targetAlias, FALSE, FALSE)
                THROW Error{"Could not open staged table while altering schema: " + targetPath}
            ENDIF
            targetOpened := TRUE

            VAR sourceRdd := SqlWorkarea.GetRddRequired(sourceAlias, "ALTER TABLE source")
            VAR targetRdd := SqlWorkarea.GetRddRequired(targetAlias, "ALTER TABLE stage")

            FoxEmbeddedSQL.ApplyCursorFieldNames(targetRdd, targetFields)
            VAR predicate := FoxEmbeddedSQL.CompileDeclaredCheck(column:RuleExpression)
            VAR message := CompileRuleValue(targetRdd, column:RuleText)
            VAR initial := CompileRuleValue(targetRdd, column:DefaultValue)
            LOCAL targetCount := targetRdd:FieldCount AS INT
            VAR sourcePosMap := INT[]{targetCount}
            VAR targetFieldInfos := RddFieldInfo[]{targetCount}
            VAR autoIncFlags := LOGIC[]{targetCount}
            VAR savedAutoIncMeta := List<Tuple<INT, INT, INT>>{}
            FOR LOCAL tPos := 1 AS INT TO targetCount
                VAR tInfo := targetRdd:GetField(tPos)
                targetFieldInfos[tPos] := tInfo
                autoIncFlags[tPos] := tInfo != NULL .AND. tInfo:Flags:HasFlag(DBFFieldFlags.AutoIncrement)
                LOCAL sPos := 0 AS INT
                IF !(added .AND. tPos == targetCount)
                    // ADD appends, DROP shifts the suffix, and all other modes
                    // preserve ordinals even when physical and logical names collide.
                    sPos := IIF(table:Mode == FoxAlterMode.DropColumn .AND. tPos >= index, tPos + 1, tPos)
                ENDIF
                sourcePosMap[tPos] := sPos

                IF autoIncFlags[tPos]
                    IF column:IsAutoIncrement .AND. (sPos == 0 .OR. tPos == index)
                        savedAutoIncMeta:Add(Tuple.Create(tPos, column:NextValue, column:StepValue))
                    ELSEIF sPos > 0
                        VAR srcCounter := Convert.ToInt32(sourceRdd:FieldInfo(sPos, DBS_COUNTER, NULL))
                        VAR srcStep := Convert.ToInt32(sourceRdd:FieldInfo(sPos, DBS_STEP, NULL))
                        savedAutoIncMeta:Add(Tuple.Create(tPos, srcCounter, srcStep))
                        // Use safe seed during copy so existing rows cannot trigger premature overflow
                        targetRdd:FieldInfo(tPos, DBS_COUNTER, 1)
                        targetRdd:FieldInfo(tPos, DBS_STEP, 1)
                    ENDIF
                ENDIF
            NEXT

            LOCAL totalRecords := (LONG)sourceRdd:RecCount AS LONG
            FOR LOCAL recNo := 1 AS LONG TO totalRecords
                IF recNo == 2
                    SqlTableFileSwap.Check("alter.partial", sourcePath)
                ENDIF
                SqlWorkarea.GoToChecked(sourceRdd, (DWORD)recNo)
                IF sourceRdd:EoF
                    THROW RddError{"Unexpected end of ALTER source: " + sourceAlias}
                ENDIF
                LOCAL wasDeleted := sourceRdd:Deleted AS LOGIC
                SqlWorkarea.AppendChecked(targetRdd, TRUE)
                FOR LOCAL tPos := 1 AS INT TO targetCount
                    LOCAL sPos := sourcePosMap[tPos] AS INT
                    IF sPos <= 0 .OR. autoIncFlags[tPos]
                        LOOP
                    ENDIF
                    VAR rawObj := sourceRdd:GetValue(sPos)
                    IF rawObj == NULL .OR. rawObj == DBNull.Value
                        IF targetFieldInfos[tPos]:IsNullable
                            SqlWorkarea.PutValueChecked(targetRdd, tPos, NULL)
                        ENDIF
                    ELSE
                        VAR converted := FoxEmbeddedSQL.ConvertForField(targetFieldInfos[tPos], USUAL{rawObj})
                        SqlWorkarea.PutValueChecked(targetRdd, tPos, IIF(converted:IsNull, NULL, (OBJECT)converted))
                    ENDIF
                NEXT
                IF savedAutoIncMeta:Count > 0
                    // Append allocates counters. Replace those generated bytes before
                    // checking the row, then restore the real counters after the copy.
                    VAR recBytes := targetRdd:GetRec()
                    FOREACH VAR meta IN savedAutoIncMeta
                        VAR pos := meta:Item1
                        VAR sourcePos := sourcePosMap[pos]
                        LOCAL raw := IIF(sourcePos == 0, NULL, sourceRdd:GetValue(sourcePos)) AS OBJECT
                        IF sourcePos == 0 .AND. initial != NULL
                            raw := targetRdd:EvalBlock(initial)
                        ENDIF
                        VAR value := IIF(raw == NULL .OR. raw == DBNull.Value, 0, Convert.ToInt32(raw))
                        Array.Copy(BitConverter.GetBytes(value), 0, recBytes, targetFieldInfos[pos]:Offset, 4)
                    NEXT
                    IF !targetRdd:PutRec(recBytes)
                        SqlWorkarea.ThrowRddError("Copy AUTOINC", targetAlias)
                    ENDIF
                ENDIF
                IF added .AND. initial != NULL .AND. !autoIncFlags[targetCount]
                    VAR raw := targetRdd:EvalBlock(initial)
                    IF raw == NULL .OR. raw == DBNull.Value
                        SqlWorkarea.PutValueChecked(targetRdd, targetCount, NULL)
                    ELSE
                        VAR converted := FoxEmbeddedSQL.ConvertForField(targetFieldInfos[targetCount], USUAL{raw})
                        SqlWorkarea.PutValueChecked(targetRdd, targetCount, IIF(converted:IsNull, NULL, (OBJECT)converted))
                    ENDIF
                ENDIF
                IF !wasDeleted .AND. !table:NoValidate .AND. predicate != NULL
                    VAR result := predicate()
                    IF result != DBNull.Value .AND. !(result IS LOGIC VAR passed .AND. passed)
                        LOCAL reason := "Existing record violates CHECK" AS STRING
                        IF message != NULL .AND. targetRdd:EvalBlock(message) IS STRING VAR custom
                            reason := custom
                        ENDIF
                        VAR failure := Error{reason}
                        failure:SubCode := IIF(table:Mode == FoxAlterMode.AlterTable, 1583u, 1582u)
                        THROW failure
                    ENDIF
                ENDIF
                IF wasDeleted
                    IF !targetRdd:Delete()
                        SqlWorkarea.ThrowRddError("DbDelete", targetAlias)
                    ENDIF
                ENDIF
            NEXT
            SqlTableFileSwap.Check("alter.copy", sourcePath)
            FOREACH VAR meta IN savedAutoIncMeta
                targetRdd:FieldInfo(meta:Item1, DBS_COUNTER, meta:Item2)
                targetRdd:FieldInfo(meta:Item1, DBS_STEP, meta:Item3)
                IF Convert.ToInt32(targetRdd:FieldInfo(meta:Item1, DBS_COUNTER, NULL)) != meta:Item2 .OR. ;
                        Convert.ToInt32(targetRdd:FieldInfo(meta:Item1, DBS_STEP, NULL)) != meta:Item3
                    THROW Error{"Could not preserve AUTOINC metadata for " + sourcePath}
                ENDIF
            NEXT
            SqlTableFileSwap.Check("alter.flush", targetPath)
            IF !targetRdd:Flush()
                SqlWorkarea.ThrowRddError("Flush", targetAlias)
            ENDIF
        FINALLY
            TRY
                IF targetOpened
                    FoxEmbeddedSQL.CloseMutationArea(targetAlias, targetPath)
                ENDIF
            FINALLY
                TRY
                    IF sourceOpened
                        FoxEmbeddedSQL.CloseMutationArea(sourceAlias, sourcePath)
                    ENDIF
                FINALLY
                    RuntimeState.AutoOrder := savedAutoOrder
                    SetDeleted(savedDeleted)
                END TRY
            END TRY
        END TRY
        RETURN

    INTERNAL STATIC METHOD FindRegistrationByPath(database AS DbcDatabase, tablePath AS STRING) AS DbcTable
        IF database == NULL_OBJECT .OR. String.IsNullOrWhiteSpace(tablePath)
            RETURN NULL_OBJECT
        ENDIF
        LOCAL fullTarget := Path.GetFullPath(tablePath) AS STRING
        FOREACH VAR registered IN database:Tables
            VAR registeredPath := DbcManager.ResolveTablePath(database, registered, registered:ObjectName)
            IF String.Equals(Path.GetFullPath(registeredPath), fullTarget, StringComparison.OrdinalIgnoreCase)
                RETURN registered
            ENDIF
        NEXT
        RETURN NULL_OBJECT

END CLASS

END NAMESPACE
