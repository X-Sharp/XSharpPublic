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

BEGIN NAMESPACE XSharp.Data.Sql

/// <summary>
/// Single isolation boundary between Embedded SQL (SqlEngine) and the
/// embedded database / RDD / DBC catalog subsystem.
/// </summary>
INTERNAL STATIC CLASS SqlDatabaseAdapter
    INTERNAL CONST VfpDriver := "DBFVFP" AS STRING

    [System.ThreadStatic];
    INTERNAL STATIC OpenSourcesOnly AS LOGIC

    INTERNAL STATIC METHOD EnsureRuleEvaluatorRegistered(declaringCheck := FALSE AS LOGIC) AS VOID
        IF (!OpenSourcesOnly .OR. declaringCheck) .AND. DbRuleEvaluation.CompilePredicate == NULL
            DbRuleEvaluation.CompilePredicate := SqlEngine.CompileCheckPredicate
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
        openInNewArea AS LOGIC, aliasName AS STRING, keepOpen := TRUE AS LOGIC, codePage := -1 AS INT, isTemporary := FALSE AS LOGIC) AS LOGIC
        RETURN CreateTableFile(filePath, ToRddFields(fields), SqlTableDriver.Vfp, openInNewArea, aliasName, keepOpen, codePage, isTemporary)

    INTERNAL STATIC METHOD CreateTableFile(filePath AS STRING, fields AS RddFieldInfo[], driver AS SqlTableDriver, ;
        openInNewArea AS LOGIC, aliasName AS STRING, keepOpen := TRUE AS LOGIC, codePage := -1 AS INT, isTemporary := FALSE AS LOGIC) AS LOGIC
        EnsureRuleEvaluatorRegistered()
        RETURN CoreDb.Create(filePath, fields, driver:Name, openInNewArea, aliasName, "", keepOpen, FALSE, codePage, isTemporary)

    INTERNAL STATIC METHOD CreateTemporaryCursor(fields AS IEnumerable<SqlFieldDefinition>, ;
        openInNewArea AS LOGIC, aliasName AS STRING) AS IRdd
        VAR tempPath := SqlTemporaryNames.NewTemporaryPath("", ".dbf")
        TRY
            IF !CreateTableFile(tempPath, fields, openInNewArea, aliasName, TRUE, -1, TRUE)
                THROW Error{"Could not create result cursor: " + aliasName}
            ENDIF
        CATCH
            // A creation callback can fail after the temporary RDD has been installed.
            SqlTableFiles.CloseOwned(MatchingArea(aliasName, tempPath))
            THROW
        END TRY
        VAR created := MatchingArea(aliasName, tempPath)
        IF created == NULL
            THROW Error{"SELECT destination changed during creation: " + aliasName}
        ENDIF
        RETURN created

    INTERNAL STATIC METHOD CursorStorage(rdd AS IRdd) AS OBJECT
        RETURN IIF(rdd IS Workarea .AND. String.Equals(rdd:Driver, VfpDriver, StringComparison.OrdinalIgnoreCase), ;
            rdd:Info(DBI_CURSORSTORAGE, NULL), NULL)

    INTERNAL STATIC METHOD TryOpenCursorReader(source AS Workarea, aliasName AS STRING) AS LOGIC
        // A snapshot preserves the reduced row set of a scoped or partial order.
        VAR order := SqlIndexHelper.GetOrderIntDirect(source, DBOI_NUMBER)
        IF order > 0 .AND. !(source IS IDbIndexCapabilities VAR caps .AND. caps:HasCompleteOrderCoverage(order, FALSE, OUT VAR _))
            RETURN FALSE
        ENDIF
        VAR descending := order > 0 .AND. (LOGIC)source:OrderInfo(DBOI_ISDESC, DbOrderInfo{})
        IF !CoreDb.UseCursorAgain(TRUE, source, aliasName)
            SqlWorkarea.ThrowRddError("Open SQL source", source:Alias)
        ENDIF
        IF order > 0 .OR. source:HasActiveFilter
            VAR reader := SqlWorkarea.GetRddRequired(aliasName, "SQL source clone")
            TRY
                IF order > 0
                    IF !reader:OrderListFocus(DbOrderInfo{}{Order := order})
                        SqlWorkarea.ThrowRddError("Set SQL source order", aliasName)
                    ENDIF
                    reader:OrderInfo(DBOI_ISDESC, DbOrderInfo{}{Result := descending})
                ENDIF
                // SetFilter clones the filter state and retains the actual codeblock.
                IF source:HasActiveFilter .AND. !reader:SetFilter(source:FilterInfo)
                    SqlWorkarea.ThrowRddError("Set SQL source filter", aliasName)
                ENDIF
                SqlWorkarea.GoTopChecked(reader)
            CATCH
                SqlTableFiles.CloseOwned(reader)
                THROW
            END TRY
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD PrepareCursor(rdd AS IRdd) AS VOID
        RuntimeState.LastRddError := NULL
        IF !rdd:Flush()
            SqlWorkarea.ThrowRddError("Flush", rdd:Alias)
        ENDIF
        // Preserve the uppercase field names previously supplied by reopening the DBF.
        FOR LOCAL index := 1 AS INT TO rdd:FieldCount
            VAR field := rdd:GetField(index)
            field:Alias := field:Alias?:ToUpperInvariant()
        NEXT
        RETURN

    INTERNAL STATIC METHOD MakeCursorReadOnly(rdd AS IRdd) AS VOID
        PrepareCursor(rdd)
        VAR area := (Workarea)rdd
        area:SetReadOnly(TRUE)
        area:OpenInfo:ReadOnly := TRUE
        RETURN

    INTERNAL STATIC METHOD ReplaceCursor(rdd AS IRdd, aliasName AS STRING, cursorArea AS DWORD, ;
        originalTarget AS IRdd) AS VOID
        PrepareCursor(rdd)
        SqlTableFiles.CloseOwned(originalTarget)
        IF !RuntimeState.Workareas:MoveArea(rdd, cursorArea, aliasName)
            THROW Error{"Could not replace SELECT cursor: " + aliasName}
        ENDIF
        RETURN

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

    INTERNAL STATIC METHOD DestinationAlias(aliasName AS STRING, path AS STRING) AS STRING
        IF Used(aliasName) .AND. MatchingArea(aliasName, path) == NULL
            RETURN SqlTemporaryNames.NewAlias("SQLTBL")
        ENDIF
        RETURN aliasName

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

    INTERNAL STATIC METHOD OpenTable(tableSpec AS STRING, forReadOnly AS LOGIC, resolvedAlias OUT STRING, opened OUT LOGIC, changingSchema := FALSE AS LOGIC) AS LOGIC
        opened := FALSE
        EnsureRuleEvaluatorRegistered()
        resolvedAlias := AllTrim(tableSpec)
        IF String.IsNullOrEmpty(resolvedAlias)
            RETURN FALSE
        ENDIF
        IF Used(resolvedAlias)
            RETURN DbSelectArea(resolvedAlias)
        ENDIF

        IF OpenSourcesOnly
            THROW Error{"SQL work area is not open: " + resolvedAlias}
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
                existing := DbTableFileSwap.FindOpenTable(Path.GetFullPath(path))
            ENDIF
            IF existing != NULL
                resolvedAlias := existing:Alias
                SqlWorkarea.SelectAreaFast(existing:Area)
                RETURN TRUE
            ENDIF
            targetAlias := SqlTemporaryNames.NewAlias("SQLSRC")
        ENDIF

        resolvedAlias := targetAlias
        IF changingSchema
            VAR fullPath := SqlTableFiles.ResolveTablePath(openPath)
            DbSchemaChange.CheckPending(fullPath)
            DbTableFileSwap.CheckCompanions(fullPath)
        ENDIF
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

END CLASS
END NAMESPACE
