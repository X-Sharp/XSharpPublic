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
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlDatabaseAdapter
    INTERNAL CONST VfpDriver := "DBFVFP" AS STRING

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
                THROW SqlErrors.Create(SqlErrorCode.FileNotFound, "Database not found: " + databaseSpec)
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

    // Optimizer probes must never open a database to resolve a logical table.
    INTERNAL STATIC METHOD ActiveTablePath(tableName AS STRING) AS STRING
        VAR database := SqlCommandPolicy.ActiveDatabase
        IF database != NULL
            VAR table := database:FindTable(tableName)
            IF table != NULL
                RETURN DbcManager.ResolveTablePath(database, table, tableName)
            ENDIF
        ENDIF
        RETURN tableName

    // A catalog entry owns its format. A free table uses the driver selected
    // before callbacks or nested commands could change the application default.
    INTERNAL STATIC METHOD SourceDriver(tableSpec AS STRING, operation AS SqlRddCapabilities) AS STRING
        IF tableSpec:Contains("!")
            IF SqlCommandPolicy.RequiresFreeTables
                THROW Error{"Expected a free table: " + tableSpec}
            ENDIF
            RETURN VfpDriver
        ENDIF
        IF !IsFilePathSpec(tableSpec) .AND. SqlCommandPolicy.ActiveDatabase?:FindTable(tableSpec) != NULL
            RETURN VfpDriver
        ENDIF
        VAR driver := SqlCommandPolicy.SourceDriver:ToUpperInvariant()
        VAR registration := RegisteredRDD.Find(driver)
        registration?:Load()
        VAR caps := SqlRddDrivers.Resolve(driver, registration?:RddType)
        IF !caps:HasFlag(SqlRddCapabilities.AutoOpen | operation)
            THROW Error{"Unsupported SQL source driver: " + driver}
        ENDIF
        RETURN driver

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
            openPath := ActiveTablePath(trimmed)
        ELSE
            // 3. Explicit path or .dbf filename
            openPath := SqlTableFiles.ResolveTablePath(trimmed)
            targetAlias := DeriveAliasFromSpec(trimmed)
        ENDIF
        RETURN

    // A FoxPro write by file name uses the last alias opened for that file,
    // including NOUPDATE aliases. Work area numbers do not reflect open order.
    PRIVATE STATIC METHOD FindWriteArea(openPath AS STRING) AS IRdd
        VAR fileName := IIF(Path.HasExtension(openPath), openPath, openPath + ".DBF")
        VAR path := Path.GetFullPath(IIF(File(fileName), FPathName(), SqlTableFiles.ResolveTablePath(openPath)))
        LOCAL latest := NULL AS Workarea
        LOCAL latestSequence := 0 AS INT64
        FOREACH VAR item IN RuntimeState.DataSession:OpenRDDs
            IF item:Value IS Workarea VAR area .AND. !area:IsSqlReader .AND. area IS IVfpBufferedDml VAR fox .AND. ;
                fox:OpenSequence > latestSequence .AND. area:Driver == VfpDriver .AND. ;
                String.Equals(area:FileName, path, StringComparison.OrdinalIgnoreCase)
                latest := area
                latestSequence := fox:OpenSequence
            ENDIF
        NEXT
        RETURN latest

    // SQL opens bypass the USE buffering default but retain DbUseArea's retry handling.
    INTERNAL STATIC METHOD OpenArea(driver AS STRING, path AS STRING, aliasName AS STRING, shared AS LOGIC, ;
        readOnly AS LOGIC, restoreSchema := NULL AS System.Action<IRdd>) AS LOGIC
        IF !String.Equals(driver, VfpDriver, StringComparison.OrdinalIgnoreCase)
            RETURN DbUseArea(TRUE, driver, path, aliasName, shared, readOnly)
        ENDIF
        LOCAL attempt := 1 AS INT
        DO WHILE !CoreDb.UseArea(TRUE, driver, path, aliasName, shared, readOnly, restoreSchema, NULL)
            IF (INT)DoError("DBUSEAREA", attempt) != E_RETRY
                RETURN FALSE
            ENDIF
            attempt++
        ENDDO
        // A nested write must not pick a statement's private reader over a USE alias.
        IF readOnly .AND. SqlWorkarea.TryGetRdd(aliasName) IS Workarea VAR area
            area:IsSqlReader := TRUE
        ENDIF
        RETURN TRUE

    INTERNAL STATIC METHOD OpenTable(tableSpec AS STRING, forReadOnly := FALSE AS LOGIC) AS LOGIC
        RETURN OpenTable(tableSpec, forReadOnly, OUT VAR _)

    INTERNAL STATIC METHOD OpenTable(tableSpec AS STRING, forReadOnly AS LOGIC, resolvedAlias OUT STRING) AS LOGIC
        RETURN OpenTable(tableSpec, forReadOnly, OUT resolvedAlias, OUT VAR _)

    INTERNAL STATIC METHOD OpenTable(tableSpec AS STRING, forReadOnly AS LOGIC, resolvedAlias OUT STRING, opened OUT LOGIC, ;
        changingSchema := FALSE AS LOGIC, operation := SqlRddCapabilities.None AS SqlRddCapabilities) AS LOGIC
        opened := FALSE
        SqlCommandPolicy.EnsureRuleEvaluatorRegistered()
        resolvedAlias := AllTrim(tableSpec)
        IF String.IsNullOrEmpty(resolvedAlias)
            RETURN FALSE
        ENDIF
        IF Used(resolvedAlias)
            RETURN DbSelectArea(resolvedAlias)
        ENDIF

        IF !SqlCommandPolicy.CanOpen(forReadOnly, changingSchema)
            THROW Error{"SQL work area is not open: " + resolvedAlias}
        ENDIF

        VAR driver := IIF(changingSchema, VfpDriver, SourceDriver(resolvedAlias, operation))
        ResolveSourceSpec(resolvedAlias, OUT VAR openPath, OUT VAR targetAlias)

        IF String.IsNullOrEmpty(targetAlias)
            RETURN FALSE
        ENDIF

        LOCAL existing := NULL AS IRdd
        IF !SqlCommandPolicy.IsCommon .AND. operation != SqlRddCapabilities.None
            existing := FindWriteArea(openPath)
        ENDIF
        IF existing == NULL .AND. Used(targetAlias)
            VAR path := SqlTableFiles.ResolveTablePath(openPath)
            existing := MatchingArea(targetAlias, path)
            IF existing == NULL
                IF !IsFilePathSpec(tableSpec) .AND. !tableSpec:Contains("!")
                    RETURN FALSE
                ENDIF
                // Repeated writes must reuse the alias chosen on the first collision.
                existing := DbTableFileSwap.FindOpenTable(Path.GetFullPath(path))
            ENDIF
            IF existing == NULL
                targetAlias := SqlTemporaryNames.NewAlias("SQLSRC")
            ENDIF
        ENDIF
        IF existing != NULL
            resolvedAlias := existing:Alias
            SqlWorkarea.SelectAreaFast(existing:Area)
            RETURN TRUE
        ENDIF

        resolvedAlias := targetAlias
        IF changingSchema
            VAR fullPath := SqlTableFiles.ResolveTablePath(openPath)
            DbSchemaChange.CheckPending(fullPath)
            DbTableFileSwap.CheckCompanions(fullPath)
        ENDIF
        opened := OpenArea(driver, openPath, targetAlias, TRUE, forReadOnly)
        RETURN opened .AND. Used(targetAlias)
END CLASS
END NAMESPACE
