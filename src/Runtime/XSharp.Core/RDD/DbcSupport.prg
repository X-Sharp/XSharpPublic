//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic
USING System.Diagnostics
USING XSharp.RDD.Support
using System.Reflection
BEGIN NAMESPACE XSharp.RDD

    /// <include file="XSharp.Core.Docs.xml" path="doc/DbcManager/*" />
    CLASS DbcManager

        STATIC PRIVATE _databases               AS List<DbcDatabase>
        STATIC PRIVATE PROPERTY DbcDataSession  AS DataSession AUTO
        STATIC PUBLIC PROPERTY ActiveDatabase  AS DbcDatabase AUTO GET PRIVATE SET

        STATIC PROPERTY Databases AS IList<DbcDatabase>  GET _databases

        STATIC CONSTRUCTOR
            _databases     := List<DbcDatabase>{}
            DbcDataSession := DataSession{0, "Datasession for Database Containers"}

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcManager.ExtendDbName/*" />
        STATIC METHOD ExtendDbName(cFileName as STRING) AS STRING
            LOCAL cExt := System.IO.Path.GetExtension(cFileName) AS STRING
            IF String.IsNullOrEmpty(cExt)
                cFileName := System.IO.Path.ChangeExtension(cFileName, ".DBC")
            ENDIF
            IF File(cFileName)
                cFileName := FPathName()
            ENDIF
            RETURN cFileName

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcManager.Open/*" />
        STATIC METHOD Open(cFileName as STRING, lShared as LOGIC, lReadOnly as LOGIC,lValidate AS LOGIC) AS LOGIC
            VAR existing := DbcManager.FindDatabase(cFileName)
            IF existing != NULL_OBJECT
                DbcManager.Activate(existing)
                RETURN TRUE
            ENDIF
            LOCAL opened AS LOGIC
            opened := DbcManager.DoForDatabase({ =>
                local lOk := FALSE as LOGIC
                lOk := CoreDb.UseArea(TRUE, "DBFVFP",cFileName, "", lShared,lReadOnly)
                local oValue := NULL as OBJECT
                IF lOk .and. CoreDb.Info(DBI_RDD_OBJECT,REF oValue)
                    var oRDD := (IRdd) oValue
                    IF oRDD IS IRawData VAR oRaw
                        oRaw:ReturnRawData := TRUE
                    ENDIF
                ENDIF
                IF lOk .and. lValidate
                    lOk := ValidateStructure()
                    IF ! lOk
                        var err := Error{"Database structure for file "+cFileName+" is not correct"}
                        THROW err
                    ENDIF
                ENDIF
                IF lOk
                    local name as STRING
                    local area as DWORD

                    name := RuntimeState.Workareas:CurrentWorkarea:Alias
                    area := RuntimeState.Workareas:CurrentWorkarea:Area
                    local oDb as DbcDatabase
                    oDb := DbcDatabase{name, cFileName, area}
                    oDb:ObjectID := 1
                    oDb:GetData()
                    Databases:Add(oDb)
                ENDIF
                RETURN lOk
                })
            IF opened
                VAR database := DbcManager.FindDatabase(cFileName)
                IF database != NULL_OBJECT
                    DbcManager.Activate(database)
                ENDIF
            ENDIF
            RETURN opened

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcManager.ValidateStructure/*" />
        STATIC METHOD ValidateStructure() AS LOGIC
            LOCAL lOk := TRUE as LOGIC
            local oRDD as IRdd
            LOCAL oValue := NULL AS OBJECT
            var dbstruct := DbcStructure
            IF CoreDb.Info(DBI_RDD_OBJECT,REF oValue)
                oRDD := (IRdd) oValue

                IF oRDD != NULL .and. oRDD:FieldCount == dbstruct:Length
                    FOR VAR nFld := 1 to dbstruct:Length
                        var fld := dbstruct[nFld-1]
                        if oRDD:FieldName(nFld) != fld:Name
                            lOk := FALSE
                            EXIT
                        ENDIF
                        local oColumnInfo as DbColumnInfo
                        oColumnInfo := (DbColumnInfo) oRDD:FieldInfo(nFld,DBS_COLUMNINFO, NULL)
                        if ! oColumnInfo:SameType(fld)
                            lOk := FALSE
                            EXIT
                        ENDIF
                    NEXT
                ENDIF

            ELSE
                lOk := FALSE
            ENDIF
            RETURN lOk

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcManager.Close/*" />
        STATIC METHOD Close(cName as STRING) AS LOGIC
            VAR oDb := FindDatabaseByName(cName)
            LOCAL lOk := FALSE AS LOGIC
            IF oDb != NULL
                lOk := TRUE
                BEGIN LOCK Databases
                    Databases:Remove(oDb)
                    lOk := DbcManager.DoForDatabase( {=>
                        CoreDb.Select(oDb:Area, OUT VAR nOld)
                        lOk := CoreDb.CloseArea()
                        CoreDb.Select(nOld, OUT NULL)
                        RETURN lOk
                        })
                END LOCK
            ENDIF
            RETURN lOk

        /// <summary>
        /// Implements VFP <c>ADD TABLE TableName [NAME LongTableName]</c>.
        /// Links an existing free .DBF file to the currently active database.
        /// Reads physical field names from the DBF, then delegates to the
        /// overload that accepts a pre-built field-name list.
        /// </summary>
        /// <param name="cFileName">
        /// Physical path to the .DBF file (extension optional).  The file must exist and
        /// must be a free table (empty backlink).
        /// </param>
        /// <param name="cLongName">
        /// Optional logical name stored in the DBC OBJECTNAME field.
        /// When empty or <c>NULL</c>, the filename without extension is used.
        /// </param>
        /// <returns><c>.T.</c> on success; <c>.F.</c> on failure (error stored in
        /// <c>RuntimeState.LastRddError</c>).</returns>
        STATIC METHOD AddTable(cFileName AS STRING, cLongName AS STRING) AS LOGIC
            VfpTransactionManager.ThrowIfInTransaction("ADD TABLE")
            // Resolve extension + full path before reading field names
            IF String.IsNullOrEmpty(System.IO.Path.GetExtension(cFileName))
                cFileName := System.IO.Path.ChangeExtension(cFileName, ".DBF")
            ENDIF
            cFileName := System.IO.Path.GetFullPath(cFileName)
            IF ! System.IO.File.Exists(cFileName)
                Fail(Error{"ADD TABLE: file not found: " + cFileName})
                RETURN FALSE
            ENDIF

            // Open the DBF briefly to read physical field names, then close it.
            // The full overload below will open it again for the actual DBC work.
            LOCAL aFieldNames := List<STRING>{} AS List<STRING>
            IF CoreDb.UseArea(TRUE, "DBFVFP", cFileName, "_RDTBL_", FALSE, FALSE)
                LOCAL oRddTmp := NULL AS OBJECT
                IF CoreDb.Info(DBI_RDD_OBJECT, REF oRddTmp) .AND. oRddTmp IS IRdd VAR oRdd
                    FOR LOCAL nFld := 1 TO oRdd:FieldCount
                        aFieldNames:Add(oRdd:FieldName(nFld))
                    NEXT
                ENDIF
                CoreDb.CloseArea()
            ENDIF

            RETURN AddTable(cFileName, cLongName, aFieldNames)

        /// <summary>
        /// Implements VFP <c>ADD TABLE</c> / <c>CREATE TABLE</c> DBC registration,
        /// accepting a pre-built list of long field names supplied by the caller.
        /// </summary>
        /// <remarks>
        /// This overload is used by <c>CREATE TABLE</c> so that the long field names
        /// from the SQL parser (which may exceed 10 characters) are stored in the DBC
        /// without re-opening the newly created .DBF.
        /// </remarks>
        /// <param name="cFileName">
        /// Physical path to the .DBF file (extension optional).  The file must exist and
        /// must be a free table (empty backlink).
        /// </param>
        /// <param name="cLongName">
        /// Logical (long) table name stored in the DBC OBJECTNAME field.
        /// When empty, the filename without extension is used.
        /// </param>
        /// <param name="aLongFieldNames">
        /// Long field names in physical column order.  For <c>ADD TABLE</c> these are the
        /// physical DBF names (≤ 10 chars); for <c>CREATE TABLE</c> they are the parser's
        /// long names (may exceed 10 chars).
        /// </param>
        /// <returns><c>.T.</c> on success; <c>.F.</c> otherwise.</returns>
        STATIC METHOD AddTable(cFileName AS STRING, cLongName AS STRING, aLongFieldNames AS List<STRING>) AS LOGIC
            VfpTransactionManager.ThrowIfInTransaction("ADD TABLE")
            RETURN AddTable(cFileName, cLongName, aLongFieldNames, FALSE)

        PRIVATE STATIC METHOD AddTable(cFileName AS STRING, cLongName AS STRING, aLongFieldNames AS List<STRING>, ;
            preserveLocks AS LOGIC, fieldProperties := NULL AS DatabasePropertyCollection[], tableProperties := NULL AS DatabasePropertyCollection, candidateTags := NULL AS List<STRING>, relations := NULL AS List<DatabasePropertyCollection>) AS LOGIC
            // ── Validate pre-conditions ────────────────────────────────────────
            LOCAL oActiveDbc := DbcManager.ActiveDatabase AS DbcDatabase
            IF oActiveDbc == NULL_OBJECT
                Fail(Error{"ADD TABLE: no active database (use SET DATABASE TO first)"})
                RETURN FALSE
            ENDIF
            // Resolve file extension
            IF String.IsNullOrEmpty(System.IO.Path.GetExtension(cFileName))
                cFileName := System.IO.Path.ChangeExtension(cFileName, ".DBF")
            ENDIF
            cFileName := System.IO.Path.GetFullPath(cFileName)
            IF ! System.IO.File.Exists(cFileName)
                Fail(Error{"ADD TABLE: file not found: " + cFileName})
                RETURN FALSE
            ENDIF
            // Determine the logical (long) name for the DBC OBJECTNAME field
            IF String.IsNullOrEmpty(cLongName)
                cLongName := System.IO.Path.GetFileNameWithoutExtension(cFileName)
            ENDIF

            // ── Open the DBF in a temporary work area ─────────────────────────
            // IVfpLinked (implemented by DBFVFP) gives us typed access to
            // DbcName, DbcPosition, and WriteBacklink without a compile-time
            // reference to XSharp.Rdd.
            LOCAL lOk    := FALSE  AS LOGIC
            LOCAL oVfp   := NULL   AS IVfpLinked
            LOCAL nArea  := 0      AS DWORD

            IF ! CoreDb.UseArea(TRUE, "DBFVFP", cFileName, "_ADDTBL_", FALSE, FALSE)
                Fail(Error{"ADD TABLE: cannot open " + cFileName})
                RETURN FALSE
            ENDIF
            nArea := RuntimeState.Workareas:CurrentWorkarea:Area

            LOCAL oRddVal := NULL AS OBJECT
            IF CoreDb.Info(DBI_RDD_OBJECT, REF oRddVal) .AND. oRddVal IS IVfpLinked VAR vfp
                oVfp := vfp
            ENDIF
            IF oVfp == NULL
                CoreDb.CloseArea()
                Fail(Error{"ADD TABLE: driver does not implement IVfpLinked for " + cFileName})
                RETURN FALSE
            ENDIF

            // ── Verify the table is a free table (empty backlink) ──────────────
            IF ! String.IsNullOrEmpty(oVfp:DbcName)
                CoreDb.CloseArea()
                Fail(Error{"ADD TABLE: " + cFileName + " is already linked to a database"})
                RETURN FALSE
            ENDIF

            // ── Register Table + Field records in the DBC, then write the backlink
            TRY
                lOk := _RegisterTableInDbc(oActiveDbc, cLongName, aLongFieldNames, cFileName, preserveLocks, fieldProperties, tableProperties, candidateTags, relations)

                IF lOk
                    // Back in the user session with area = the DBF.
                    CoreDb.Select(nArea, OUT NULL)
                    LOCAL cRelative AS STRING
                    cRelative := _MakeRelativePath(cFileName, oActiveDbc:FileName)
                    oVfp:WriteBacklink(cRelative)
                    // Flush via IRdd — WriteBacklink wrote directly to the stream;
                    // this ensures any pending record buffer is also committed.
                    IF oVfp IS IRdd VAR oRddFlush .AND. !oRddFlush:Flush()
                        THROW Error{"Could not flush the database backlink for " + cFileName}
                    ENDIF
                    // Reload the DBC in-memory cache so the new table is immediately visible
                    oActiveDbc:Reload()
                ENDIF

                RETURN lOk
            FINALLY
                CoreDb.Select(nArea, OUT NULL)
                CoreDb.CloseArea()
            END TRY

        /// <summary>Replaces a table registration and rolls back catalog updates on failure.</summary>
        PUBLIC STATIC METHOD ReplaceTableRegistration(database AS DbcDatabase, previous AS DbcTable, ;
            fileName AS STRING, name AS STRING, fields AS List<STRING>, openResult AS System.Action) AS VOID
            ReplaceTableRegistration(database, previous, fileName, name, fields, openResult, NULL)
            RETURN

        PUBLIC STATIC METHOD ReplaceTableRegistration(database AS DbcDatabase, previous AS DbcTable, ;
            fileName AS STRING, name AS STRING, fields AS List<STRING>, openResult AS System.Action, defaults AS STRING[]) AS VOID
            LOCAL properties := NULL AS DatabasePropertyCollection[]
            IF defaults != NULL
                properties := DatabasePropertyCollection[]{defaults:Length}
                FOR LOCAL index := 0 AS INT TO defaults:Length - 1
                    IF !String.IsNullOrEmpty(defaults[index])
                        properties[index] := DatabasePropertyCollection{}
                        properties[index]:Add(DatabasePropertyType.DefaultValue, defaults[index])
                    ENDIF
                NEXT
            ENDIF
            ReplaceTableRegistration(database, previous, fileName, name, fields, openResult, properties, NULL)
            RETURN

        PUBLIC STATIC METHOD ReplaceTableRegistration(database AS DbcDatabase, previous AS DbcTable, ;
            fileName AS STRING, name AS STRING, fields AS List<STRING>, openResult AS System.Action, ;
            fieldProperties AS DatabasePropertyCollection[], tableProperties AS DatabasePropertyCollection, ;
            candidateTags := NULL AS List<STRING>) AS VOID
            ReplaceTableRegistration(database, previous, fileName, name, fields, openResult, fieldProperties, tableProperties, candidateTags, NULL)

        PUBLIC STATIC METHOD ReplaceTableRegistration(database AS DbcDatabase, previous AS DbcTable, ;
            fileName AS STRING, name AS STRING, fields AS List<STRING>, openResult AS System.Action, ;
            fieldProperties AS DatabasePropertyCollection[], tableProperties AS DatabasePropertyCollection, ;
            candidateTags AS List<STRING>, relations AS List<DatabasePropertyCollection>) AS VOID
            VAR callerSession := RuntimeState.Workareas
            RunCatalogChange(database, { catalog, retired =>
                IF previous != NULL
                    RetireCatalogRecords(catalog, previous:ObjectID, retired)
                ENDIF
                RuntimeState.SetDataSession(callerSession)
                IF !AddTable(fileName, name, fields, TRUE, fieldProperties, tableProperties, candidateTags, relations)
                    THROW Error{"Could not register database table " + name}
                ENDIF
                openResult()
            })
            RETURN

        /// <summary>Changes one field registration and validates the reopened table before committing.</summary>
        PUBLIC STATIC METHOD ChangeTableFieldRegistration(database AS DbcDatabase, tableName AS STRING, ;
            fieldName AS STRING, dropPosition AS INT, openResult AS System.Action) AS VOID
            VAR callerSession := RuntimeState.Workareas
            RunCatalogChange(database, { catalog, retired =>
                VAR table := database:FindTable(tableName)
                IF table == NULL
                    THROW Error{"Could not find database table " + tableName}
                ENDIF
                IF dropPosition > 0
                    IF dropPosition > table:Fields:Count
                        THROW Error{"Invalid database field position for " + tableName}
                    ENDIF
                    RetireCatalogRecords(catalog, table:Fields[dropPosition - 1]:ObjectID, retired)
                ELSE
                    LOCAL nextId := 1 AS INT
                    FOR LOCAL recno := 1u AS DWORD TO catalog:RecCount
                        IF !catalog:GoTo(recno)
                            THROW Error{"Could not read database object IDs"}
                        ENDIF
                        nextId := Math.Max(nextId, (INT)catalog:GetValue((INT)DbcObject.POS_OBJECTID) + 1)
                    NEXT
                    CoreDb.Select(database:Area, OUT NULL)
                    _writeRecord(<OBJECT>{nextId, (INT)table:ObjectID, DbcObject.NAME_FIELD, fieldName}, TRUE)
                    IF !catalog:Flush()
                        THROW Error{"Could not flush the changed database catalog"}
                    ENDIF
                ENDIF
                database:Reload()
                RuntimeState.SetDataSession(callerSession)
                openResult()
            })
            RETURN

        PRIVATE STATIC METHOD RetireCatalogRecords(catalog AS IRdd, objectId AS INT, retired AS List<DWORD>) AS VOID
            FOR LOCAL recno := 1u AS DWORD TO catalog:RecCount
                IF !catalog:GoTo(recno)
                    THROW Error{"Could not read the database catalog"}
                ENDIF
                IF !catalog:Deleted .AND. ((INT)catalog:GetValue((INT)DbcObject.POS_OBJECTID) == objectId .OR. ;
                    (INT)catalog:GetValue((INT)DbcObject.POS_PARENTID) == objectId)
                    retired:Add(recno)
                    IF !catalog:Delete()
                        THROW Error{"Could not retire a database catalog record"}
                    ENDIF
                ENDIF
            NEXT
            IF !catalog:Flush()
                THROW Error{"Could not flush the database catalog"}
            ENDIF
            RETURN

        PRIVATE STATIC METHOD RunCatalogChange(database AS DbcDatabase, change AS System.Action<IRdd,List<DWORD>>) AS VOID
            VAR callerSession := RuntimeState.Workareas
            VAR catalog := DbcDataSession:GetRDD(database:Area)
            VAR retired := List<DWORD>{}
            VAR originalRecord := catalog:RecNo
            VAR lockInfo := DbLockInfo{}
            lockInfo:Method := DbLockInfo.LockMethod.File
            LOCAL locked := FALSE AS LOGIC
            LOCAL started := FALSE AS LOGIC
            LOCAL initialCount := 0u AS DWORD
            TRY
                RuntimeState.SetDataSession(DbcDataSession)
                IF catalog:Shared .AND. !(LOGIC)catalog:Info(DBI_ISFLOCK, NULL)
                    locked := catalog:Lock(REF lockInfo)
                    IF !locked
                        THROW Error{"Could not lock the database catalog"}
                    ENDIF
                ENDIF
                initialCount := catalog:RecCount
                started := TRUE
                change(catalog, retired)
            CATCH failure AS Exception
                IF started
                    TRY
                        RuntimeState.SetDataSession(DbcDataSession)
                        FOR LOCAL recno := initialCount + 1u AS DWORD TO catalog:RecCount
                            IF !catalog:GoTo(recno) .OR. (!catalog:Deleted .AND. !catalog:Delete())
                                THROW Error{"Could not remove a partial database catalog record"}
                            ENDIF
                        NEXT
                        FOREACH VAR recno IN retired
                            IF !catalog:GoTo(recno) .OR. (catalog:Deleted .AND. !catalog:Recall())
                                THROW Error{"Could not restore a database catalog record"}
                            ENDIF
                        NEXT
                        IF !catalog:Flush()
                            THROW Error{"Could not flush the restored SELECT catalog"}
                        ENDIF
                        database:Reload()
                    CATCH recovery AS Exception
                        THROW AggregateException{"Database catalog recovery failed", failure, recovery}
                    END TRY
                ENDIF
                THROW
            FINALLY
                TRY
                    RuntimeState.SetDataSession(DbcDataSession)
                    TRY
                        catalog:GoTo(originalRecord)
                    FINALLY
                        IF locked
                            catalog:UnLock(NULL)
                        ENDIF
                    END TRY
                FINALLY
                    RuntimeState.SetDataSession(callerSession)
                END TRY
            END TRY
            RETURN

        /// <summary>
        /// Core DBC registration logic: appends a Table record and one Field record per
        /// entry in <paramref name="aFieldNames"/> to the open DBC work area and commits.
        /// Called from both <c>AddTable</c> overloads so the write logic is not duplicated.
        /// </summary>
        PRIVATE STATIC METHOD _RegisterTableInDbc(oActiveDbc AS DbcDatabase, ;
                cLongName AS STRING, aFieldNames AS List<STRING>, cFileName AS STRING, preserveLocks AS LOGIC, fieldProperties AS DatabasePropertyCollection[], ;
                tableProperties AS DatabasePropertyCollection, candidateTags AS List<STRING>, relations AS List<DatabasePropertyCollection>) AS LOGIC
            RETURN DbcManager.DoForDatabase({ =>
                LOCAL nOld AS DWORD
                CoreDb.Select(oActiveDbc:Area, OUT nOld)

                VAR catalog := RuntimeState.Workareas:CurrentWorkarea
                LOCAL nNextId := 1 AS INT
                FOR LOCAL recno := 1u AS DWORD TO catalog:RecCount
                    IF !catalog:GoTo(recno)
                        THROW Error{"Could not read database object IDs"}
                    ENDIF
                    nNextId := Math.Max(nNextId, (INT)catalog:GetValue((INT)DbcObject.POS_OBJECTID) + 1)
                NEXT
                LOCAL nTableId := nNextId AS INT

                // ── Table record ───────────────────────────────────────────────
                _writeRecord(<OBJECT>{ nTableId, 1, DbcObject.NAME_TABLE, cLongName }, preserveLocks)
                IF !String.IsNullOrEmpty(cFileName)
                    LOCAL props := DatabasePropertyCollection{} AS DatabasePropertyCollection
                    // VFP stores the class marker before the path and other table properties.
                    IF tableProperties != NULL .AND. tableProperties:TryGetValue(DatabasePropertyType.Class, OUT VAR classValue)
                        props:Add(DatabasePropertyType.Class, classValue)
                    ELSE
                        props:Add(DatabasePropertyType.Class, (BYTE)1)
                    ENDIF
                    props:Add(DatabasePropertyType.Path, _MakeRelativePath(oActiveDbc:FileName, cFileName))
                    IF tableProperties != NULL
                        FOREACH VAR entry IN tableProperties
                            IF entry:Key != DatabasePropertyType.Class
                                props:Add(entry:Key, entry:Value)
                            ENDIF
                        NEXT
                    ENDIF
                    IF !CoreDb.FieldPutBytes(DbcObject.POS_PROPERTY, props:SaveToMemo())
                        THROW Error{"Could not write database catalog properties"}
                    ENDIF
                ENDIF

                // ── Field records — one per column in DBF position order ────────
                LOCAL fieldIndex := 0 AS INT
                FOREACH VAR cFldName IN aFieldNames
                    nNextId += 1
                    _writeRecord(<OBJECT>{ nNextId, nTableId, DbcObject.NAME_FIELD, cFldName }, preserveLocks)
                    IF fieldProperties != NULL .AND. fieldProperties[fieldIndex] != NULL
                        VAR fieldProps := fieldProperties[fieldIndex]
                        IF !CoreDb.FieldPutBytes(DbcObject.POS_PROPERTY, fieldProps:SaveToMemo())
                            THROW Error{"Could not write properties for " + cFldName}
                        ENDIF
                    ENDIF
                    fieldIndex++
                NEXT
                IF candidateTags != NULL
                    VAR indexProperties := DatabasePropertyCollection{}
                    indexProperties:Add(DatabasePropertyType.IsUnique, TRUE)
                    VAR indexMemo := indexProperties:SaveToMemo()
                    FOREACH VAR tag IN candidateTags
                        nNextId++
                        _writeRecord(<OBJECT>{nNextId, nTableId, DbcObject.NAME_INDEX, tag}, preserveLocks)
                        IF !CoreDb.FieldPutBytes(DbcObject.POS_PROPERTY, indexMemo)
                            THROW Error{"Could not write index properties for " + tag}
                        ENDIF
                    NEXT
                ENDIF

                IF relations != NULL
                    LOCAL relationNumber := 0 AS INT
                    FOREACH VAR properties IN relations
                        relationNumber++
                        nNextId++
                        _writeRecord(<OBJECT>{nNextId, nTableId, DbcObject.NAME_RELATION, "Relation " + relationNumber:ToString()}, preserveLocks)
                        IF !CoreDb.FieldPutBytes(DbcObject.POS_PROPERTY, properties:SaveToMemo())
                            THROW Error{"Could not write database relationship"}
                        ENDIF
                    NEXT
                ENDIF

                IF !CoreDb.Commit()
                    THROW Error{"Could not commit the database catalog"}
                ENDIF
                CoreDb.Select(nOld, OUT NULL)
                RETURN TRUE
                })

        /// <summary>Adds the DBC field child record for a column appended to a linked table.</summary>
        PUBLIC STATIC METHOD AddTableField(cTableName AS STRING, cFieldName AS STRING) AS LOGIC
            LOCAL oActiveDbc := DbcManager.ActiveDatabase AS DbcDatabase
            IF oActiveDbc == NULL_OBJECT
                Fail(Error{"ALTER TABLE: no active database for linked table"})
                RETURN FALSE
            ENDIF
            LOCAL oTable := oActiveDbc:FindTable(cTableName) AS DbcTable
            IF oTable == NULL_OBJECT
                Fail(Error{"ALTER TABLE: linked table '" + cTableName + "' is missing from the active database"})
                RETURN FALSE
            ENDIF
            RETURN DbcManager.DoForDatabase({ =>
                LOCAL nOld AS DWORD
                CoreDb.Select(oActiveDbc:Area, OUT nOld)
                CoreDb.GoBottom()
                LOCAL nNextId := 1 AS INT
                IF !CoreDb.Eof()
                    LOCAL oIdVal := NULL AS OBJECT
                    CoreDb.FieldGet(DbcObject.POS_OBJECTID, REF oIdVal)
                    nNextId := ((INT)oIdVal) + 1
                ENDIF
                _writeRecord(<OBJECT>{nNextId, (INT)oTable:ObjectID, DbcObject.NAME_FIELD, cFieldName})
                CoreDb.Commit()
                CoreDb.Select(nOld, OUT NULL)
                oActiveDbc:Reload()
                RETURN TRUE
                })

        /// <summary>Removes one positional DBC field record after a linked table column is dropped.</summary>
        PUBLIC STATIC METHOD RemoveTableField(cTableName AS STRING, nFieldPosition AS INT) AS LOGIC
            LOCAL oActiveDbc := DbcManager.ActiveDatabase AS DbcDatabase
            IF oActiveDbc == NULL_OBJECT
                Fail(Error{"ALTER TABLE: no active database for linked table"})
                RETURN FALSE
            ENDIF
            LOCAL oTable := oActiveDbc:FindTable(cTableName) AS DbcTable
            IF oTable == NULL_OBJECT .OR. nFieldPosition < 1 .OR. nFieldPosition > oTable:Fields:Count
                Fail(Error{"ALTER TABLE: invalid DBC field position for table '" + cTableName + "'"})
                RETURN FALSE
            ENDIF
            LOCAL nFieldId := (INT)oTable:Fields[nFieldPosition - 1]:ObjectID AS INT
            LOCAL lOk := DbcManager._RemoveObjectRecords(oActiveDbc, nFieldId) AS LOGIC
            IF lOk
                oActiveDbc:Reload()
            ENDIF
            RETURN lOk

        /// <summary>Registers a local SQL view and its projected field names in the active DBC.</summary>
        PUBLIC STATIC METHOD AddView(cName AS STRING, sSelect AS STRING, aFieldNames AS List<STRING>) AS LOGIC
            VfpTransactionManager.ThrowIfInTransaction("CREATE VIEW")
            LOCAL oActiveDbc := DbcManager.ActiveDatabase AS DbcDatabase
            IF oActiveDbc == NULL_OBJECT
                Fail(Error{"CREATE VIEW: no active database (use SET DATABASE TO first)"})
                RETURN FALSE
            ENDIF
            IF String.IsNullOrWhiteSpace(cName) .OR. String.IsNullOrWhiteSpace(sSelect)
                Fail(Error{"CREATE VIEW: view name and SELECT statement are required"})
                RETURN FALSE
            ENDIF
            IF oActiveDbc:FindView(cName) != NULL_OBJECT .OR. oActiveDbc:FindTable(cName) != NULL_OBJECT
                Fail(Error{"CREATE VIEW: object '" + cName + "' already exists in active database"})
                RETURN FALSE
            ENDIF

            RETURN DbcManager.DoForDatabase({ =>
                LOCAL nOld AS DWORD
                CoreDb.Select(oActiveDbc:Area, OUT nOld)
                CoreDb.GoBottom()
                LOCAL nNextId := 1 AS INT
                IF !CoreDb.Eof()
                    LOCAL oIdVal := NULL AS OBJECT
                    CoreDb.FieldGet(DbcObject.POS_OBJECTID, REF oIdVal)
                    nNextId := ((INT)oIdVal) + 1
                ENDIF
                LOCAL nViewId := nNextId AS INT
                _writeRecord(<OBJECT>{nViewId, 1, DbcObject.NAME_VIEW, cName})
                LOCAL props := DatabasePropertyCollection{} AS DatabasePropertyCollection
                props:Add(DatabasePropertyType.SQL, sSelect)
                CoreDb.FieldPutBytes(DbcObject.POS_PROPERTY, props:SaveToMemo())
                IF aFieldNames != NULL
                    FOREACH VAR fieldName IN aFieldNames
                        nNextId++
                        _writeRecord(<OBJECT>{nNextId, nViewId, DbcObject.NAME_FIELD, fieldName})
                    NEXT
                ENDIF
                CoreDb.Commit()
                CoreDb.Select(nOld, OUT NULL)
                oActiveDbc:Reload()
                RETURN TRUE
                })

        /// <summary>Removes a view's catalog record and child field records without touching source tables.</summary>
        PUBLIC STATIC METHOD RemoveView(cName AS STRING) AS LOGIC
            VfpTransactionManager.ThrowIfInTransaction("DROP VIEW")
            LOCAL oActiveDbc := DbcManager.ActiveDatabase AS DbcDatabase
            IF oActiveDbc == NULL_OBJECT
                Fail(Error{"DROP VIEW: no active database (use SET DATABASE TO first)"})
                RETURN FALSE
            ENDIF
            LOCAL oView := oActiveDbc:FindView(cName) AS DbcView
            IF oView == NULL_OBJECT
                Fail(Error{"DROP VIEW: view '" + cName + "' not found in active database"})
                RETURN FALSE
            ENDIF
            IF ! DbcManager._RemoveObjectRecords(oActiveDbc, (INT)oView:ObjectID)
                RETURN FALSE
            ENDIF
            oActiveDbc:Reload()
            RETURN TRUE

        PRIVATE STATIC METHOD _RemoveObjectRecords(oDatabase AS DbcDatabase, nObjectId AS INT) AS LOGIC
            RETURN DbcManager.DoForDatabase({ =>
                LOCAL nOld AS DWORD
                CoreDb.Select(oDatabase:Area, OUT nOld)
                CoreDb.GoTop()
                DO WHILE !CoreDb.Eof()
                    LOCAL oId := NULL AS OBJECT
                    LOCAL oParent := NULL AS OBJECT
                    CoreDb.FieldGet(DbcObject.POS_OBJECTID, REF oId)
                    CoreDb.FieldGet(DbcObject.POS_PARENTID, REF oParent)
                    IF (INT)oId == nObjectId .OR. (INT)oParent == nObjectId
                        CoreDb.Delete()
                    ENDIF
                    CoreDb.Skip(1)
                ENDDO
                CoreDb.Commit()
                CoreDb.Select(nOld, OUT NULL)
                RETURN TRUE
                })

        /// <summary>
        /// Compute a relative path from <paramref name="cFromFile"/> to <paramref name="cToFile"/>.
        /// Returns just the filename when both files share the same directory;
        /// otherwise returns the absolute path of <paramref name="cToFile"/>.
        /// </summary>
        PRIVATE STATIC METHOD _MakeRelativePath(cFromFile AS STRING, cToFile AS STRING) AS STRING
            LOCAL fromDir := System.IO.Path.GetDirectoryName( ;
                                System.IO.Path.GetFullPath(cFromFile)) AS STRING
            LOCAL toFull  := System.IO.Path.GetFullPath(cToFile)       AS STRING
            LOCAL toDir   := System.IO.Path.GetDirectoryName(toFull)   AS STRING
            IF String.Compare(fromDir, toDir, StringComparison.OrdinalIgnoreCase) == 0
                RETURN System.IO.Path.GetFileName(toFull)
            ENDIF
            RETURN toFull

        /// <summary>
        /// Implements VFP <c>REMOVE TABLE TableName [DELETE] [RECYCLE]</c>.
        /// Unlinks an existing table from the active database.
        /// </summary>
        /// <param name="cName">
        /// Logical name (OBJECTNAME in the DBC) of the table to remove.
        /// </param>
        /// <param name="lDelete">
        /// When <c>.T.</c>, delete the .DBF file (and companion .FPT/.CDX) from disk.
        /// </param>
        /// <param name="lRecycle">
        /// When <c>.T.</c>, move the file to the Recycle Bin instead of deleting.
        /// <note>Currently treated the same as <paramref name="lDelete"/> (shell API not yet implemented).</note>
        /// </param>
        /// <returns><c>.T.</c> on success; <c>.F.</c> otherwise.</returns>
        STATIC METHOD RemoveTable(cName AS STRING, lDelete AS LOGIC, lRecycle AS LOGIC) AS LOGIC
            VfpTransactionManager.ThrowIfInTransaction("REMOVE TABLE")
            LOCAL oActiveDbc := DbcManager.ActiveDatabase AS DbcDatabase
            IF oActiveDbc == NULL_OBJECT
                Fail(Error{"REMOVE TABLE: no active database (use SET DATABASE TO first)"})
                RETURN FALSE
            ENDIF

            // Locate the table in the in-memory cache to get its ObjectID
            LOCAL oTable := oActiveDbc:FindTable(cName) AS DbcTable
            IF oTable == NULL_OBJECT
                Fail(Error{"REMOVE TABLE: table '" + cName + "' not found in active database"})
                RETURN FALSE
            ENDIF
            LOCAL nTableId := (INT) oTable:ObjectID AS INT

            VAR child := oActiveDbc:FindReferencingTable(oTable)
            IF child != NULL
                VAR failure := Error{"Table " + oTable:ObjectName + " is referenced in a relation."}
                failure:SubCode := 1577u
                Fail(failure)
                RETURN FALSE
            ENDIF

            // Determine physical .DBF path (needed for backlink zeroing and optional deletion)
            LOCAL cDbfPath := oTable:Path AS STRING
            IF String.IsNullOrEmpty(cDbfPath)
                // Path not stored in DBC — fall back to: same directory as DBC, same name as table
                cDbfPath := System.IO.Path.Combine( ;
                    System.IO.Path.GetDirectoryName(oActiveDbc:FileName), ;
                    cName + ".DBF")
            ELSEIF !System.IO.Path.IsPathRooted(cDbfPath)
                cDbfPath := System.IO.Path.Combine( ;
                    System.IO.Path.GetDirectoryName(oActiveDbc:FileName), ;
                    cDbfPath)
            ENDIF
            cDbfPath := System.IO.Path.GetFullPath(cDbfPath)

            // ── Remove Table + all child records from the DBC ──────────────────
            LOCAL lOk := DbcManager._RemoveObjectRecords(oActiveDbc, nTableId) AS LOGIC

            IF lOk
                // ── Zero the backlink in the DBF header ────────────────────────
                IF System.IO.File.Exists(cDbfPath)
                    IF CoreDb.UseArea(TRUE, "DBFVFP", cDbfPath, "_REMTBL_", FALSE, FALSE)
                        LOCAL nArea := RuntimeState.Workareas:CurrentWorkarea:Area AS DWORD
                        LOCAL oRddVal := NULL AS OBJECT
                        IF CoreDb.Info(DBI_RDD_OBJECT, REF oRddVal) .AND. oRddVal IS IVfpLinked VAR vfp
                            vfp:WriteBacklink("")           // zero = free table again
                            IF vfp IS IRdd VAR rdd
                                rdd:Flush()
                            ENDIF
                        ENDIF
                        CoreDb.Select(nArea, OUT NULL)
                        CoreDb.CloseArea()
                    ENDIF

                    // ── Optionally delete / recycle the .DBF and companions ────
                    // TODO: RECYCLE should use Shell32 SHFileOperation to move to the
                    //       Recycle Bin.  Until then it is treated the same as DELETE.
                    IF lDelete .OR. lRecycle
                        LOCAL cBase := System.IO.Path.Combine( ;
                            System.IO.Path.GetDirectoryName(cDbfPath), ;
                            System.IO.Path.GetFileNameWithoutExtension(cDbfPath)) AS STRING
                        TRY
                            System.IO.File.Delete(cDbfPath)
                            LOCAL cMemo := cBase + ".FPT" AS STRING
                            IF System.IO.File.Exists(cMemo)
                                System.IO.File.Delete(cMemo)
                            ENDIF
                            LOCAL cIdx := cBase + ".CDX" AS STRING
                            IF System.IO.File.Exists(cIdx)
                                System.IO.File.Delete(cIdx)
                            ENDIF
                        CATCH e AS Exception
                            Fail(e)
                            lOk := FALSE
                        END TRY
                    ENDIF
                ENDIF

                // Reload the DBC in-memory cache
                oActiveDbc:Reload()
            ENDIF
            RETURN lOk

        /// <summary>
        /// Implements VFP <c>RENAME TABLE OldName TO NewName</c>.
        /// Changes the logical name (OBJECTNAME) of a table entry inside the DBC.
        /// The physical .DBF file is not renamed.
        /// </summary>
        /// <param name="cOldName">Current logical name of the table in the DBC.</param>
        /// <param name="cNewName">New logical name to assign.</param>
        /// <returns><c>.T.</c> on success; <c>.F.</c> otherwise.</returns>
        STATIC METHOD RenameTable(cOldName AS STRING, cNewName AS STRING) AS LOGIC
            VfpTransactionManager.ThrowIfInTransaction("RENAME TABLE")
            LOCAL oActiveDbc := DbcManager.ActiveDatabase AS DbcDatabase
            IF oActiveDbc == NULL_OBJECT
                Fail(Error{"RENAME TABLE: no active database (use SET DATABASE TO first)"})
                RETURN FALSE
            ENDIF

            LOCAL oTable := oActiveDbc:FindTable(cOldName) AS DbcTable
            IF oTable == NULL_OBJECT
                Fail(Error{"RENAME TABLE: table '" + cOldName + "' not found in active database"})
                RETURN FALSE
            ENDIF
            LOCAL nTableId := (INT) oTable:ObjectID AS INT

            // Find the Table record in the DBC by ObjectID and update OBJECTNAME
            LOCAL lOk := DbcManager.DoForDatabase({ =>
                LOCAL nOld AS DWORD
                CoreDb.Select(oActiveDbc:Area, OUT nOld)
                CoreDb.GoTop()
                LOCAL lFound := FALSE AS LOGIC
                DO WHILE ! CoreDb.Eof()
                    LOCAL oId := NULL AS OBJECT
                    CoreDb.FieldGet(DbcObject.POS_OBJECTID, REF oId)
                    IF (INT) oId == nTableId
                        CoreDb.FieldPut(DbcObject.POS_OBJECTNAME, (OBJECT) cNewName)
                        lFound := TRUE
                        EXIT
                    ENDIF
                    CoreDb.Skip(1)
                ENDDO
                IF lFound
                    CoreDb.Commit()
                ENDIF
                CoreDb.Select(nOld, OUT NULL)
                RETURN lFound
                }) AS LOGIC

            IF lOk
                oActiveDbc:Reload()
            ENDIF
            RETURN lOk

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcManager.FindDatabase/*" />
        STATIC METHOD FindDatabase(cFileName as STRING) AS DbcDatabase
            LOCAL normalizedFileName := System.IO.Path.GetFullPath(cFileName) AS STRING
            FOREACH var oDb in Databases
                IF String.Compare(System.IO.Path.GetFullPath(oDb:FileName), normalizedFileName, TRUE) == 0
                    RETURN oDb
                ENDIF
            NEXT
            RETURN NULL_OBJECT

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcManager.FindDatabaseByName/*" />
        STATIC METHOD FindDatabaseByName(cName as STRING) AS DbcDatabase
            FOREACH var oDb in Databases
                IF String.Compare(oDb:Name, cName, TRUE) == 0
                    RETURN oDb
                ENDIF
            NEXT
            RETURN NULL_OBJECT

        [DebuggerStepThroughAttribute];
        INTERNAL STATIC METHOD DoForDatabase<T>(action AS @@Func<T>) AS T
            LOCAL old as DataSession
            old := RuntimeState.Workareas
            if old != DbcDataSession
                RuntimeState.SetDataSession(DbcDataSession)
            ENDIF
            TRY
                RETURN action()
            CATCH e AS Error
                Fail(e)
            FINALLY
                IF old != DbcDataSession
                    RuntimeState.SetDataSession(old)
                ENDIF
            END TRY
            RETURN DEFAULT(T)

        INTERNAL STATIC METHOD Fail(e AS Exception) AS VOID
            RuntimeState.LastRddError := e

        STATIC METHOD Activate(oDbc as DbcDatabase) AS DbcDatabase
            LOCAL old as DbcDatabase
            old := ActiveDatabase
            IF old != NULL_OBJECT
                old:Active := FALSE
            ENDIF
            ActiveDatabase := oDbc
            IF oDbc != NULL_OBJECT
                oDbc:Active := TRUE
            ENDIF
            RETURN old

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcManager.CreateDatabase/*" />
        STATIC METHOD CreateDatabase(cFileName as STRING) AS LOGIC
            VfpTransactionManager.ThrowIfInTransaction("CREATE DATABASE")
            IF FindDatabase(cFileName) != NULL_OBJECT
                RETURN FALSE
            ENDIF
            LOCAL created AS LOGIC
            created := DbcManager.DoForDatabase({ =>
                LOCAL lOk as LOGIC
                LOCAL lOpen AS LOGIC
                LOCAL cIndex as STRING
                cIndex := System.IO.Path.ChangeExtension(cFileName, ".DCX")
                IF System.IO.File.Exists(cIndex)
                    System.IO.File.Delete(cIndex)
                ENDIF
                var old := RuntimeState.MemoBlockSize
                RuntimeState.MemoBlockSize := 64
                lOk := CoreDb.Create(cFileName, DbcStructure, "DBFVFP",TRUE,"XXDBCXX","",FALSE, FALSE)
                RuntimeState.MemoBlockSize := old
                IF lOk
                    lOk := CoreDb.UseArea(TRUE, "DBFVFP",cFileName, "", FALSE,FALSE)
                ENDIF
                lOpen := lOk
                cIndex := System.IO.Path.ChangeExtension(cFileName, ".DCX")
                local oInfo as DbOrderCondInfo
                oInfo := DbOrderCondInfo{}
                oInfo:ForExpression := ".NOT. DELETED()"
                IF lOk
                    CoreDb.OrdCondSet(oInfo)
                    lOk := CoreDb.OrdCreate(cIndex, DbcObject.OBJECTNAME_ORDER,DbcObject.OBJECTNAME_EXPR, NULL, FALSE,oInfo)
                ENDIF
                IF lOk
                    CoreDb.OrdCondSet(oInfo)
                    lOk := CoreDb.OrdCreate(cIndex, DbcObject.OBJECTTYPE_ORDER,DbcObject.OBJECTTYPE_EXPR, NULL, FALSE, oInfo)
                ENDIF
                IF lOk
                    _writeRecord(<OBJECT>{1,1,"Database","Database"})
                    var props := DatabasePropertyCollection{}
                    props:Add(DatabasePropertyType.Version, 10)
                    props:Add(DatabasePropertyType.Comment,"This database was created with X#")
                    CoreDb.FieldPutBytes(5, props:SaveToMemo())
                    _writeRecord(<OBJECT>{2,1,"Database","TransactionLog"})
                    _writeRecord(<OBJECT>{3,1,"Database","StoredProceduresSource"})
                    _writeRecord(<OBJECT>{4,1,"Database","StoredProceduresObject"})
                    _writeRecord(<OBJECT>{5,1,"Database","StoredProceduresDependencies"})
                    CoreDb.Commit()
                ENDIF
                IF lOpen
                    CoreDb.CloseArea()
                ENDIF
                RETURN lOk
                })
            IF !created
                RETURN FALSE
            ENDIF
            RETURN DbcManager.Open(cFileName, FALSE, FALSE, FALSE)


        PRIVATE STATIC METHOD _writeRecord(data AS OBJECT[], preserveLocks := FALSE AS LOGIC) AS VOID
            IF !CoreDb.Append(!preserveLocks)
                THROW Error{"Could not append database catalog record"}
            ENDIF
            FOR var nField := 0 to data:Length-1
                IF !CoreDb.FieldPut((DWORD)nField + 1, data[nField])
                    THROW Error{"Could not write database catalog record"}
                ENDIF
            NEXT
            RETURN
        PRIVATE STATIC _dbcFields as RddFieldInfo[]

        PRIVATE STATIC PROPERTY DbcStructure AS RddFieldInfo[]
            GET
            IF _dbcFields == NULL
                LOCAL aFields as List<RddFieldInfo>
                aFields := List<RddFieldInfo>{}
                aFields:Add(RddFieldInfo{"OBJECTID","I", 4, 0})
                aFields:Add(RddFieldInfo{"PARENTID","I", 4, 0})
                aFields:Add(RddFieldInfo{"OBJECTTYPE","C", 10, 0})
                aFields:Add(RddFieldInfo{"OBJECTNAME","C", 128, 0})
                aFields:Add(RddFieldInfo{"PROPERTY","M:B", 4, 0})
                aFields:Add(RddFieldInfo{"CODE","M:B", 4, 0})
                aFields:Add(RddFieldInfo{"RIINFO","C", 6, 0})
                aFields:Add(RddFieldInfo{"USER","M", 4, 0})
                _dbcFields := aFields:ToArray()
            ENDIF
            RETURN _dbcFields
            END GET
        END PROPERTY

    END CLASS

    /// <summary>Class that stores information about a database.</summary>
    /// <remarks>When opened the list of tables, views and connections is populated. Fields, relations etc are not read.</remarks>
    [DebuggerDisplay("{ObjectType,nq} {Name}")];
    CLASS DbcDatabase INHERIT DbcObject
        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcDatabase.Active/*" />
        PROPERTY Active         AS LOGIC AUTO
        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcDatabase.Area/*" />
        PROPERTY Area           AS DWORD AUTO
        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcDatabase.Name/*" />
        PROPERTY Name           AS STRING AUTO
        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcDatabase.FileName/*" />
        PROPERTY FileName       AS STRING AUTO

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcDatabase.Tables/*" />
        PROPERTY Tables         as ICollection<DbcTable> GET _tables:Values
        PRIVATE _tables         AS Dictionary<String, DbcTable>

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcDatabase.Connections/*" />
        PROPERTY Connections as ICollection<DbcConnection>  GET _connections:Values
        PRIVATE _connections    AS Dictionary<String, DbcConnection>

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcDatabase.Views/*" />
        PROPERTY Views          AS ICollection<DbcView> GET _views:Values
        PRIVATE _views          AS Dictionary<String, DbcView>

        PRIVATE _other          AS Dictionary<String, DbcObject>

        INTERNAL CONSTRUCTOR(cName as STRING, cFileName as STRING, nArea as DWORD)
            SELF:_tables         := Dictionary<String, DbcTable>{StringComparer.OrdinalIgnoreCase}
            SELF:_views          := Dictionary<String, DbcView>{StringComparer.OrdinalIgnoreCase}
            SELF:_connections    := Dictionary<String, DbcConnection>{StringComparer.OrdinalIgnoreCase}
            SELF:_other          := Dictionary<String, DbcObject>{StringComparer.OrdinalIgnoreCase}
            SELF:Name           := cName
            SELF:FileName       := cFileName
            SELF:Area           := nArea
            SELF:Active         := FALSE
            RETURN


        PRIVATE METHOD FindObject<T>(oColl as Dictionary<String, T>, cName as STRING) AS T WHERE T IS DbcObject
            if oColl:TryGetValue(cName, out var oObject)
                oObject:GetData()
                RETURN oObject
            ENDIF
            RETURN NULL

        PRIVATE METHOD FindObject<T>(oColl as List<T>, cName as STRING) AS T WHERE T IS DbcObject
            FOREACH var oObject in oColl
                IF String.Compare(oObject:ObjectName, cName,TRUE) == 0
                    oObject:GetData()
                    RETURN oObject
                ENDIF
            NEXT
            RETURN NULL
        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcDatabase.FindConnection/*" />
        PUBLIC METHOD FindConnection(cConnection as STRING) AS DbcConnection
            RETURN SELF:FindObject(SELF:_connections, cConnection)

        /// <summary>Finds another table whose persistent relationship references the given table.</summary>
        PUBLIC METHOD FindReferencingTable(parent AS DbcTable) AS DbcTable
            FOREACH VAR child IN SELF:Tables
                IF child:ObjectID == parent:ObjectID
                    LOOP
                ENDIF
                child:GetData()
                IF child:Relations:Exists({ relation => ;
                    String.Equals(relation:ParentTable, parent:ObjectName, StringComparison.OrdinalIgnoreCase) })
                    RETURN child
                ENDIF
            NEXT
            RETURN NULL

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcDatabase.FindTable/*" />
        PUBLIC METHOD FindTable(cTable as STRING) AS DbcTable
            // Primary lookup by OBJECTNAME (logical alias)
            IF _tables:TryGetValue(cTable, OUT VAR oTable)
                oTable:GetData()
                RETURN oTable
            ENDIF
            // Fallback: match by physical filename from the Path property.
            // Handles cases where the logical name (OBJECTNAME) differs from the filename,
            // e.g. "tblstorage_area" (OBJECTNAME) vs "tblstorage area.dbf" (real file).
            FOREACH VAR t IN _tables:Values
                VAR path := t:Path
                IF ! String.IsNullOrEmpty(path)
                    IF String.Compare(System.IO.Path.GetFileNameWithoutExtension(path), cTable, TRUE) == 0
                        t:GetData()
                        RETURN t
                    ENDIF
                ENDIF
            NEXT
            RETURN NULL

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcDatabase.FindView/*" />
        PUBLIC METHOD FindView(cView as STRING) AS DbcView
            RETURN SELF:FindObject(SELF:_views, cView)

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcDatabase.GetData/*" />
        OVERRIDE METHOD GetData() AS VOID
            var aChildren := SELF:LoadChildren(SELF:Area)
            FOREACH var oChild in aChildren
                IF oChild is DbcTable VAR oTable
                    _tables:Add(oChild:ObjectName, oTable)
                ELSEIF oChild is DbcView VAR oView
                    _views:Add(oChild:ObjectName, oView)
                ELSEIF oChild is DbcConnection VAR oConn
                    _connections:Add(oChild:ObjectName, oConn)
                ELSEIF oChild is DbcObject
                    IF oChild:ObjectName == NAME_DATABASE
                        SELF:Properties := oChild:Properties
                        SELF:ObjectName := oChild:ObjectName
                        SELF:ObjectType := oChild:ObjectType
                    ELSE
                        _other:Add(oChild:ObjectName, oChild)
                    ENDIF
                ENDIF
            NEXT

        /// <summary>
        /// Clears the in-memory table/view/connection caches and re-reads all
        /// children from the DBC work area.  Call this after structural changes
        /// such as <c>ADD TABLE</c> or <c>REMOVE TABLE</c>.
        /// </summary>
        INTERNAL METHOD Reload() AS VOID
            _tables:Clear()
            _views:Clear()
            _connections:Clear()
            _other:Clear()
            SELF:GetData()

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcDatabase.GetProp/*" />
        PUBLIC METHOD GetProp(cName as STRING, cType as STRING, cProp as STRING) AS OBJECT
            SWITCH cType:ToLower()
            CASE "connection"
                var conn := SELF:FindConnection(cName)
                IF conn != NULL
                    RETURN conn:Properties:GetValue(cProp)
                ELSE
                    THROW Error.ArgumentError(__FUNCTION__, nameof(cName), "Could not find Connection '"+cName+"'")
                ENDIF
            CASE "database"
                RETURN NULL
            CASE "field"
                var names := cName:Split( '.')
                if (names:Length == 1)
                    THROW Error.ArgumentError(__FUNCTION__, nameof(cName), "Field Name must be specified as <Table>.FieldName or <View>.FieldName")
                ENDIF
                LOCAL fields := NULL as List<DbcField>
                var table := SELF:FindTable(names[0]:Trim())
                if table != NULL
                    fields := table:Fields
                else
                    var view := SELF:FindView(names[0]:Trim())
                    if view != NULL
                        fields := view:Fields
                    endif
                endif
                if fields == null
                    THROW Error.ArgumentError(__FUNCTION__, nameof(cName), "Could not find table or view '"+names[0]+"'")
                endif
                var oField := SELF:FindObject(fields, names[1]:Trim())
                if oField != NULL
                    RETURN oField:Properties:GetValue(cProp)
                ELSE
                    THROW Error.ArgumentError(__FUNCTION__, nameof(cName), "Could not find field '"+cName+"'")
                endif

            CASE "table"
                var table := SELF:FindTable(cName)
                IF table != NULL
                    RETURN table:Properties:GetValue(cProp)
                ELSE
                    THROW Error.ArgumentError(__FUNCTION__, nameof(cName), "Could not find Table '"+cName+"'")
                ENDIF
            CASE "view"
                var view := SELF:FindView(cName)
                IF view != NULL
                    RETURN view:Properties:GetValue(cProp)
                ELSE
                    THROW Error.ArgumentError(__FUNCTION__, nameof(cName), "Could not find View '"+cName+"'")
                ENDIF
            END SWITCH
            RETURN NULL

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcDatabase.SetProp/*" />
        PUBLIC METHOD SetProp(cName as STRING, cType as STRING, cProp as STRING, ePropertyValue as OBJECT) AS LOGIC
            // check for readonly
            // check for shared. When shared make sure that DBC has not been changed in the meantime
            // finally set/add the property and persist the property to the DBC file.
            RETURN FALSE


    END CLASS

    /// <include file="XSharp.Core.Docs.xml" path="doc/DbcTable/*" />
    CLASS DbcTable INHERIT DbcObject
        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcTable.Fields/*" />
        PROPERTY Fields     AS List<DbcField> AUTO
        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcTable.Indexes/*" />
        PROPERTY Indexes    AS List<DbcIndex> AUTO
        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcTable.Relations/*" />
        PROPERTY Relations  AS List<DbcRelation> AUTO
        PRIVATE _loaded     AS LOGIC
        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcTable.Database/*" />
        PROPERTY Database   As DbcDatabase GET (DbcDatabase) SELF:Parent
        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcTable.Path/*" />
        PROPERTY Path       as STRING GET Properties:GetValue<STRING>(DatabasePropertyType.Path)
        CONSTRUCTOR()
            SUPER()
            SELF:Fields     := List<DbcField>{}
            SELF:Indexes    := List<DbcIndex>{}
            SELF:Relations  := List<DbcRelation>{}
            SELF:_loaded    := FALSE

        OVERRIDE METHOD GetData() AS VOID
            IF ! self:_loaded
                var aChildren := SELF:LoadChildren(Database:Area)
                FOREACH var oChild in aChildren
                    IF oChild is DbcField VAR oField
                        Fields:Add(oField)
                    ELSEIF oChild is DbcIndex VAR oIndex
                        Indexes:Add(oIndex)
                    ELSEIF oChild is DbcRelation VAR oRelation
                        Relations:Add(oRelation)
                    ELSE
                        NOP
                    ENDIF
                NEXT
                self:_loaded := TRUE
            ENDIF
            RETURN


    END CLASS

    /// <include file="XSharp.Core.Docs.xml" path="doc/DbcView/*" />
    CLASS DbcView INHERIT DbcObject
        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcView.Fields/*" />
        PROPERTY Fields     AS List<DbcField> AUTO
        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcView.Database/*" />
        PROPERTY Database   As DbcDatabase GET (DbcDatabase) SELF:Parent

        PRIVATE _loaded     AS LOGIC
        CONSTRUCTOR
            SUPER()
            SELF:Fields     := List<DbcField>{}
            SELF:_loaded    := FALSE

        OVERRIDE METHOD GetData() AS VOID
            IF ! self:_loaded
                var aChildren := SELF:LoadChildren(Database:Area)
                FOREACH var oChild in aChildren
                    IF oChild is DbcField VAR oField
                        Fields:Add(oField)
                    ELSE
                        NOP
                    ENDIF
                NEXT
            ENDIF
            RETURN
    END CLASS

    /// <include file="XSharp.Core.Docs.xml" path="doc/DbcField/*" />
    CLASS DbcField INHERIT DbcObject
        CONSTRUCTOR
            SUPER()
    END CLASS

    /// <include file="XSharp.Core.Docs.xml" path="doc/DbcIndex/*" />
    CLASS DbcIndex INHERIT DbcObject
        CONSTRUCTOR
            SUPER()
    END CLASS

    /// <include file="XSharp.Core.Docs.xml" path="doc/DbcConnection/*" />
    CLASS DbcConnection INHERIT DbcObject
        CONSTRUCTOR
            SUPER()
    END CLASS

    /// <include file="XSharp.Core.Docs.xml" path="doc/DbcRelation/*" />
    CLASS DbcRelation INHERIT DbcObject
        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcRelation.RIInfo/*" />
        PROPERTY RIInfo AS STRING AUTO
        PROPERTY ChildTag AS STRING GET SELF:Properties:GetValue<STRING>(DatabasePropertyType.RelatedChild)
        PROPERTY ParentTable AS STRING GET SELF:Properties:GetValue<STRING>(DatabasePropertyType.RelatedTable)
        PROPERTY ParentTag AS STRING GET SELF:Properties:GetValue<STRING>(DatabasePropertyType.RelatedTag)
        CONSTRUCTOR
            SUPER()
        OVERRIDE METHOD Read() AS LOGIC
            IF SUPER:Read()
                SELF:RIInfo := ((STRING) SELF:ReadField(POS_RIINFO)):Trim()
                RETURN TRUE
            ENDIF
            RETURN FALSE


    END CLASS
    /// <include file="XSharp.Core.Docs.xml" path="doc/DbcOther/*" />
    CLASS DbcOther INHERIT DbcObject
        PROPERTY Code   AS Byte[] AUTO
        PROPERTY Source AS STRING AUTO

        OVERRIDE METHOD Read() AS LOGIC
          IF SUPER:Read()
                SELF:Code   := (BYTE[]) SELF:ReadField(POS_CODE)
                IF SELF:ObjectName == REC_SPSOURCE
                    IF SELF:Code != NULL .and. SELF:Code:Length > 8
                        SELF:Source := RuntimeState.WinEncoding:GetString(SELF:Code, 8, SELF:Code:Length-8)
                    ELSE
                        SELF:Source := ""
                    ENDIF

                ENDIF
                RETURN TRUE
          ENDIF
          RETURN FALSE

    END CLASS


    /// <summary>Base class for objects read from the Database Container</summary>
    [DebuggerDisplay("{ObjectType,nq} {ObjectName}")];
    ABSTRACT CLASS DbcObject
        INTERNAL CONST POS_OBJECTID        := 1 AS DWORD
        INTERNAL CONST POS_PARENTID        := 2 AS DWORD
        INTERNAL CONST POS_OBJECTTYPE      := 3 AS DWORD
        INTERNAL CONST POS_OBJECTNAME      := 4 AS DWORD
        INTERNAL CONST POS_PROPERTY        := 5 AS DWORD
        INTERNAL CONST POS_CODE            := 6 AS DWORD
        INTERNAL CONST POS_RIINFO          := 7 AS DWORD
        INTERNAL CONST POS_USER            := 8 AS DWORD
        INTERNAL CONST OBJECTNAME_ORDER    := "OBJECTNAME" AS STRING
        INTERNAL CONST OBJECTNAME_EXPR     := "STR(parentid)+objecttype+LOWER(objectname)" AS STRING
        INTERNAL CONST OBJECTTYPE_ORDER    := "OBJECTTYPE" AS STRING
        INTERNAL CONST OBJECTTYPE_EXPR     := "STR(parentid)+objecttype" AS STRING
        INTERNAL CONST NAME_TABLE          := "Table" AS STRING
        INTERNAL CONST NAME_DATABASE       := "Database" AS STRING
        INTERNAL CONST NAME_VIEW           := "View" AS STRING
        INTERNAL CONST NAME_CONNECTION     := "Connection" AS STRING
        INTERNAL CONST NAME_FIELD          := "Field" AS STRING
        INTERNAL CONST NAME_INDEX          := "Index" AS STRING
        INTERNAL CONST NAME_RELATION       := "Relation" AS STRING
        INTERNAL CONST REC_SPSOURCE        := "StoredProceduresSource" as STRING
        INTERNAL CONST REC_SPCode          := "StoredProceduresObject" as STRING


        PROPERTY ObjectID AS LONG AUTO
        PROPERTY ParentID AS LONG AUTO
        PROPERTY ObjectType AS STRING AUTO
        PROPERTY ObjectName AS STRING AUTO
        PROPERTY Parent     AS OBJECT AUTO
        PROPERTY ObjectKey  AS STRING GET ObjectID:ToString():PadLeft(10,' ')
        PROPERTY Properties AS DatabasePropertyCollection
            GET
                if _lazyProperties == NULL
                    _lazyProperties := DatabasePropertyCollection{}
                endif
                return _lazyProperties
            END GET
            SET
                _lazyProperties := value
            END SET
        END PROPERTY
        PRIVATE _lazyProperties  := NULL as DatabasePropertyCollection
        PROPERTY HasProperties as LOGIC GET _lazyProperties != NULL

        CONSTRUCTOR
            Properties := DatabasePropertyCollection{}
        VIRTUAL METHOD Read() AS LOGIC
            // Assume current area is the DBC
            TRY
                SELF:ObjectID   := (INT) SELF:ReadField(POS_OBJECTID)
                SELF:ParentID   := (INT) SELF:ReadField(POS_PARENTID)
                SELF:ObjectType := ((STRING) SELF:ReadField(POS_OBJECTTYPE)):Trim()
                SELF:ObjectName := ((STRING) SELF:ReadField(POS_OBJECTNAME)):Trim()
                SELF:DecodeProperties()
            CATCH  as Exception
                RETURN FALSE
            END TRY
            RETURN TRUE

        METHOD ReadChild() AS DbcObject
            VAR cType := (STRING) SELF:ReadField(POS_OBJECTTYPE)
            cType := cType:Trim()
            SWITCH cType
            CASE NAME_TABLE
                RETURN DbcTable{}
            CASE NAME_VIEW
                RETURN DbcView{}
            CASE NAME_CONNECTION
                RETURN DbcConnection{}
            CASE NAME_FIELD
                RETURN DbcField{}
            CASE NAME_INDEX
                RETURN DbcIndex{}
            CASE NAME_RELATION
                RETURN DbcRelation{}
            CASE NAME_DATABASE
            OTHERWISE
                RETURN DbcOther{}
            END SWITCH


        METHOD ReadField (nField as DWORD) AS OBJECT
            LOCAL oValue := NULL AS OBJECT
            IF CoreDb.FieldGet(nField, REF oValue)
                RETURN oValue
            ENDIF
            THROW RuntimeState.LastRddError

        METHOD DecodeProperties() AS VOID
            var oValue := SELF:ReadField(POS_PROPERTY)
            if (oValue is byte[] VAR bProps)
                bProps := (byte[]) oValue
                SELF:Properties:FillFromMemo(bProps)
            ELSEIF oValue is string VAR strValue
                 NOP
            ELSE
                 NOP
            ENDIF

            RETURN


        METHOD LoadChildren (nArea as DWORD) AS IList<DbcObject>
            RETURN DbcManager.DoForDatabase( { =>
                LOCAL nOld as DWORD
                LOCAL lOk as LOGIC
                VAR aChildren := List<DbcObject>{}
                lOk := CoreDb.Select(nArea, OUT nOld)
                lOk := CoreDb.OrdSetFocus(NULL, OBJECTTYPE_ORDER)
                lOk := CoreDb.Seek(SELF:ObjectKey,FALSE,FALSE)
                IF lOk
                    DO WHILE ! CoreDb.Eof()
                        VAR iValue := (INT) SELF:ReadField(POS_PARENTID)
                        IF iValue != SELF:ObjectID
                            EXIT
                        ENDIF
                        IF ! CoreDb.Deleted()
                            var oChild := SELF:ReadChild()
                            IF oChild != NULL_OBJECT
                                oChild:Read()
                                oChild:Parent := SELF
                                aChildren:Add(oChild)
                            ENDIF
                        ENDIF
                        CoreDb.Skip(1)
                    ENDDO
                ENDIF
                CoreDb.Select(nOld, OUT NULL)
                RETURN aChildren
                })


        VIRTUAL METHOD GetData() AS VOID
            RETURN


    END CLASS
END NAMESPACE


/// <include file="XSharp.Core.Docs.xml" path="doc/Dbc/*" />
STATIC CLASS XSharp.RDD.Dbc

    /// <include file="XSharp.Core.Docs.xml" path="doc/Dbc.Open/*" />
    STATIC METHOD Open(cFileName AS STRING, lShared AS LOGIC, lReadOnly as LOGIC, lValidate as LOGIC) AS LOGIC
        LOCAL lOpen := FALSE as LOGIC
        cFileName := DbcManager.ExtendDbName(cFileName)
        IF File(cFileName)
            lOpen := DbcManager.Open(cFileName, lShared, lReadOnly,lValidate)
        ENDIF
        RETURN lOpen

    /// <include file="XSharp.Core.Docs.xml" path="doc/Dbc.FindDatabase/*" />
    STATIC METHOD FindDatabase(cFileName as STRING) AS DbcDatabase
        LOCAL oDb as DbcDatabase
        oDb := DbcManager.FindDatabase(cFileName)
        RETURN oDb

    STATIC METHOD CreateView(cName as STRING, cConnection := "" as STRING, lRemote := FALSE as LOGIC, lShared := FALSE as LOGIC, sSelect := "" as STRING) AS VOID
        IF lRemote .OR. lShared .OR. !String.IsNullOrEmpty(cConnection)
            THROW Error{"CREATE VIEW currently supports local, non-shared views only"}
        ENDIF
        IF String.IsNullOrWhiteSpace(sSelect)
            THROW Error{"CREATE VIEW requires an AS SELECT statement"}
        ENDIF
        IF !DbcManager.AddView(cName, sSelect, NULL)
            THROW Error{"Could not create view: " + cName}
        ENDIF
        RETURN
    /// <include file="XSharp.Core.Docs.xml" path="doc/Dbc.Create/*" />
    STATIC METHOD Create(cFileName as STRING) AS LOGIC
        cFileName := DbcManager.ExtendDbName(cFileName)
        RETURN DbcManager.CreateDatabase(cFileName)


    /// <include file="XSharp.Core.Docs.xml" path="doc/Dbc.Select/*" />
    STATIC METHOD Select(cDatabaseName as STRING) AS DbcDatabase
        LOCAL oDb as DbcDatabase
        oDb := DbcManager.FindDatabaseByName(cDatabaseName)
        DbcManager.Activate(oDb)
        RETURN oDb

    STATIC METHOD Delete(cDatabaseName as STRING, lDeleteTables as LOGIC, lRecycle as LOGIC) AS LOGIC
        VfpTransactionManager.ThrowIfInTransaction("DELETE DATABASE")
//         LOCAL lOpen := FALSE as LOGIC
//         local cTables   AS List<String>
//         cFileName := DbcManager.ExtendDbName(cFileName)
//         var db := DbcManager.FindDatabase(cFileName)
//         IF lDeleteTables
//             if db == NULL
//                 DbcManager.Open(cFileName, FALSE,FALSE,FALSE)
//                 db := DbcManager.FindDatabase(cFileName)
//             ENDIF
//             if db != NULL
//                 FOREACH var table in db:Tables
//                     var name := table:ObjectName
//                     var Path := table:Path
//                     if Path != NULL
//                         name := System.IO.Path.Combine(Path, name)
//                     endif
//                     cTables:Add(name)
//                 NEXT
//                 DbcManager.Close(cFileName)
//             ENDIF
//             FOREACH var name in cTables
//                 if File(name)
//                     if lRecycle
//                         System.IO.File.Move(name, name+".old")
//                     else
//                         System.IO.File.Delete(name)
//                     endif
//                 endif
//             NEXT
//         ENDIF
        RETURN FALSE



    /// <include file="XSharp.Core.Docs.xml" path="doc/Dbc.Select_2/*" />
    STATIC METHOD Select() AS VOID
        DbcManager.Activate(NULL)
        RETURN

    /// <include file="XSharp.Core.Docs.xml" path="doc/Dbc.IsUsed/*" />
    STATIC METHOD IsUsed(cDatabaseName as STRING) AS LOGIC
        VAR oDb := DbcManager.FindDatabaseByName(cDatabaseName)
        RETURN oDb != NULL


    /// <include file="XSharp.Core.Docs.xml" path="doc/Dbc.GetCurrent/*" />
    STATIC METHOD GetCurrent() AS DbcDatabase
        RETURN DbcManager.ActiveDatabase


    /// <include file="XSharp.Core.Docs.xml" path="doc/Dbc.IsValidPropertyName/*" />
    STATIC METHOD IsValidPropertyName(cProp as STRING) AS LOGIC
        RETURN DatabasePropertyCollection.IsValidProperty(cProp)


    /// <include file="XSharp.Core.Docs.xml" path="doc/Dbc.IsValidObjectType/*" />
    STATIC METHOD IsValidObjectType(cType as STRING) AS LOGIC
    SWITCH cType:ToLower()
        CASE "connection"
        CASE "database"
        CASE "field"
        CASE "table"
        CASE "view"
            return TRUE
    END SWITCH
    RETURN FALSE

    STATIC METHOD Close(lAll AS LOGIC) AS LOGIC
        // todo: close all DBC files.
        RETURN TRUE

    /// <include file="XSharp.Core.Docs.xml" path="doc/Dbc.Close/*" />
    STATIC METHOD Close(cName as STRING) AS LOGIC
        RETURN DbcManager.Close(cName)

    /// <include file="XSharp.Core.Docs.xml" path="doc/Dbc.Dump/*" />
    STATIC METHOD Dump(cName as STRING) AS LOGIC
    VAR oDb := DbcManager.FindDatabaseByName(cName)
    IF oDb != NULL
        ? "Database info"
        ? "Name    : ", oDb:Name
        ? "FileName: ", oDb:FileName
        ? "Properties:"
        FOREACH VAR oProp in oDb:Properties
            ? "  ",oProp:Key, oProp:Value
        NEXT
        ? "List of Tables"
        FOREACH var oTable in oDb:Tables
            ? "  ", oTable:ObjectName
             DumpProperties(4, oTable:Properties)
            oTable:GetData()
            ? "  ","Fields"
            FOREACH VAR oField in oTable:Fields
                ? "    ",oField:ObjectName
                DumpProperties(6, oField:Properties)
            NEXT
            if oTable:Indexes:Count > 0
                ? "  ","Indexes"
                FOREACH VAR oIndex in oTable:Indexes
                    ? "    ",oIndex:ObjectName
                    DumpProperties(6, oIndex:Properties)
                NEXT
            endif
            if oTable:Relations:Count > 0
            ? "  ","Relations"
            FOREACH VAR oRel in oTable:Relations
                ? "    ",oRel:ObjectName, oRel:RIInfo
                DumpProperties(6, oRel:Properties)
            NEXT
            endif
        NEXT
        ? "List of Views"
        FOREACH var oView in oDb:Views
            ? "  ",oView:ObjectName
            DumpProperties(4, oView:Properties)
            oView:GetData()
            ? "  ","Fields"
            FOREACH VAR oField in oView:Fields
                ? "    ",oField:ObjectName
                DumpProperties(6, oField:Properties)
            NEXT
        NEXT
        ? "List of Connections"
        FOREACH var oConn in oDb:Connections
            ? "  ",oConn:ObjectName
           DumpProperties(4, oConn:Properties)
        NEXT
    ELSE
        ? "Database not found"
    ENDIF
    RETURN oDb != NULL

    /// <include file="XSharp.Core.Docs.xml" path="doc/Dbc.DumpProperties/*" />
    STATIC METHOD DumpProperties(nSpace as LONG, Properties AS DatabasePropertyCollection) AS VOID
        var ws := String{' ', nSpace}
        FOREACH VAR oProp in Properties
            ? ws,oProp:Key, oProp:Value
        NEXT
        RETURN
END CLASS
