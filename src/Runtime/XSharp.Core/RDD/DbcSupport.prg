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
        STATIC PRIVATE INITONLY _syncRoot       AS OBJECT
        STATIC PRIVATE PROPERTY DbcDataSession  AS DataSession AUTO
        STATIC PUBLIC PROPERTY ActiveDatabase   AS DbcDatabase
            GET
                VAR session := RuntimeState.DataSession
                RETURN IIF(session != NULL, session:ActiveDatabase, NULL_OBJECT)
            END GET
            PRIVATE SET
                VAR session := RuntimeState.DataSession
                IF session != NULL
                    session:ActiveDatabase := VALUE
                ENDIF
            END SET
        END PROPERTY

        STATIC PROPERTY Databases AS IList<DbcDatabase>
            GET
                BEGIN LOCK _syncRoot
                    RETURN List<DbcDatabase>{_databases}
                END LOCK
            END GET
        END PROPERTY

        STATIC CONSTRUCTOR
            _syncRoot      := OBJECT{}
            _databases     := List<DbcDatabase>{}
            DbcDataSession := DataSession{0, "Datasession for Database Containers"}
            DbcDataSession:IsSystemSession := TRUE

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
            LOCAL existing := DbcManager.FindDatabase(cFileName) AS DbcDatabase
            IF existing != NULL_OBJECT
                DbcManager.Activate(existing)
                RETURN TRUE
            ENDIF
            LOCAL opened AS LOGIC
            opened := DbcManager.DoForDatabase({ =>
                VAR alreadyOpen := DbcManager.FindDatabase(cFileName)
                IF alreadyOpen != NULL_OBJECT
                    RETURN TRUE
                ENDIF
                LOCAL lOk := FALSE AS LOGIC
                VAR oldAutoOpen := RuntimeState.AutoOpen
                TRY
                    RuntimeState.AutoOpen := TRUE
                    lOk := CoreDb.UseArea(TRUE, "DBFVFP", cFileName, "", lShared, lReadOnly)
                FINALLY
                    RuntimeState.AutoOpen := oldAutoOpen
                END TRY
                LOCAL oValue := NULL AS OBJECT
                IF lOk .AND. CoreDb.Info(DBI_RDD_OBJECT, REF oValue)
                    VAR oRDD := (IRdd) oValue
                    IF oRDD IS IRawData VAR oRaw
                        oRaw:ReturnRawData := TRUE
                    ENDIF
                ENDIF
                IF lOk .AND. lValidate
                    lOk := ValidateStructure()
                    IF ! lOk
                        CoreDb.CloseArea()
                        VAR err := Error{"Database structure for file " + cFileName + " is not correct"}
                        THROW err
                    ENDIF
                ENDIF
                IF lOk
                    LOCAL name AS STRING
                    LOCAL area AS DWORD

                    name := RuntimeState.Workareas:CurrentWorkarea:Alias
                    area := RuntimeState.Workareas:CurrentWorkarea:Area
                    LOCAL oDb AS DbcDatabase
                    oDb := DbcDatabase{name, cFileName, area}
                    oDb:ObjectID := 1
                    oDb:GetData()
                    _databases:Add(oDb)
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
            LOCAL oDb := NULL_OBJECT AS DbcDatabase
            LOCAL lOk := FALSE AS LOGIC
            BEGIN LOCK _syncRoot
                oDb := FindDatabaseByName(cName)
                IF oDb != NULL
                    _databases:Remove(oDb)
                    lOk := DbcManager.DoForDatabase({ =>
                        CoreDb.Select(oDb:Area, OUT VAR nOld)
                        TRY
                            RETURN CoreDb.CloseArea()
                        FINALLY
                            IF nOld > 0
                                CoreDb.Select(nOld, OUT NULL)
                            ENDIF
                        END TRY
                        })
                ENDIF
            END LOCK
            IF oDb != NULL
                DataSession.ClearActiveDatabaseReference(oDb)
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
            DbTransactionManager.ThrowIfInTransaction("ADD TABLE")
            RETURN AddTable(cFileName, cLongName, NULL, FALSE)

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
            DbTransactionManager.ThrowIfInTransaction("ADD TABLE")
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

            RETURN ChangeTableLink(oActiveDbc, cFileName, NULL, preserveLocks, { table =>
                IF aLongFieldNames == NULL
                    aLongFieldNames := List<STRING>{}
                    FOR LOCAL nFld := 1 TO table:FieldCount
                        aLongFieldNames:Add(table:FieldName(nFld))
                    NEXT
                ENDIF
                IF !_RegisterTableInDbc(oActiveDbc, cLongName, aLongFieldNames, cFileName, TRUE, fieldProperties, tableProperties, candidateTags, relations)
                    THROW Error{"Could not register database table " + cLongName}
                ENDIF
            })

        INTERNAL STATIC METHOD BelongsToDatabase(link AS STRING, databasePath AS STRING) AS LOGIC
            RETURN !String.IsNullOrEmpty(link) .AND. String.Equals(System.IO.Path.GetFullPath(link), ;
                System.IO.Path.GetFullPath(databasePath), StringComparison.OrdinalIgnoreCase)

        // Hold the DBF exclusively through both the catalog change and any recovery.
        PRIVATE STATIC METHOD ChangeTableLink(database AS DbcDatabase, fileName AS STRING, detach AS DbcTable, ;
            preserveLocks AS LOGIC, register AS System.Action<IRdd>) AS LOGIC
            VAR savedArea := RuntimeState.CurrentWorkarea
            VAR callerSession := RuntimeState.Workareas
            LOCAL problem := NULL AS Exception
            LOCAL nArea := 0 AS DWORD
            TRY
                VAR tempAlias := "_DBC" + Guid.NewGuid():ToString("N"):Substring(0, 6)
                IF !CoreDb.UseArea(TRUE, "DBFVFP", fileName, tempAlias, FALSE, FALSE)
                    THROW Error{"Cannot open database table " + fileName}
                ENDIF
                VAR table := RuntimeState.Workareas:CurrentWorkarea
                nArea := table:Area
                IF !(table IS IDbCatalogLinkEdit VAR link)
                    THROW Error{"Driver cannot edit the database backlink for " + fileName}
                ENDIF
                IF detach == NULL
                    IF !String.IsNullOrEmpty(link:CatalogName)
                        THROW Error{"ADD TABLE: " + fileName + " is already linked to a database"}
                    ENDIF
                ELSEIF !BelongsToDatabase(link:CatalogName, database:FileName)
                    THROW Error{"REMOVE TABLE: incorrect database backlink for " + fileName}
                ENDIF
                VAR apply := link:PrepareBacklink(IIF(detach == NULL, database:FileName, ""), OUT VAR restore)
                LOCAL changed := FALSE AS LOGIC
                LOCAL change := { catalog, retired =>
                    IF detach != NULL
                        RetireCatalogRecords(catalog, detach:ObjectID, retired)
                    ENDIF
                    RuntimeState.SetDataSession(callerSession)
                    IF register != NULL
                        register(table)
                    ENDIF
                    CoreDb.Select(nArea, OUT NULL)
                    CatalogFault?:Invoke("catalog.link", fileName)
                    changed := TRUE
                    apply()
                    CatalogFault?:Invoke("catalog.link.flush", fileName)
                    IF !table:Flush()
                        THROW Error{"Could not flush the database backlink for " + fileName}
                    ENDIF
                    database:Reload()
                    CatalogFault?:Invoke("catalog.link.changed", fileName)
                } AS System.Action<IRdd,List<DWORD>>

                IF preserveLocks
                    // SQL already owns catalog and staged file recovery.
                    change(NULL, NULL)
                ELSE
                    RunCatalogChange(database, change, { =>
                        IF changed
                            CatalogFault?:Invoke("catalog.link.restore", fileName)
                            restore()
                            IF !table:Flush()
                                THROW Error{"Could not restore the database backlink for " + fileName}
                            ENDIF
                        ENDIF
                    })
                ENDIF
                RETURN TRUE
            CATCH failure AS Exception
                IF preserveLocks
                    THROW
                ENDIF
                problem := failure
                RETURN FALSE
            FINALLY
                TRY
                    IF nArea > 0
                        CoreDb.Select(nArea, OUT NULL)
                        CoreDb.CloseArea()
                    ENDIF
                FINALLY
                    Activate(database)
                    IF savedArea > 0
                        CoreDb.Select(savedArea, OUT NULL)
                    ENDIF
                END TRY
                IF problem != NULL
                    Fail(problem)
                ENDIF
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
                CatalogFault?:Invoke("catalog.changed", database:FileName)
            })
            RETURN

        /// <summary>Changes one field registration and validates the reopened table before committing.</summary>
        PUBLIC STATIC METHOD ChangeTableFieldRegistration(database AS DbcDatabase, tableName AS STRING, ;
            fieldName AS STRING, dropPosition AS INT, openResult AS System.Action, ;
            fieldProperties := NULL AS DatabasePropertyCollection) AS VOID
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
                    LOCAL nextId := NextObjectId(catalog) AS INT
                    CoreDb.Select(database:Area, OUT NULL)
                    _writeRecord(<OBJECT>{nextId, (INT)table:ObjectID, DbcObject.NAME_FIELD, fieldName}, TRUE)
                    IF fieldProperties != NULL
                        IF !CoreDb.FieldPutBytes(DbcObject.POS_PROPERTY, fieldProperties:SaveToMemo())
                            THROW Error{"Could not write database properties for field " + fieldName}
                        ENDIF
                    ENDIF
                    IF !catalog:Flush()
                        THROW Error{"Could not flush the changed database catalog"}
                    ENDIF
                ENDIF
                database:Reload()
                RuntimeState.SetDataSession(callerSession)
                openResult()
                CatalogFault?:Invoke("catalog.changed", database:FileName)
            })
            RETURN

        /// <summary>Updates stored properties for an existing table field atomically inside a catalog transaction.</summary>
        PUBLIC STATIC METHOD UpdateTableFieldProperties(database AS DbcDatabase, tableName AS STRING, ;
            fieldPosition AS INT, fieldProperties AS DatabasePropertyCollection, openResult AS System.Action) AS VOID
            IF fieldPosition <= 0
                THROW Error{"Invalid field position"}
            ENDIF
            AlterTableRegistration(database, tableName, fieldPosition, NULL, { properties =>
                properties:Remove(DatabasePropertyType.DefaultValue)
                properties:Remove(DatabasePropertyType.RuleExpression)
                properties:Remove(DatabasePropertyType.RuleText)
                IF fieldProperties != NULL
                    FOREACH VAR item IN fieldProperties
                        properties:Add(item:Key, item:Value)
                    NEXT
                ENDIF
            }, NULL, NULL, 0, openResult)
            RETURN

        // Position zero addresses the table itself. Keep object IDs and unrelated memo entries intact.
        PUBLIC STATIC METHOD AlterTableRegistration(database AS DbcDatabase, tableName AS STRING, ;
            fieldPosition AS INT, newName AS STRING, updateProperties AS System.Action<DatabasePropertyCollection>, ;
            candidateTag AS STRING, relation AS DatabasePropertyCollection, dropObject AS INT, openResult AS System.Action) AS VOID
            AlterTableRegistration(database, tableName, fieldPosition, newName, updateProperties, ;
                candidateTag, relation, dropObject, openResult, NULL, NULL, NULL)
            RETURN

        PUBLIC STATIC METHOD AlterTableRegistration(database AS DbcDatabase, tableName AS STRING, ;
            fieldPosition AS INT, newName AS STRING, updateProperties AS System.Action<DatabasePropertyCollection>, ;
            candidateTag AS STRING, relation AS DatabasePropertyCollection, dropObject AS INT, openResult AS System.Action, ;
            addedName AS STRING, addedProperties AS DatabasePropertyCollection, ;
            updateTable AS System.Action<DatabasePropertyCollection>) AS VOID
            AlterTableRegistration(database, tableName, fieldPosition, newName, updateProperties, ;
                candidateTag, relation, dropObject, openResult, addedName, addedProperties, updateTable, 0)
            RETURN

        INTERNAL STATIC METHOD AlterTableRegistration(database AS DbcDatabase, tableName AS STRING, ;
            fieldPosition AS INT, newName AS STRING, updateProperties AS System.Action<DatabasePropertyCollection>, ;
            candidateTag AS STRING, relation AS DatabasePropertyCollection, dropObject AS INT, openResult AS System.Action, ;
            addedName AS STRING, addedProperties AS DatabasePropertyCollection, ;
            updateTable AS System.Action<DatabasePropertyCollection>, dropIndex AS INT) AS VOID
            VAR callerSession := RuntimeState.Workareas
            RunCatalogChange(database, { catalog, retired =>
                VAR table := database:FindTable(tableName)
                IF table == NULL
                    THROW Error{"Could not find database table " + tableName}
                ENDIF
                IF fieldPosition < 0 .OR. fieldPosition > table:Fields:Count
                    THROW Error{"Invalid database field position for " + tableName}
                ENDIF
                LOCAL fieldId := IIF(fieldPosition == 0, table:ObjectID, table:Fields[fieldPosition - 1]:ObjectID) AS INT
                IF dropObject > 0
                    RetireCatalogRecords(catalog, dropObject, retired)
                ENDIF
                IF dropIndex > 0
                    RetireCatalogRecords(catalog, dropIndex, retired)
                ENDIF
                CoreDb.Select(database:Area, OUT NULL)
                IF addedName != NULL .OR. candidateTag != NULL .OR. relation != NULL
                    VAR nextId := NextObjectId(catalog)
                    IF addedName != NULL
                        _writeRecord(<OBJECT>{nextId, table:ObjectID, DbcObject.NAME_FIELD, addedName}, TRUE)
                        IF addedProperties != NULL .AND. !CoreDb.FieldPutBytes(DbcObject.POS_PROPERTY, addedProperties:SaveToMemo())
                            THROW Error{"Could not register field " + addedName}
                        ENDIF
                        CatalogFault?:Invoke("catalog.field", database:FileName)
                        nextId++
                    ENDIF
                    IF candidateTag != NULL
                        WriteIndexRegistration(table, nextId, candidateTag, TRUE)
                        nextId++
                    ENDIF
                    IF relation != NULL
                        _writeRecord(<OBJECT>{nextId, table:ObjectID, DbcObject.NAME_RELATION, "Relation " + nextId:ToString()}, TRUE)
                        IF !CoreDb.FieldPutBytes(DbcObject.POS_PROPERTY, relation:SaveToMemo())
                            THROW Error{"Could not register relation"}
                        ENDIF
                        CatalogFault?:Invoke("catalog.relation", database:FileName)
                    ENDIF
                ENDIF
                VAR undo := Stack<System.Action>{}
                TRY
                    IF newName != NULL .OR. updateProperties != NULL
                        ChangeCatalogProperties(catalog, fieldId, newName, updateProperties, undo, database:FileName)
                    ENDIF
                    IF updateTable != NULL
                        ChangeCatalogProperties(catalog, table:ObjectID, NULL, updateTable, undo, database:FileName)
                    ENDIF
                    IF !catalog:Flush()
                        THROW Error{"Could not flush updated database properties"}
                    ENDIF
                    database:Reload()
                    RuntimeState.SetDataSession(callerSession)
                    openResult()
                    CatalogFault?:Invoke("catalog.changed", database:FileName)
                CATCH failure AS Exception
                    RuntimeState.SetDataSession(DbcDataSession)
                    CoreDb.Select(database:Area, OUT NULL)
                    VAR errors := List<Exception>{}
                    FOREACH VAR restore IN undo
                        RecoverCatalogStep(restore, errors)
                    NEXT
                    IF errors:Count != 0
                        errors:Insert(0, failure)
                        THROW AggregateException{"Property recovery failed in " + database:FileName, errors}
                    ENDIF
                    THROW
                END TRY
            })
            RETURN

        PRIVATE STATIC METHOD WriteIndexRegistration(table AS DbcTable, nextId AS INT, tag AS STRING, candidate AS LOGIC) AS VOID
            VAR properties := DatabasePropertyCollection{}
            properties:Add(DatabasePropertyType.IsUnique, candidate)
            _writeRecord(<OBJECT>{nextId, table:ObjectID, DbcObject.NAME_INDEX, tag}, TRUE)
            IF !CoreDb.FieldPutBytes(DbcObject.POS_PROPERTY, properties:SaveToMemo())
                THROW Error{"Could not register index " + tag}
            ENDIF
            CatalogFault?:Invoke("catalog.index", table:Database:FileName)
            RETURN

        INTERNAL STATIC METHOD ChangeIndexRegistration(database AS DbcDatabase, path AS STRING, tag AS STRING, ;
            info AS DbOrderCreateInfo, apply AS System.Action, restore AS System.Action) AS DbcTable
            VAR callerSession := RuntimeState.Workareas
            LOCAL updated := NULL AS DbcTable
            RunCatalogChange(database, { catalog, retired =>
                IF (LOGIC)catalog:Info(DBI_READONLY, NULL)
                    THROW DbTransactionManager.CreateError(111u, "Cannot update a read-only database.")
                ENDIF
                IF catalog:Shared
                    database:Reload()
                ENDIF
                VAR table := DbTableFileSwap.FindRegistrationByPath(database, path)
                IF table == NULL
                    THROW Error{"Could not find database table " + path}
                ENDIF
                table:GetData()
                VAR existing := table:Indexes:Find({ item => String.Equals(item:ObjectName, tag, StringComparison.OrdinalIgnoreCase) })
                IF String.Equals(table:Properties:GetValue<STRING>(DatabasePropertyType.PrimaryKey), tag, StringComparison.OrdinalIgnoreCase) .OR. ;
                    table:Relations:Exists({ relation => String.Equals(relation:ChildTag, tag, StringComparison.OrdinalIgnoreCase) }) .OR. ;
                    (existing != NULL .AND. database:FindReferencingTable(table, tag) != NULL)
                    THROW DbTransactionManager.CreateError(1577u, "Cannot change a primary or related tag " + tag)
                ENDIF
                IF existing != NULL
                    RetireCatalogRecords(catalog, existing:ObjectID, retired)
                ENDIF
                IF info != NULL
                    RuntimeState.SetDataSession(callerSession)
                    apply()
                    RuntimeState.SetDataSession(DbcDataSession)
                    CoreDb.Select(database:Area, OUT NULL)
                    WriteIndexRegistration(table, NextObjectId(catalog), tag, info:Candidate)
                ENDIF
                IF !catalog:Flush()
                    THROW Error{"Could not flush the changed database catalog"}
                ENDIF
                database:Reload()
                updated := database:FindTable(table:ObjectName)
                CatalogFault?:Invoke("catalog.changed", database:FileName)
                // Removing the final tag can delete the CDX. Do it only after the catalog has succeeded.
                IF info == NULL
                    RuntimeState.SetDataSession(callerSession)
                    apply()
                ENDIF
            }, restore)
            RETURN updated

        PRIVATE STATIC METHOD ChangeCatalogProperties(catalog AS IRdd, objectId AS INT, newName AS STRING, ;
            update AS System.Action<DatabasePropertyCollection>, undo AS Stack<System.Action>, path AS STRING) AS VOID
            FOR LOCAL recno := 1u AS DWORD TO catalog:RecCount
                IF !catalog:GoTo(recno)
                    THROW Error{"Could not read the database catalog"}
                ENDIF
                IF catalog:Deleted .OR. (INT)catalog:GetValue((INT)DbcObject.POS_OBJECTID) != objectId
                    LOOP
                ENDIF
                VAR targetRec := recno
                VAR oldMemo := catalog:GetValue((INT)DbcObject.POS_PROPERTY)
                LOCAL oldBytes := IIF(oldMemo IS BYTE[] VAR b, b, BYTE[]{0}) AS BYTE[]
                VAR oldName := catalog:GetValue((INT)DbcObject.POS_OBJECTNAME)
                VAR properties := DatabasePropertyCollection{}
                IF update != NULL
                    properties:FillFromMemo(oldBytes)
                    update(properties)
                ENDIF
                undo:Push({ =>
                    CatalogFault?:Invoke("catalog.property.restore", path)
                    IF !catalog:GoTo(targetRec) .OR. ;
                       (newName != NULL .AND. !catalog:PutValue((INT)DbcObject.POS_OBJECTNAME, oldName)) .OR. ;
                       (update != NULL .AND. !CoreDb.FieldPutBytes(DbcObject.POS_PROPERTY, oldBytes)) .OR. !catalog:Flush()
                        THROW Error{"Could not restore properties in " + path}
                    ENDIF
                })
                IF newName != NULL .AND. !catalog:PutValue((INT)DbcObject.POS_OBJECTNAME, (OBJECT)newName)
                    THROW Error{"Could not rename catalog field"}
                ENDIF
                IF update != NULL .AND. !CoreDb.FieldPutBytes(DbcObject.POS_PROPERTY, properties:SaveToMemo())
                    THROW Error{"Could not update database properties"}
                ENDIF
                CatalogFault?:Invoke("catalog.properties", path)
                RETURN
            NEXT
            THROW Error{"Could not locate database catalog object " + objectId:ToString()}

        PRIVATE STATIC METHOD NextObjectId(catalog AS IRdd) AS INT
            LOCAL nextId := 1 AS INT
            FOR LOCAL recno := 1u AS DWORD TO catalog:RecCount
                IF !catalog:GoTo(recno)
                    THROW Error{"Could not read database object IDs"}
                ENDIF
                nextId := Math.Max(nextId, (INT)catalog:GetValue((INT)DbcObject.POS_OBJECTID) + 1)
            NEXT
            RETURN nextId

        [ThreadStatic];
        INTERNAL STATIC CatalogFault := NULL AS System.Action<STRING, STRING>

        /// <summary>Retire a SQL table while its reserved files can still be restored.</summary>
        PUBLIC STATIC METHOD RemoveTableRegistration(database AS DbcDatabase, table AS DbcTable, ;
            backup AS System.Action) AS VOID
            RunCatalogChange(database, { catalog, retired =>
                IF database:FindReferencingTable(table) != NULL
                    VAR failure := Error{"Table " + table:ObjectName + " is referenced in a relation."}
                    failure:SubCode := 1577u
                    THROW failure
                ENDIF
                backup()
                RetireCatalogRecords(catalog, (INT)table:ObjectID, retired)
                database:Reload()
                CatalogFault?:Invoke("catalog.changed", database:FileName)
            })
            RETURN

        PRIVATE STATIC METHOD RecoverCatalogStep(action AS System.Action, errors AS List<Exception>) AS VOID
            TRY
                action()
            CATCH first AS Exception
                TRY
                    action()
                CATCH second AS Exception
                    errors:Add(first)
                    errors:Add(second)
                END TRY
            END TRY
            RETURN

        PRIVATE STATIC METHOD RestoreCatalogRow(catalog AS IRdd, recno AS DWORD, deleted AS LOGIC, ;
            errors AS List<Exception>, path AS STRING) AS VOID
            RecoverCatalogStep({ =>
                CatalogFault?:Invoke("catalog.restore", path)
                IF !catalog:GoTo(recno) .OR. (catalog:Deleted != deleted .AND. !IIF(deleted, catalog:Delete(), catalog:Recall()))
                    THROW Error{"Could not restore catalog record " + recno:ToString() + " in " + path}
                ENDIF
            }, errors)
            RETURN

        PRIVATE STATIC METHOD RetireCatalogRecords(catalog AS IRdd, objectId AS INT, retired AS List<DWORD>) AS VOID
            FOR LOCAL recno := 1u AS DWORD TO catalog:RecCount
                IF !catalog:GoTo(recno)
                    THROW Error{"Could not read the database catalog"}
                ENDIF
                IF !catalog:Deleted .AND. ((INT)catalog:GetValue((INT)DbcObject.POS_OBJECTID) == objectId .OR. ;
                    (INT)catalog:GetValue((INT)DbcObject.POS_PARENTID) == objectId)
                    retired:Add(recno)
                    CatalogFault?:Invoke("catalog.retire", recno:ToString())
                    IF !catalog:Delete()
                        THROW Error{"Could not retire a database catalog record"}
                    ENDIF
                ENDIF
            NEXT
            IF !catalog:Flush()
                THROW Error{"Could not flush the database catalog"}
            ENDIF
            RETURN

        INTERNAL STATIC PROPERTY CatalogSync AS OBJECT GET _syncRoot

        INTERNAL STATIC METHOD SchemaCatalog(database AS DbcDatabase) AS IRdd
            VAR rdd := DbcDataSession:GetRDD(database:Area)
            IF rdd == NULL .OR. rdd:Shared .OR. (LOGIC)rdd:Info(DBI_READONLY, NULL)
                THROW System.IO.IOException{"Durable schema changes require an exclusive writable catalog " + database:FileName}
            ENDIF
            RETURN rdd

        INTERNAL STATIC METHOD RefreshSchema(database AS DbcDatabase) AS VOID
            VAR previous := RuntimeState.SetDataSession(DbcDataSession)
            TRY
                ((IDbTransactableRdd)SchemaCatalog(database)):RefreshAfterTransactionChange()
                database:Reload()
            FINALLY
                RuntimeState.SetDataSession(previous)
            END TRY
            RETURN

        PRIVATE STATIC METHOD RunCatalogChange(database AS DbcDatabase, change AS System.Action<IRdd,List<DWORD>>, undoLink := NULL AS System.Action) AS VOID
            BEGIN LOCK _syncRoot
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
                    IF started .AND. !DbSchemaChange.Owns(database:FileName)
                        RuntimeState.SetDataSession(DbcDataSession)
                        VAR errors := List<Exception>{}
                        IF undoLink != NULL
                            RuntimeState.SetDataSession(callerSession)
                            RecoverCatalogStep(undoLink, errors)
                            RuntimeState.SetDataSession(DbcDataSession)
                        ENDIF
                        FOR LOCAL recno := initialCount + 1u AS DWORD TO catalog:RecCount
                            RestoreCatalogRow(catalog, recno, TRUE, errors, database:FileName)
                        NEXT
                        FOREACH VAR recno IN retired
                            RestoreCatalogRow(catalog, recno, FALSE, errors, database:FileName)
                        NEXT
                        RecoverCatalogStep({ =>
                            CatalogFault?:Invoke("catalog.flush", database:FileName)
                            IF !catalog:Flush()
                                THROW Error{"Could not flush restored catalog " + database:FileName}
                            ENDIF
                        }, errors)
                        RecoverCatalogStep({ => database:Reload() }, errors)
                        IF errors:Count != 0
                            errors:Insert(0, failure)
                            THROW AggregateException{"Database catalog recovery failed in " + database:FileName, errors}
                        ENDIF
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
            END LOCK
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
                CoreDb.Select(oActiveDbc:Area, OUT VAR nOld)
                TRY
                    VAR catalog := RuntimeState.Workareas:CurrentWorkarea
                    LOCAL nNextId := NextObjectId(catalog) AS INT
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
                        props:Add(DatabasePropertyType.Path, MakeRelativePath(oActiveDbc:FileName, cFileName))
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
                    RETURN TRUE
                FINALLY
                    IF nOld > 0
                        CoreDb.Select(nOld, OUT NULL)
                    ENDIF
                END TRY
                })

        /// <summary>Registers a local SQL view and its projected field names in the active DBC.</summary>
        PUBLIC STATIC METHOD AddView(cName AS STRING, sSelect AS STRING, aFieldNames AS List<STRING>) AS LOGIC
            DbTransactionManager.ThrowIfInTransaction("CREATE VIEW")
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
            TRY
                RunCatalogChange(oActiveDbc, { catalog, retired =>
                    LOCAL nNextId := NextObjectId(catalog) AS INT
                    LOCAL nViewId := nNextId AS INT
                    CoreDb.Select(oActiveDbc:Area, OUT NULL)
                    _writeRecord(<OBJECT>{nViewId, 1, DbcObject.NAME_VIEW, cName}, TRUE)
                    LOCAL props := DatabasePropertyCollection{} AS DatabasePropertyCollection
                    props:Add(DatabasePropertyType.SQL, sSelect)
                    IF !CoreDb.FieldPutBytes(DbcObject.POS_PROPERTY, props:SaveToMemo())
                        THROW Error{"Could not write SQL view properties for " + cName}
                    ENDIF
                    IF aFieldNames != NULL
                        FOREACH VAR fieldName IN aFieldNames
                            nNextId++
                            _writeRecord(<OBJECT>{nNextId, nViewId, DbcObject.NAME_FIELD, fieldName}, TRUE)
                        NEXT
                    ENDIF
                    IF !catalog:Flush()
                        THROW Error{"Could not flush database catalog after creating view " + cName}
                    ENDIF
                    oActiveDbc:Reload()
                })
                RETURN TRUE
            CATCH failure AS Error
                Fail(failure)
                RETURN FALSE
            END TRY

        /// <summary>Removes a view's catalog record and child field records without touching source tables.</summary>
        PUBLIC STATIC METHOD RemoveView(cName AS STRING) AS LOGIC
            DbTransactionManager.ThrowIfInTransaction("DROP VIEW")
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
            TRY
                RunCatalogChange(oActiveDbc, { catalog, retired =>
                    RetireCatalogRecords(catalog, (INT)oView:ObjectID, retired)
                    oActiveDbc:Reload()
                })
                RETURN TRUE
            CATCH failure AS Error
                Fail(failure)
                RETURN FALSE
            END TRY

        /// <summary>
        /// Compute a relative path from <paramref name="cFromFile"/> to <paramref name="cToFile"/>.
        /// Returns just the filename when both files share the same directory;
        /// otherwise returns the absolute path of <paramref name="cToFile"/>.
        /// </summary>
        PUBLIC STATIC METHOD MakeRelativePath(cFromFile AS STRING, cToFile AS STRING) AS STRING
            LOCAL fromDir := System.IO.Path.GetDirectoryName( ;
                                System.IO.Path.GetFullPath(cFromFile)) AS STRING
            LOCAL toFull  := System.IO.Path.GetFullPath(cToFile)       AS STRING
            LOCAL toDir   := System.IO.Path.GetDirectoryName(toFull)   AS STRING
            IF String.Compare(fromDir, toDir, StringComparison.OrdinalIgnoreCase) == 0
                RETURN System.IO.Path.GetFileName(toFull)
            ENDIF
            RETURN toFull

        /// <summary>Resolves the physical path of a registered catalog table relative to its database file.</summary>
        PUBLIC STATIC METHOD ResolveTablePath(oDatabase AS DbcDatabase, oTable AS DbcTable, cFallbackName AS STRING) AS STRING
            IF oDatabase == NULL_OBJECT
                RETURN cFallbackName
            ENDIF
            LOCAL cDbcDir := System.IO.Path.GetDirectoryName(oDatabase:FileName) AS STRING
            LOCAL cTablePath := oTable?:Path AS STRING
            IF String.IsNullOrEmpty(cTablePath)
                RETURN System.IO.Path.GetFullPath(System.IO.Path.Combine(cDbcDir, cFallbackName + ".DBF"))
            ENDIF
            IF !System.IO.Path.IsPathRooted(cTablePath)
                RETURN System.IO.Path.GetFullPath(System.IO.Path.Combine(cDbcDir, cTablePath))
            ENDIF
            RETURN System.IO.Path.GetFullPath(cTablePath)

        /// <summary>Builds catalog write-rule properties (DEFAULT / CHECK / ERROR text).</summary>
        PUBLIC STATIC METHOD BuildWriteRuleProperties(defaultValue AS STRING, rule AS STRING, ruleText AS STRING) AS DatabasePropertyCollection
            IF String.IsNullOrWhiteSpace(defaultValue) .AND. String.IsNullOrWhiteSpace(rule)
                RETURN NULL
            ENDIF
            VAR properties := DatabasePropertyCollection{}
            IF !String.IsNullOrWhiteSpace(defaultValue)
                properties:Add(DatabasePropertyType.DefaultValue, defaultValue)
            ENDIF
            IF !String.IsNullOrWhiteSpace(rule)
                properties:Add(DatabasePropertyType.RuleExpression, rule)
                IF !String.IsNullOrWhiteSpace(ruleText)
                    properties:Add(DatabasePropertyType.RuleText, ruleText)
                ENDIF
            ENDIF
            RETURN properties

        /// <summary>Builds table-level catalog properties including primary key and record rules.</summary>
        PUBLIC STATIC METHOD BuildTableCatalogProperties(primaryKeyTag AS STRING, recordRules AS DatabasePropertyCollection) AS DatabasePropertyCollection
            IF String.IsNullOrWhiteSpace(primaryKeyTag)
                RETURN recordRules
            ENDIF
            VAR properties := IIF(recordRules != NULL, recordRules, DatabasePropertyCollection{})
            properties:Add(DatabasePropertyType.Class, (BYTE)1)
            properties:Add(DatabasePropertyType.PrimaryKey, primaryKeyTag)
            RETURN properties

        /// <summary>Builds catalog properties for a persistent foreign-key relationship.</summary>
        PUBLIC STATIC METHOD BuildRelationCatalogProperties(childTag AS STRING, parentTableName AS STRING, parentTag AS STRING) AS DatabasePropertyCollection
            VAR properties := DatabasePropertyCollection{}
            properties:Add(DatabasePropertyType.RelatedChild, childTag:ToLowerInvariant())
            properties:Add(DatabasePropertyType.RelatedTable, parentTableName:ToLowerInvariant())
            properties:Add(DatabasePropertyType.RelatedTag, parentTag:ToLowerInvariant())
            RETURN properties

        /// <summary>
        /// Implements VFP <c>REMOVE TABLE TableName [DELETE] [RECYCLE]</c>.
        /// Unlinks an existing table from the active database.
        /// </summary>
        STATIC METHOD RemoveTable(cName AS STRING, lDelete AS LOGIC, lRecycle AS LOGIC) AS LOGIC
            DbTransactionManager.ThrowIfInTransaction("REMOVE TABLE")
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

            VAR child := oActiveDbc:FindReferencingTable(oTable)
            IF child != NULL
                VAR failure := Error{"Table " + oTable:ObjectName + " is referenced in a relation."}
                failure:SubCode := 1577u
                Fail(failure)
                RETURN FALSE
            ENDIF

            LOCAL cDbfPath := ResolveTablePath(oActiveDbc, oTable, cName) AS STRING
            IF !lDelete .AND. !lRecycle
                RETURN ChangeTableLink(oActiveDbc, cDbfPath, oTable, FALSE, NULL)
            ENDIF
            TRY
                DbSchemaChange.CheckPending(cDbfPath)
                VAR swap := DbTableFileSwap{cDbfPath, ".fpt", Guid.NewGuid():ToString("N"), "_SQLDROP", TRUE, CatalogFault}
                swap:Drop(oActiveDbc, oTable)
                RETURN TRUE
            CATCH failure AS Exception
                Fail(failure)
                RETURN FALSE
            END TRY

        /// <summary>
        /// Implements VFP <c>RENAME TABLE OldName TO NewName</c>.
        /// Changes the logical name (OBJECTNAME) of a table entry inside the DBC.
        /// The physical .DBF file is not renamed.
        /// </summary>
        STATIC METHOD RenameTable(cOldName AS STRING, cNewName AS STRING) AS LOGIC
            DbTransactionManager.ThrowIfInTransaction("RENAME TABLE")
            LOCAL oActiveDbc := DbcManager.ActiveDatabase AS DbcDatabase
            IF oActiveDbc == NULL_OBJECT
                Fail(Error{"RENAME TABLE: no active database (use SET DATABASE TO first)"})
                RETURN FALSE
            ENDIF
            IF String.IsNullOrWhiteSpace(cNewName)
                Fail(Error{"RENAME TABLE: new table name is required"})
                RETURN FALSE
            ENDIF

            LOCAL oTable := oActiveDbc:FindTable(cOldName) AS DbcTable
            IF oTable == NULL_OBJECT
                Fail(Error{"RENAME TABLE: table '" + cOldName + "' not found in active database"})
                RETURN FALSE
            ENDIF
            LOCAL oConflict := oActiveDbc:FindTable(cNewName) AS DbcTable
            IF oConflict != NULL_OBJECT .AND. oConflict:ObjectID != oTable:ObjectID
                Fail(Error{"RENAME TABLE: table '" + cNewName + "' already exists in active database"})
                RETURN FALSE
            ENDIF
            LOCAL nTableId := (INT) oTable:ObjectID AS INT
            LOCAL lFound := FALSE AS LOGIC
            TRY
                RunCatalogChange(oActiveDbc, { catalog, retired =>
                    FOR LOCAL recno := 1u AS DWORD TO catalog:RecCount
                        IF !catalog:GoTo(recno)
                            THROW Error{"Could not read the database catalog"}
                        ENDIF
                        IF !catalog:Deleted .AND. (INT)catalog:GetValue((INT)DbcObject.POS_OBJECTID) == nTableId
                            IF !catalog:PutValue((INT)DbcObject.POS_OBJECTNAME, (OBJECT)cNewName)
                                THROW Error{"Could not update database table name"}
                            ENDIF
                            lFound := TRUE
                            EXIT
                        ENDIF
                    NEXT
                    IF lFound
                        IF !catalog:Flush()
                            THROW Error{"Could not flush renamed database table"}
                        ENDIF
                        oActiveDbc:Reload()
                    ENDIF
                })
                RETURN lFound
            CATCH failure AS Error
                Fail(failure)
                RETURN FALSE
            END TRY

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcManager.FindDatabase/*" />
        STATIC METHOD FindDatabase(cFileName as STRING) AS DbcDatabase
            LOCAL normalizedFileName := System.IO.Path.GetFullPath(cFileName) AS STRING
            BEGIN LOCK _syncRoot
                FOREACH VAR oDb IN _databases
                    IF String.Compare(System.IO.Path.GetFullPath(oDb:FileName), normalizedFileName, TRUE) == 0
                        RETURN oDb
                    ENDIF
                NEXT
            END LOCK
            RETURN NULL_OBJECT

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcManager.FindDatabaseByName/*" />
        STATIC METHOD FindDatabaseByName(cName as STRING) AS DbcDatabase
            BEGIN LOCK _syncRoot
                FOREACH VAR oDb IN _databases
                    IF String.Compare(oDb:Name, cName, TRUE) == 0
                        RETURN oDb
                    ENDIF
                NEXT
            END LOCK
            RETURN NULL_OBJECT

        [DebuggerStepThroughAttribute];
        INTERNAL STATIC METHOD DoForDatabase<T>(action AS @@Func<T>) AS T
            BEGIN LOCK _syncRoot
                LOCAL old AS DataSession
                old := RuntimeState.Workareas
                IF old != DbcDataSession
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
            END LOCK

        INTERNAL STATIC METHOD Fail(e AS Exception) AS VOID
            RuntimeState.LastRddError := e

        STATIC METHOD Activate(oDbc as DbcDatabase) AS DbcDatabase
            LOCAL old AS DbcDatabase
            old := ActiveDatabase
            ActiveDatabase := oDbc
            RETURN old

        /// <include file="XSharp.Core.Docs.xml" path="doc/DbcManager.CreateDatabase/*" />
        STATIC METHOD CreateDatabase(cFileName as STRING) AS LOGIC
            DbTransactionManager.ThrowIfInTransaction("CREATE DATABASE")
            IF FindDatabase(cFileName) != NULL_OBJECT
                RETURN FALSE
            ENDIF
            LOCAL created AS LOGIC
            created := DbcManager.DoForDatabase({ =>
                LOCAL lOk AS LOGIC
                LOCAL lOpen := FALSE AS LOGIC
                LOCAL cIndex AS STRING
                cIndex := System.IO.Path.ChangeExtension(cFileName, ".DCX")
                IF System.IO.File.Exists(cIndex)
                    System.IO.File.Delete(cIndex)
                ENDIF
                VAR old := RuntimeState.MemoBlockSize
                TRY
                    RuntimeState.MemoBlockSize := 64
                    lOk := CoreDb.Create(cFileName, DbcStructure, "DBFVFP", TRUE, "XXDBCXX", "", FALSE, FALSE)
                FINALLY
                    RuntimeState.MemoBlockSize := old
                END TRY
                TRY
                    IF lOk
                        lOk := CoreDb.UseArea(TRUE, "DBFVFP", cFileName, "", FALSE, FALSE)
                    ENDIF
                    lOpen := lOk
                    cIndex := System.IO.Path.ChangeExtension(cFileName, ".DCX")
                    LOCAL oInfo AS DbOrderCondInfo
                    oInfo := DbOrderCondInfo{}
                    oInfo:ForExpression := ".NOT. DELETED()"
                    IF lOk
                        CoreDb.OrdCondSet(oInfo)
                        lOk := CoreDb.OrdCreate(cIndex, DbcObject.OBJECTNAME_ORDER, DbcObject.OBJECTNAME_EXPR, NULL, FALSE, oInfo)
                    ENDIF
                    IF lOk
                        CoreDb.OrdCondSet(oInfo)
                        lOk := CoreDb.OrdCreate(cIndex, DbcObject.OBJECTTYPE_ORDER, DbcObject.OBJECTTYPE_EXPR, NULL, FALSE, oInfo)
                    ENDIF
                    IF lOk
                        _writeRecord(<OBJECT>{1, 1, "Database", "Database"})
                        VAR props := DatabasePropertyCollection{}
                        props:Add(DatabasePropertyType.Version, 10)
                        props:Add(DatabasePropertyType.Comment, "This database was created with X#")
                        CoreDb.FieldPutBytes(5, props:SaveToMemo())
                        _writeRecord(<OBJECT>{2, 1, "Database", "TransactionLog"})
                        _writeRecord(<OBJECT>{3, 1, "Database", "StoredProceduresSource"})
                        _writeRecord(<OBJECT>{4, 1, "Database", "StoredProceduresObject"})
                        _writeRecord(<OBJECT>{5, 1, "Database", "StoredProceduresDependencies"})
                        CoreDb.Commit()
                    ENDIF
                    RETURN lOk
                FINALLY
                    IF lOpen
                        CoreDb.CloseArea()
                    ENDIF
                END TRY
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
        PROPERTY Active         AS LOGIC GET Object.ReferenceEquals(DbcManager.ActiveDatabase, SELF)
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
            RETURN SELF:FindReferencingTable(parent, NULL)

        INTERNAL METHOD FindReferencingTable(parent AS DbcTable, tag AS STRING) AS DbcTable
            FOREACH VAR child IN SELF:Tables
                IF tag == NULL .AND. child:ObjectID == parent:ObjectID
                    LOOP
                ENDIF
                child:GetData()
                IF child:Relations:Exists({ relation => ;
                    String.Equals(relation:ParentTable, parent:ObjectName, StringComparison.OrdinalIgnoreCase) .AND. ;
                    (tag == NULL .OR. String.Equals(relation:ParentTag, tag, StringComparison.OrdinalIgnoreCase)) })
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
                IF oChild IS DbcTable VAR oTable
                    _tables[oChild:ObjectName] := oTable
                ELSEIF oChild IS DbcView VAR oView
                    _views[oChild:ObjectName] := oView
                ELSEIF oChild IS DbcConnection VAR oConn
                    _connections[oChild:ObjectName] := oConn
                ELSEIF oChild IS DbcObject
                    IF oChild:ObjectName == NAME_DATABASE
                        SELF:Properties := oChild:Properties
                        SELF:ObjectName := oChild:ObjectName
                        SELF:ObjectType := oChild:ObjectType
                    ELSE
                        _other[oChild:ObjectName] := oChild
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
            IF ! SELF:_loaded
                VAR aChildren := SELF:LoadChildren(Database:Area)
                FOREACH VAR oChild IN aChildren
                    IF oChild IS DbcField VAR oField
                        Fields:Add(oField)
                    ENDIF
                NEXT
                SELF:_loaded := TRUE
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
            RETURN DbcManager.DoForDatabase({ =>
                LOCAL lOk AS LOGIC
                VAR aChildren := List<DbcObject>{}
                lOk := CoreDb.Select(nArea, OUT VAR nOld)
                TRY
                    lOk := CoreDb.OrdSetFocus(NULL, OBJECTTYPE_ORDER)
                    lOk := CoreDb.Seek(SELF:ObjectKey, FALSE, FALSE)
                    IF lOk
                        DO WHILE ! CoreDb.Eof()
                            VAR iValue := (INT) SELF:ReadField(POS_PARENTID)
                            IF iValue != SELF:ObjectID
                                EXIT
                            ENDIF
                            IF ! CoreDb.Deleted()
                                VAR oChild := SELF:ReadChild()
                                IF oChild != NULL_OBJECT
                                    oChild:Read()
                                    oChild:Parent := SELF
                                    aChildren:Add(oChild)
                                ENDIF
                            ENDIF
                            CoreDb.Skip(1)
                        ENDDO
                    ENDIF
                    RETURN aChildren
                FINALLY
                    IF nOld > 0
                        CoreDb.Select(nOld, OUT NULL)
                    ENDIF
                END TRY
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
        DbTransactionManager.ThrowIfInTransaction("DELETE DATABASE")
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
        IF lAll
            LOCAL lOk := TRUE AS LOGIC
            FOREACH VAR oDb IN DbcManager.Databases
                lOk := DbcManager.Close(oDb:Name) .AND. lOk
            NEXT
            DbcManager.Activate(NULL_OBJECT)
            RETURN lOk
        ENDIF
        VAR active := DbcManager.ActiveDatabase
        IF active != NULL_OBJECT
            RETURN DbcManager.Close(active:Name)
        ENDIF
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
