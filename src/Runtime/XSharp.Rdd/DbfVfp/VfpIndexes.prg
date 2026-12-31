//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.IO
USING System.Linq
USING XSharp.RDD.CDX
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.RDD

PARTIAL CLASS DBFVFP
    INTERNAL PROPERTY UsesCatalogIndexes AS LOGIC GET RuntimeState.Dialect == XSharpDialect.FoxPro .AND. ;
        SELF:IsDbcTable .AND. !SELF:DeleteOnClose

    PRIVATE METHOD IsDatabaseIndex(bagName AS STRING) AS LOGIC
        RETURN SELF:UsesCatalogIndexes .AND. (String.IsNullOrEmpty(bagName) .OR. SELF:IsStructuralIndex(SELF:ResolveBagPath(bagName)))

    PRIVATE METHOD ChangeDatabaseIndex(tag AS STRING, info AS DbOrderCreateInfo) AS LOGIC
        VAR operation := IIF(info == NULL, "DBFVFP.OrderDestroy", "DBFVFP.OrderCreate")
        IF SELF:RejectStorageChange(operation)
            RETURN FALSE
        ENDIF
        IF SELF:_ReadOnly
            SELF:_dbfError(111u, Gencode.EG_READONLY, operation, FALSE)
            RETURN FALSE
        ENDIF
        IF SELF:Shared
            SELF:_dbfError(110u, Gencode.EG_SHARED, operation, FALSE)
            RETURN FALSE
        ENDIF
        VAR database := Dbc.FindDatabase(SELF:DbcName)
        IF database == NULL
            SELF:_dbfError(Subcodes.ERDD_WRITE, Gencode.EG_WRITE, operation, FALSE)
            RETURN FALSE
        ENDIF
        IF !SELF:Flush()
            RETURN FALSE
        ENDIF
        VAR path := Path.ChangeExtension(SELF:FullPath, CdxOrderBag.CDX_EXTENSION)
        VAR previous := SELF:CurrentOrder
        VAR state := SELF:_GetState()
        VAR bag := SELF:_indexList:FindByPath(path)
        VAR opening := bag == NULL .AND. File.Exists(path)
        VAR detached := SELF:_indexList:DetachedStructural
        TRY
            IF opening
                SELF:OpenStructuralIndex()
                bag := SELF:_indexList:FindByPath(path)
            ENDIF
            VAR fresh := bag == NULL
            IF fresh
                bag := CdxOrderBag{SELF}{Structural := TRUE}
            ENDIF
            VAR dropping := info == NULL .AND. bag:Count == 1
            VAR tags := bag:Tags?:ToArray()
            USING VAR journal := DbCommitJournal{}{Context := DbCommitContext{}}
            LOCAL started := FALSE AS LOGIC
            SELF:oDbcTable := DbcManager.ChangeIndexRegistration(database, SELF:FullPath, tag, info, { =>
                started := TRUE
                IF fresh
                    IF !bag:CreateBag(path)
                        THROW IOException{"Could not create " + path}
                    ENDIF
                    SELF:_indexList:_AddBag(bag)
                ENDIF
                IF !dropping
                    bag:ChangeDatabaseTag(tag, info, journal)
                ENDIF
                IF SELF:Header:TableFlags:HasFlag(DBFTableFlags.HasStructuralCDX) == dropping
                    journal:Capture(SELF:Stream:FileStream, 0, DbfHeader.SIZE)
                    IF dropping
                        SELF:Header:TableFlags &= _NOT(DBFTableFlags.HasStructuralCDX)
                    ELSE
                        SELF:Header:TableFlags |= DBFTableFlags.HasStructuralCDX
                    ENDIF
                    IF !SELF:Header:Write()
                        THROW IOException{"Could not update structural index flag for " + path}
                    ENDIF
                ENDIF
                IF dropping
                    // The disk copy is still intact if deleting the closed file fails.
                    IF !bag:CloseStream()
                        THROW IOException{"Could not close " + path}
                    ENDIF
                    File.Delete(path)
                    SELF:_indexList:Bags:Remove(bag)
                    IF previous != NULL .AND. previous:OrderBag == bag
                        SELF:_indexList:CurrentOrder := NULL
                    ENDIF
                ENDIF
            }, { =>
                IF started
                    journal:Restore()
                    IF fresh
                        SELF:_indexList:Bags:Remove(bag)
                        IF !bag:CloseStream()
                            THROW IOException{"Could not close " + path}
                        ENDIF
                        IF bag:Created
                            File.Delete(path)
                        ENDIF
                    ELSE
                        IF !bag:IsPersistent .AND. !bag:Open(DbOrderInfo{}{BagName := path})
                            THROW IOException{"Could not reopen " + path}
                        ENDIF
                        bag:Tags:Clear()
                        FOREACH VAR original IN tags
                            bag:Tags:Add(original)
                        NEXT
                        bag:RefreshFromCurrentStorage(TRUE)
                    ENDIF
                    IF !SELF:Header:Read()
                        THROW IOException{"Could not restore the table header"}
                    ENDIF
                ENDIF
            })
            RETURN TRUE
        CATCH failure AS Exception
            IF opening .AND. bag != NULL
                SELF:_indexList:_CloseBag(bag, !detached)
            ENDIF
            SELF:_indexList:CurrentOrder := previous
            SELF:_SetState(state)
            SELF:_ReportVfpWriteError(failure, operation)
            RETURN FALSE
        END TRY
END CLASS

END NAMESPACE
