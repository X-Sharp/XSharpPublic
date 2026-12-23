//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic
USING System.Linq
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.RDD

// All areas belong to one data session. Only the original can write.
INTERNAL SEALED CLASS DbfStorageContext
    INTERNAL Writer AS DBF
    INTERNAL HoldWriter AS LOGIC
    INTERNAL INITONLY Areas := List<DBF>{} AS List<DBF>
END CLASS

PARTIAL CLASS DBF
    INTERNAL _storageContext AS DbfStorageContext
    INTERNAL _readingStoredRow AS LOGIC

    INTERNAL PROPERTY StorageIdentity AS OBJECT GET IIF(SELF:_storageContext != NULL, SELF:_storageContext, (OBJECT)SELF)
    INTERNAL PROPERTY IsAttachedReader AS LOGIC GET SELF:_storageContext != NULL .AND. SELF:_storageContext:Writer != SELF
    INTERNAL PROPERTY HasOtherAreas AS LOGIC GET SELF:_storageContext != NULL .AND. SELF:_storageContext:Areas:Count > 1

    INTERNAL METHOD RejectStorageChange(operation AS STRING, raiseError := FALSE AS LOGIC) AS LOGIC
        IF SELF:_storageContext == NULL
            RETURN FALSE
        ENDIF
        SELF:_dbfError(NULL, 1708u, Gencode.EG_UNSUPPORTED, operation, raiseError)
        RETURN TRUE

    PRIVATE METHOD CanAttachStorage(indexes := NULL AS STRING[]) AS LOGIC
        IF !SELF:Exclusive .OR. SELF:_Header:TableFlags:HasFlag(DBFTableFlags.IsDBC)
            RETURN FALSE
        ENDIF
        VAR driver := SELF:GetType()
        IF driver == typeof(DBF)
            RETURN indexes == NULL .AND. !SELF:_HasMemo .AND. !SELF:_Header:TableFlags:HasFlag(DBFTableFlags.HasStructuralCDX)
        ENDIF
        IF driver != typeof(DBFCDX) .AND. driver != typeof(DBFVFP)
            RETURN FALSE
        ENDIF
        RETURN ((DBFCDX)SELF):CanAttachIndex(indexes) .AND. (!SELF:_HasMemo .OR. (SELF:_Memo IS FPTMemo VAR memo .AND. memo:IsOpen)) .AND. ;
            !SELF:_Fields:Any({ field => field:FieldType == DbFieldType.Blob })

    PRIVATE METHOD AttachStorage(source AS DBF) AS VOID
        IF source:_storageContext == NULL
            source:_storageContext := DbfStorageContext{}{Writer := source}
            source:_storageContext:Areas:Add(source)
        ENDIF
        SELF:_storageContext := source:_storageContext
        SELF:_storageContext:Areas:Add(SELF)
        SELF:_oStream := source:_oStream
        SELF:_hFile := source:_hFile
        RETURN

    PRIVATE METHOD ReleaseStorage() AS LOGIC
        VAR storage := SELF:_storageContext
        SELF:_storageContext := NULL
        IF storage == NULL .OR. storage:Areas:Count == 1
            RETURN TRUE
        ENDIF
        // DBF closes its memo even on a failed open. Detach this context first.
        IF SELF:_Memo IS FPTMemo VAR memo .AND. memo:IsOpen
            memo:DetachStorage()
        ENDIF
        IF storage:Writer == SELF
            storage:Writer := NULL
        ENDIF
        storage:Areas:Remove(SELF)
        // A surviving reader still owns borrowed files. A writer can return to
        // standalone operation once any staged changes have been resolved.
        IF storage:Areas:Count == 1 .AND. storage:Writer != NULL .AND. !storage:HoldWriter
            storage:Writer:_storageContext := NULL
        ENDIF
        RETURN FALSE

    PRIVATE PROTECTED METHOD PublishRecordChange() AS VOID
        FOREACH VAR reader IN SELF:_storageContext:Areas
            IF reader == SELF
                LOOP
            ENDIF
            reader:_BufferValid := FALSE
            reader:_InvalidateInputBuffer()
            reader:ClearRecordList()
            reader:_RecCount := SELF:_RecCount
            // Keep EOF relative to the new count without forcing relations.
            IF reader:_EoF .OR. reader:_RecNo > reader:_RecCount
                IF !reader:_EoF
                    Array.Copy(reader:_BlankBuffer, reader:_RecordBuffer, reader:_RecordLength)
                ENDIF
                reader:_RecNo := reader:_RecCount + 1
                reader:_EoF := TRUE
                reader:_BoF := reader:_RecCount == 0
                reader:_isValid := FALSE
            ENDIF
        NEXT
        RETURN

    INTERNAL METHOD HasPendingWriterRecord() AS LOGIC
        VAR writer := SELF:_storageContext:Writer
        RETURN !SELF:_readingStoredRow .AND. writer != NULL .AND. writer != SELF .AND. writer:_Hot .AND. ;
            !SELF:_EoF .AND. writer:_RecNo == SELF:_RecNo

    // A read must not flush the writer or expose a candidate under validation.
    // Null and variable-length bits are separate until the record goes cold.
    PRIVATE METHOD ReadPendingWriterRecord() AS VOID
        VAR writer := SELF:_storageContext:Writer
        Array.Copy(writer:_RecordBuffer, SELF:_RecordBuffer, SELF:_RecordLength)
        IF SELF:NullColumn != NULL
            writer:NullColumn:PutValue(0, SELF:_RecordBuffer)
        ENDIF
        SELF:_Deleted := SELF:_RecordBuffer[0] == (BYTE)c'*'
        SELF:_isValid := TRUE
        // A second field edit or rollback can happen without a storage write.
        SELF:_BufferValid := FALSE
        RETURN
END CLASS

END NAMESPACE
