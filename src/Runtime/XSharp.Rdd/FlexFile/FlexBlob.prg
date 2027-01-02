//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.RDD.FlexFile

// Table memos and standalone DBFBLOB files share the same direct operations.
INTERNAL STRUCTURE FlexBlob
    INTERNAL INITONLY Area AS FlexArea
    INTERNAL ExportMode AS INT

    INTERNAL CONSTRUCTOR(owner AS Workarea)
        SELF:Area := FlexArea{owner}
        SELF:ExportMode := BLOB_EXPORT_APPEND

    INTERNAL METHOD ImportFile(block AS INT, fileName AS STRING, direct := FALSE AS LOGIC) AS INT
        IF XSharp.Core.Functions.File(fileName)
            TRY
                VAR bytes := System.IO.File.ReadAllBytes(FPathName())
                VAR kind := IIF(bytes:Length > UInt16.MaxValue, FlexFieldType.StringLong, FlexFieldType.String)
                RETURN SELF:Area:PutBlock(block, FlexValueCodec.EncodeBytes(bytes, kind), direct)
            CATCH ex AS Exception
                SELF:Area:Error(ex, Subcodes.ERDD_READ, Gencode.EG_READ, "FlexArea.ReadBlockFromFile")
            END TRY
        ENDIF
        RETURN -1

    INTERNAL METHOD ExportFile(block AS BYTE[], fileName AS STRING) AS LOGIC
        IF block == NULL
            RETURN FALSE
        ENDIF
        TRY
            VAR append := SELF:ExportMode == BLOB_EXPORT_APPEND
            USING VAR file := IIF(append, System.IO.File.OpenWrite(fileName), System.IO.File.Create(fileName))
            IF append
                file:Seek(0, SeekOrigin.End)
            ENDIF
            file:Write(block, FlexMemoToken.TokenLength, block:Length - FlexMemoToken.TokenLength)
            RETURN TRUE
        CATCH ex AS Exception
            SELF:Area:Error(ex, Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexArea.WriteBlockToFile")
        END TRY
        RETURN FALSE

    INTERNAL METHOD ReadValue(block AS BYTE[], request AS IBlobData, direct AS LOGIC) AS OBJECT
        VAR value := SELF:Area:Codec:DecodeValue(block)
        IF direct .AND. request:Start == 0 .AND. request:Length == Int32.MaxValue
            RETURN value
        ENDIF
        // Both forms use one-based offsets. Only direct reads support negative
        // offsets and slicing binary data.
        IF value IS STRING VAR text
            VAR start := IIF(direct .AND. request:Start < 0, text:Length + request:Start, request:Start - 1)
            RETURN text:Substring(start, Math.Min(request:Length, text:Length - start))
        ELSEIF direct .AND. value IS BYTE[] VAR bytes
            VAR start := IIF(request:Start < 0, bytes:Length + request:Start, request:Start - 1)
            VAR length := Math.Min(request:Length, bytes:Length - start)
            VAR result := BYTE[]{length}
            Array.Copy(bytes, start, result, 0, length)
            RETURN result
        ENDIF
        RETURN value

    PRIVATE METHOD WriteRoot(request AS IBlobData) AS LOGIC
        IF !SELF:Area:IsFlex .OR. !SELF:Area:LockHeader(TRUE)
            RETURN FALSE
        ENDIF
        TRY
            RETURN SELF:Area:ReplaceRootBlock(SELF:Area:Codec:EncodeValue(request:Data))
        FINALLY
            SELF:Area:UnLockHeader()
        END TRY

    // A recognized ordinal with an invalid argument returns NULL, without
    // forwarding the request to the parent driver.
    INTERNAL METHOD TryInfo(ordinal AS INT, value AS OBJECT, result OUT OBJECT) AS LOGIC
        result := NULL
        VAR request := value ASTYPE IBlobData
        SWITCH ordinal
        CASE DbFieldInfo.DBS_BLOB_DIRECT_TYPE
            IF request != NULL
                result := SELF:Area:GetBlockType(request:Pointer)
            ENDIF
        CASE DbFieldInfo.DBS_BLOB_DIRECT_LEN
            IF request != NULL
                result := SELF:Area:GetBlockLen(request:Pointer)
            ENDIF
        CASE DbInfo.BLOB_DIRECT_IMPORT
        CASE DbInfo.BLOB_DIRECT_EXPORT
            IF request != NULL
                result := TRUE
                IF request:Data IS STRING VAR fileName
                    IF ordinal == DbInfo.BLOB_DIRECT_IMPORT
                        result := SELF:ImportFile(request:Pointer, fileName, TRUE)
                    ELSE
                        result := SELF:ExportFile(SELF:Area:GetBlock(request:Pointer), fileName)
                    ENDIF
                ENDIF
            ENDIF
        CASE DbInfo.BLOB_DIRECT_GET
            IF request != NULL
                result := SELF:ReadValue(SELF:Area:GetBlock(request:Pointer), request, TRUE)
            ENDIF
        CASE DbInfo.BLOB_DIRECT_PUT
            IF request != NULL
                result := SELF:Area:PutBlock(request:Pointer, SELF:Area:Codec:EncodeValue(request:Data), TRUE)
            ENDIF
        CASE DbInfo.BLOB_ROOT_GET
            IF request != NULL
                result := SELF:Area:Codec:DecodeValue(SELF:Area:ReadRoot())
            ENDIF
        CASE DbInfo.BLOB_ROOT_PUT
            IF request != NULL
                result := SELF:WriteRoot(request)
            ENDIF
        CASE DbInfo.BLOB_ROOT_LOCK
            IF request != NULL
                result := SELF:Area:RootLock()
            ENDIF
        CASE DbInfo.BLOB_ROOT_UNLOCK
            IF request != NULL
                result := SELF:Area:RootUnlock()
            ENDIF
        OTHERWISE
            RETURN FALSE
        END SWITCH
        RETURN TRUE
END STRUCTURE

END NAMESPACE
