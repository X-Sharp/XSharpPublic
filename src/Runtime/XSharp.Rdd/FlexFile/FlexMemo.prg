//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING XSharp.RDD.FlexFile

BEGIN NAMESPACE XSharp.RDD

INTERNAL ABSTRACT CLASS FlexMemo INHERIT AbstractMemo
    PRIVATE _blobs AS FlexBlob
    INTERNAL PROPERTY Area AS FlexArea GET SELF:_blobs:Area

    PROTECTED CONSTRUCTOR(oRDD AS DBF)
        SUPER(oRDD)
        SELF:_blobs := FlexBlob{oRDD}

    PROTECTED ABSTRACT METHOD MemoExtension(fileName AS STRING) AS STRING

    OVERRIDE METHOD CreateMemFile(info AS DbOpenInfo) AS LOGIC
        SELF:Extension := SELF:MemoExtension(info:FullName)
        IF SUPER:CreateMemFile(info)
            RETURN SELF:Area:Create(SELF:_oStream, RuntimeState.MemoBlockSize)
        ENDIF
        SELF:Error(FException(), ERDD.CREATE_MEMO, Gencode.EG_CREATE, "FPTMemo.CreateMemFile")
        RETURN FALSE

    OVERRIDE METHOD OpenMemFile(info AS DbOpenInfo) AS LOGIC
        SELF:Extension := SELF:MemoExtension(info:FullName)
        IF SUPER:OpenMemFile(info)
            RETURN SELF:Area:Open(SELF:_oStream)
        ENDIF
        SELF:Error(FException(), ERDD.OPEN_MEMO, Gencode.EG_OPEN, "FPTMemo.OpenMemFile")
        RETURN FALSE

    PRIVATE METHOD IsBinaryMemo(column AS DbfColumn) AS LOGIC
        RETURN SELF:_oRdd IS DBFVFP .AND. (column:FieldType == DbFieldType.Blob .OR. ;
            (column:FieldType == DbFieldType.Memo .AND. column:IsBinary))

    INTERNAL METHOD EncodeField(column AS DbfColumn, value AS OBJECT, raw AS LOGIC) AS BYTE[]
        IF !column:IsBinary
            RETURN SELF:Area:Codec:EncodeValue(value)
        ENDIF
        IF raw .OR. !SELF:IsBinaryMemo(column)
            RETURN (BYTE[])value
        ENDIF
        // VFP stores both W and M NOCPTRANS as type 1, without translating the payload.
        IF value IS STRING VAR text
            value := RuntimeState.WinEncoding:GetBytes(text)
        ENDIF
        IF value IS BYTE[] VAR bytes
            RETURN FlexValueCodec.EncodeBytes(bytes, FlexFieldType.String)
        ENDIF
        SELF:Error(NULL, ERDD.VAR_TYPE, Gencode.EG_ARG, "FPTMemo.EncodeField")
        RETURN NULL

    INTERNAL METHOD DecodeField(column AS DbfColumn, block AS BYTE[], raw AS LOGIC) AS OBJECT
        IF raw
            RETURN block ?? <BYTE>{}
        ENDIF
        IF SELF:IsBinaryMemo(column)
            RETURN FlexValueCodec.Payload(block) ?? <BYTE>{}
        ENDIF
        RETURN IIF(block == NULL, column:BlankValue(), SELF:Area:Codec:DecodeValue(block))

    INTERNAL METHOD DeleteBlock(blockNbr AS LONG) AS LOGIC
        RETURN SELF:Area:DeleteBlock(blockNbr)

    INTERNAL METHOD GetBlockType(blockNbr AS LONG) AS STRING
        RETURN SELF:Area:GetBlockType(blockNbr)

    INTERNAL METHOD GetBlockLen(blockNbr AS LONG) AS LONG
        RETURN SELF:Area:GetBlockLen(blockNbr)

    INTERNAL METHOD GetBlockPos(blockNbr AS LONG) AS LONG
        RETURN SELF:Area:GetBlockPos(blockNbr)

    INTERNAL METHOD GetRawValueWithHeader(nFldPos AS INT) AS BYTE[]
        USING VAR read := SELF:_oRdd:OpenMemoRead(SELF:Area, nFldPos, OUT VAR blockNbr)
        RETURN SELF:Area:GetBlock(blockNbr)

    /// <include file="XSharp.RDD.Docs.xml" path="doc/Flex.GetValue/*" />
    OVERRIDE METHOD GetValue(nFldPos AS INT) AS OBJECT
        RETURN FlexValueCodec.Payload(SELF:GetRawValueWithHeader(nFldPos))

    /// <include file="XSharp.RDD.Docs.xml" path="doc/Flex.GetValueFile/*" />
    OVERRIDE METHOD GetValueFile(nFldPos AS LONG, fileName AS STRING) AS LOGIC
        IF SELF:_oRdd:_isMemoField(nFldPos)
            TRY
                RETURN SELF:_blobs:ExportFile(SELF:GetRawValueWithHeader(nFldPos), fileName)
            CATCH ex AS Exception
                SELF:Error(ex, Subcodes.ERDD_READ, Gencode.EG_READ, "DBFFPT.GetValueFile")
            END TRY
        ENDIF
        RETURN SUPER:GetValueFile(nFldPos, fileName)

    /// <include file="XSharp.RDD.Docs.xml" path="doc/Flex.GetValueLength/*" />
    OVERRIDE METHOD GetValueLength(nFldPos AS INT) AS LONG
        USING VAR read := SELF:_oRdd:OpenMemoRead(SELF:Area, nFldPos, OUT VAR blockNbr)
        RETURN SELF:Area:GetDataLen(blockNbr)

    /// <include file="XSharp.RDD.Docs.xml" path="doc/Flex.PutValue/*" />
    OVERRIDE METHOD PutValue(nFldPos AS INT, oValue AS OBJECT) AS LOGIC
        IF !_oRdd:_CheckReadOnlyWrite() .OR. _oRdd:RejectStorageChange(__FUNCTION__)
            RETURN FALSE
        ENDIF
        IF SELF:IsOpen .AND. oValue IS BYTE[] VAR bytes
            TRY

                VAR blockNbr := SELF:_oRdd:_getMemoBlockNumber(nFldPos)
                blockNbr := SELF:Area:PutBlock(blockNbr, bytes)
                IF blockNbr < 0
                    RETURN FALSE
                ENDIF
                SELF:LastWrittenBlockNumber := blockNbr
                RETURN TRUE
            CATCH ex AS Exception
                SELF:Error(ex, Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FPTMemo.PutValue")
            END TRY
        ENDIF
        RETURN FALSE

    /// <inheritdoc />
    OVERRIDE METHOD PutValueFile(nFldPos AS INT, fileName AS STRING) AS LOGIC
        IF !_oRdd:_CheckReadOnlyWrite() .OR. _oRdd:RejectStorageChange(__FUNCTION__)
            RETURN FALSE
        ENDIF
        TRY
            VAR oColumn := SELF:_oRdd:_GetColumn(nFldPos) ASTYPE DbfColumn
            IF oColumn != NULL .AND. oColumn:IsMemo
                VAR blockNbr := SELF:_oRdd:_getMemoBlockNumber(nFldPos)
                blockNbr := SELF:_blobs:ImportFile(blockNbr, fileName)
                IF blockNbr >= 0
                    RETURN SELF:_oRdd:StoreMemoPointer(oColumn, blockNbr)
                ENDIF
            ENDIF
        CATCH ex AS Exception
            SELF:Error(ex, Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FPTMemo.PutValueFile")
        END TRY
        RETURN FALSE

    OVERRIDE METHOD Zap() AS LOGIC
        IF SELF:IsOpen
            IF _oRdd:RejectStorageChange(__FUNCTION__) .OR. !_oRdd:_CheckReadOnlyWrite()
                RETURN FALSE
            ENDIF
            IF SELF:Shared
                SELF:Error(FException(), Subcodes.ERDD_SHARED, Gencode.EG_LOCK, "FPTMemo.Zap")
            ENDIF
            SELF:Area:Zap()
            RETURN TRUE
        ELSE
            SELF:Error(FException(), Subcodes.EDB_NOTABLE, Gencode.EG_NOTABLE, "FPTMemo.Zap")
        ENDIF
        RETURN FALSE

    INTERNAL METHOD ImportBlock(fileName AS STRING) AS INT
        RETURN SELF:_blobs:ImportFile(0, fileName)

    INTERNAL METHOD TryBlobInfo(ordinal AS INT, value AS OBJECT, result OUT OBJECT) AS LOGIC
        result := NULL
        SWITCH ordinal
        CASE DbInfo.BLOB_NMODE
            IF value IS INT VAR mode
                SELF:_blobs:ExportMode := mode
            ENDIF
            RETURN TRUE
        CASE DbInfo.BLOB_GET
            IF value IS IBlobData VAR request
                VAR position := Convert.ToInt32(request:Data)
                result := TRUE
                IF SELF:_oRdd:_isMemoField(position)
                    result := SELF:_blobs:ReadValue(SELF:GetRawValueWithHeader(position), request, FALSE)
                ENDIF
            ENDIF
            RETURN TRUE
        CASE DbInfo.BLOB_DIRECT_IMPORT
        CASE DbInfo.BLOB_DIRECT_PUT
        CASE DbInfo.BLOB_ROOT_PUT
            IF value IS IBlobData .AND. (!SELF:_oRdd:_CheckReadOnlyWrite() .OR. SELF:_oRdd:RejectStorageChange("BlobInfo"))
                result := FALSE
                RETURN TRUE
            ENDIF
        END SWITCH
        RETURN SELF:_blobs:TryInfo(ordinal, value, OUT result)
END CLASS

END NAMESPACE
