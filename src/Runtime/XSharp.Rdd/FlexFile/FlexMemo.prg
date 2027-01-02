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
    INTERNAL INITONLY _area AS FlexArea
    INTERNAL PROPERTY ExportMode AS LONG GET _area:ExportMode SET _area:ExportMode := value

    PROTECTED CONSTRUCTOR(oRDD AS DBF)
        SUPER(oRDD)
        SELF:_area := FlexArea{oRDD}

    PROTECTED ABSTRACT METHOD MemoExtension(fileName AS STRING) AS STRING

    OVERRIDE METHOD CreateMemFile(info AS DbOpenInfo) AS LOGIC
        SELF:Extension := SELF:MemoExtension(info:FullName)
        IF SUPER:CreateMemFile(info)
            RETURN SELF:_area:Create(SELF:_oStream, RuntimeState.MemoBlockSize)
        ENDIF
        SELF:Error(FException(), ERDD.CREATE_MEMO, Gencode.EG_CREATE, "FPTMemo.CreateMemFile")
        RETURN FALSE

    OVERRIDE METHOD OpenMemFile(info AS DbOpenInfo) AS LOGIC
        SELF:Extension := SELF:MemoExtension(info:FullName)
        IF SUPER:OpenMemFile(info)
            RETURN SELF:_area:Open(SELF:_oStream)
        ENDIF
        SELF:Error(FException(), ERDD.OPEN_MEMO, Gencode.EG_OPEN, "FPTMemo.OpenMemFile")
        RETURN FALSE

    PRIVATE METHOD IsBinaryMemo(column AS DbfColumn) AS LOGIC
        RETURN SELF:_oRdd IS DBFVFP .AND. (column:FieldType == DbFieldType.Blob .OR. ;
            (column:FieldType == DbFieldType.Memo .AND. column:IsBinary))

    INTERNAL METHOD EncodeField(column AS DbfColumn, value AS OBJECT, raw AS LOGIC) AS BYTE[]
        IF !column:IsBinary
            RETURN _area:EncodeValue(value)
        ENDIF
        IF raw .OR. !SELF:IsBinaryMemo(column)
            RETURN (BYTE[])value
        ENDIF
        // VFP stores both W and M NOCPTRANS AS type 1, without translating the payload.
        IF value IS STRING VAR text
            value := RuntimeState.WinEncoding:GetBytes(text)
        ENDIF
        IF value IS BYTE[] VAR bytes
            RETURN _area:EncodeBytes(bytes, FlexFieldType.String)
        ENDIF
        SELF:Error(NULL, ERDD.VAR_TYPE, Gencode.EG_ARG, "FPTMemo.EncodeField")
        RETURN NULL

    INTERNAL METHOD DecodeField(column AS DbfColumn, block AS BYTE[], raw AS LOGIC) AS OBJECT
        IF raw
            RETURN block ?? <BYTE>{}
        ENDIF
        IF SELF:IsBinaryMemo(column)
            RETURN Payload(block) ?? <BYTE>{}
        ENDIF
        RETURN IIF(block == NULL, column:BlankValue(), _area:DecodeValue(block))

    INTERNAL METHOD DeleteBlock(blockNbr AS LONG) AS LOGIC
        RETURN _area:DeleteBlock(blockNbr)

    INTERNAL METHOD GetBlockType(blockNbr AS LONG) AS STRING
        RETURN _area:GetBlockType(blockNbr)

    INTERNAL METHOD GetBlockLen(blockNbr AS LONG) AS LONG
        RETURN _area:GetBlockLen(blockNbr)

    INTERNAL METHOD GetBlockPos(blockNbr AS LONG) AS LONG
        RETURN _area:GetBlockPos(blockNbr)

    INTERNAL METHOD GetRawValueWithHeader(nFldPos AS INT) AS BYTE[]
        USING VAR read := SELF:_oRdd:OpenMemoRead(_area, nFldPos, OUT VAR blockNbr)
        RETURN _area:GetBlock(blockNbr)

    /// <include file="XSharp.RDD.Docs.xml" path="doc/Flex.GetValue/*" />
    OVERRIDE METHOD GetValue(nFldPos AS INT) AS OBJECT
        RETURN Payload(SELF:GetRawValueWithHeader(nFldPos))

    PRIVATE STATIC METHOD Payload(block AS BYTE[]) AS BYTE[]
        IF block == NULL
            RETURN NULL
        ENDIF
        VAR bytes := BYTE[]{block:Length - FlexMemoToken.TokenLength}
        System.Array.Copy(block, FlexMemoToken.TokenLength, bytes, 0, bytes:Length)
        RETURN bytes

    /// <include file="XSharp.RDD.Docs.xml" path="doc/Flex.GetValueFile/*" />
    OVERRIDE METHOD GetValueFile(nFldPos AS LONG, fileName AS STRING) AS LOGIC
        IF SELF:_oRdd:_isMemoField(nFldPos)
            TRY
                RETURN _area:WriteBlockToFile(SELF:GetRawValueWithHeader(nFldPos), fileName)
            CATCH ex AS Exception
                SELF:Error(ex, Subcodes.ERDD_READ, Gencode.EG_READ, "DBFFPT.GetValueFile")
            END TRY
        ENDIF
        RETURN SUPER:GetValueFile(nFldPos, fileName)

    /// <include file="XSharp.RDD.Docs.xml" path="doc/Flex.GetValueLength/*" />
    OVERRIDE METHOD GetValueLength(nFldPos AS INT) AS LONG
        USING VAR read := SELF:_oRdd:OpenMemoRead(_area, nFldPos, OUT VAR blockNbr)
        RETURN _area:GetDataLen(blockNbr)

    /// <include file="XSharp.RDD.Docs.xml" path="doc/Flex.PutValue/*" />
    OVERRIDE METHOD PutValue(nFldPos AS INT, oValue AS OBJECT) AS LOGIC
        IF !_oRdd:_CheckReadOnlyWrite() .OR. _oRdd:RejectStorageChange(__FUNCTION__)
            RETURN FALSE
        ENDIF
        IF SELF:IsOpen .AND. oValue IS BYTE[] VAR bytes
            TRY

                VAR blockNbr := SELF:_oRdd:_getMemoBlockNumber(nFldPos)
                blockNbr := _area:PutBlock(blockNbr, bytes)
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
                blockNbr := _area:ReadBlockFromFile(blockNbr, fileName)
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
            _area:Zap()
            RETURN TRUE
        ELSE
            SELF:Error(FException(), Subcodes.EDB_NOTABLE, Gencode.EG_NOTABLE, "FPTMemo.Zap")
        ENDIF
        RETURN FALSE

    METHOD BlobInfo(nOrdinal AS INT, oBlobInfo AS XSharp.RDD.IBlobData) AS OBJECT
        LOCAL oResult := TRUE AS OBJECT
        IF nOrdinal == DbInfo.BLOB_DIRECT_IMPORT .OR. ;
            nOrdinal == DbInfo.BLOB_DIRECT_PUT .OR. ;
            nOrdinal == DbInfo.BLOB_ROOT_PUT
            IF !_oRdd:_CheckReadOnlyWrite() .OR. _oRdd:RejectStorageChange(__FUNCTION__)
                RETURN FALSE
            ENDIF
        ENDIF
        SWITCH nOrdinal

        CASE DbInfo.BLOB_GET
            VAR nFldPos := Convert.ToInt32(oBlobInfo:Data)
            IF SELF:_oRdd:_isMemoField(nFldPos)
                VAR rawData := SELF:GetRawValueWithHeader(nFldPos)
                oResult := _area:DecodeValue(rawData)
                IF oResult IS String VAR strResult
                    VAR nOffset := oBlobInfo:Start
                    VAR nLen    := oBlobInfo:Length
                    // Note that nOffSet is a 1 based offset !
                    nOffset -= 1
                    if nLen > strResult:Length - nOffset
                        nLen := strResult:Length - nOffset
                    endif
                    oResult := strResult:Substring(nOffset, nLen)
                ENDIF
            ENDIF
        OTHERWISE
            oResult := _area:BlobInfo(nOrdinal, oBlobInfo)
        END SWITCH

        RETURN oResult
END CLASS

END NAMESPACE
