//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING System.IO

#ifdef DEBUG
#define BLANK_DELETED
#endif

BEGIN NAMESPACE XSharp.RDD.FlexFile

/// <include file="XSharp.RDD.Docs.xml" path="doc/FlexArea/*" />
INTERNAL PARTIAL CLASS FlexArea

    PROTECT _oRdd       AS Workarea
    PROTECT _isFlex     AS LOGIC
    PRIVATE _foxHeader  AS FoxHeader
    PRIVATE _flexHeader AS FlexHeader
    PRIVATE _lockCount  AS LONG
    PRIVATE _nextFree   AS DWORD
    PRIVATE _hotHeader AS LOGIC
    PRIVATE _memoReuse AS LOGIC
    PRIVATE _freeIndex AS FlexFreeIndex
    PRIVATE _indexGeneration AS INT64
    PRIVATE _oStream   AS XSharp.IO.DbStream
    PROTECT _lockScheme AS DbfLocking
    PROTECT _blockSize  AS WORD

    internal property LenIndexRoot AS DWORD
        GET
            return (DWORD) _flexHeader:IndexLength
        END GET
        SET
            _flexHeader:IndexLength := (INT) value
            _hotHeader := TRUE
        END SET
    END PROPERTY
    internal property LocIndexRoot AS DWORD
        GET
            return (DWORD) _flexHeader:IndexLocation
        END GET
        SET
            _flexHeader:IndexLocation := (INT) value
            _hotHeader := TRUE
        END SET
    END PROPERTY

    INTERNAL PROPERTY RootPosition AS INT64 GET (INT64)SELF:_flexHeader:Root * _blockSize
    INTERNAL PROPERTY Stream AS XSharp.IO.DbStream GET _oStream
    INTERNAL PROPERTY IsOpen     AS LOGIC GET SELF:_oStream != NULL
    INTERNAL PROPERTY ReadOnly   AS LOGIC GET _oRdd:ReadOnly
    INTERNAL PROPERTY Shared AS LOGIC AUTO GET PRIVATE SET
    INTERNAL PROPERTY MemoReadLock AS LOGIC AUTO GET PRIVATE SET
    INTERNAL PROPERTY NextFree   AS DWORD GET _nextFree
    INTERNAL PROPERTY IsFlex AS LOGIC GET _isFlex
    INTERNAL PROPERTY ExportMode as INT AUTO

    INTERNAL CONSTRUCTOR(oRdd as Workarea)
        _oRdd  := oRdd
        SELF:_foxHeader   := FoxHeader{oRdd}
        SELF:_flexHeader  := FlexHeader{oRdd}
        SELF:_lockCount   := 0
        SELF:ExportMode   := BLOB_EXPORT_APPEND

    INTERNAL PROPERTY Codec AS FlexValueCodec GET FlexValueCodec{SELF:_oRdd}

    INTERNAL METHOD Error(ex AS Exception, iSubCode AS DWORD, iGenCode AS DWORD, strFunction AS STRING) AS VOID
        SELF:_oRdd:_dbfError(ex, iSubCode, iGenCode,strFunction)

    INTERNAL METHOD SetStream(oStream AS XSharp.IO.DbStream) AS VOID
        SELF:_freeIndex := NULL
        SELF:_hotHeader := FALSE
        SELF:_isFlex := FALSE
        IF oStream != NULL
            // The memo can be reopened shared independently of its table.
            SELF:Shared := _oRdd:Shared .OR. (_oRdd:Memo IS AbstractMemo VAR memo .AND. memo:Shared)
            SELF:_memoReuse := RuntimeState.MemoReuse
            SELF:MemoReadLock := RuntimeState.MemoReadLock
        ENDIF
        _oStream := oStream
        SELF:_flexHeader:Stream := oStream
        SELF:_foxHeader:Stream  := oStream
        RETURN

    INTERNAL METHOD Create(oStream AS XSharp.IO.DbStream, blocksize as word) AS LOGIC
        SELF:SetStream(oStream)
        IF ! SELF:_foxHeader:Write()
            SELF:Error(FException(), Subcodes.ERDD_CREATE_MEMO, Gencode.EG_WRITE, "FlexArea.CreateMemFile")
        ENDIF
        SELF:_flexHeader:Create()
        IF ! SELF:_flexHeader:Write()
            SELF:Error(FException(), Subcodes.ERDD_CREATE_MEMO, Gencode.EG_WRITE, "FlexArea.CreateMemFile")
        ENDIF
        SELF:_initContext()
        SELF:BlockSize := blocksize
        _nextFree :=  (DWORD) SELF:RoundToBlockSize(FoxHeader.FOXHEADER_LENGTH + FlexHeader.FLEXHEADER_LENGTH) / _blockSize
        SELF:WriteHeader()
        RETURN TRUE

    INTERNAL METHOD Open(oStream AS XSharp.IO.DbStream) AS LOGIC
        SELF:SetStream(oStream)
        IF !SELF:LockHeader(FALSE)
            RETURN FALSE
        ENDIF
        TRY
            SELF:_initContext()

        FINALLY
            SELF:UnLockHeader()
        END TRY
        RETURN TRUE

    INTERNAL METHOD Close() AS LOGIC
        IF SELF:IsOpen
            IF SELF:_lockCount > 0
                SELF:UnLockHeader()
            ENDIF
            VAR closed := _oStream:SafeClose()
            SELF:SetStream(NULL)
            RETURN closed
        ENDIF
        RETURN FALSE

    INTERNAL METHOD LockHeader(refreshHeaders AS LOGIC) AS LOGIC
        IF SELF:Shared .AND. SELF:_lockCount == 0 .AND. !_oStream:TryMemoLock(0, !SELF:_oRdd:CheckedMemoAccess(), OUT VAR failure)
            IF RddExtensions.IsMemoContention(failure)
                SELF:Error(failure, Subcodes.ERDD_WRITE_LOCK_TIMEOUT, Gencode.EG_LOCK_TIMEOUT, "FlexArea.LockHeader")
            ELSE
                SELF:Error(failure, Subcodes.ERDD_INIT_LOCK, Gencode.EG_LOCK_ERROR, "FlexArea.LockHeader")
            ENDIF
            RETURN FALSE
        ENDIF
        IF SELF:_freeIndex != NULL .AND. (SELF:Shared .OR. SELF:_indexGeneration != _oStream:Generation)
            SELF:_freeIndex := NULL
        ENDIF
        SELF:_lockCount++
        IF SELF:Shared .AND. refreshHeaders .AND. SELF:_lockCount == 1
            TRY
                SELF:ReadHeader()
            CATCH
                SELF:UnLockHeader()
                THROW
            END TRY
        ENDIF
        RETURN TRUE

    INTERNAL METHOD UnLockHeader(reading := FALSE AS LOGIC) AS LOGIC
        SELF:_lockCount--
        IF SELF:_lockCount > 0
            RETURN TRUE
        ENDIF
        LOCAL saved := FALSE AS LOGIC
        TRY
            IF !reading .AND. SELF:_hotHeader
                SELF:WriteHeader()
            ENDIF
            IF !reading .AND. SELF:Shared
                _oStream:Flush()
            ENDIF
            IF SELF:_freeIndex != NULL
                SELF:_indexGeneration := _oStream:Generation
            ENDIF
            saved := TRUE
        FINALLY
            IF SELF:Shared .AND. !_oStream:SafeUnlock(0, 1) .AND. saved
                SELF:Error(FException(), Subcodes.ERDD_UNLOCKED, Gencode.EG_UNLOCKED, "FlexArea.UnLockHeader")
            ENDIF
        END TRY
        RETURN TRUE

    PRIVATE METHOD _initContext() AS VOID
        SELF:_lockScheme:Initialize( DbfLockingModel.FoxPro )
        SELF:ReadHeader()
        IF ( SELF:BlockSize == 0 )
            SELF:BlockSize := Convert.ToUInt16(XSharp.RuntimeState.MemoBlockSize)
            SELF:WriteHeader()
        ENDIF


    /// <include file="XSharp.RDD.Docs.xml" path="doc/FlexArea.GetBlock/*" />
    INTERNAL METHOD GetBlock(blockNbr AS INT) AS BYTE[]
        IF blockNbr == 0
            RETURN NULL
        ENDIF
        VAR length := SELF:ReadDataLength(blockNbr, OUT VAR complete, FALSE)
        IF !complete
            RETURN NULL
        ENDIF
        length += FlexMemoToken.TokenLength
        VAR block := BYTE[]{length}
        IF !_oStream:SafeReadAt((INT64)blockNbr * SELF:_blockSize, block, length)
            SELF:Error(FException(), Subcodes.ERDD_READ, Gencode.EG_READ, "FlexArea.GetBlock")
        ENDIF
        RETURN block

    /// <include file="XSharp.RDD.Docs.xml" path="doc/FlexArea.WriteBlockToFile/*" />
    INTERNAL METHOD WriteBlockToFile(nBlockNr as INT, FileName as STRING) AS LOGIC
        RETURN SELF:WriteBlockToFile(SELF:GetBlock(nBlockNr), FileName)

    INTERNAL METHOD WriteBlockToFile(block AS BYTE[], FileName AS STRING) AS LOGIC
        IF block != NULL
            TRY
                // So, extract the "real" Data
                IF SELF:ExportMode == BLOB_EXPORT_APPEND
                    LOCAL file := System.IO.File.OpenWrite(FileName) AS FileStream
                    file:Seek(0, SeekOrigin.End)
                    file:Write(block, 8, block:Length-8)
                    file:Close()
                ELSE
                    LOCAL file := System.IO.File.Create(FileName) AS FileStream
                    file:Write(block, 8, block:Length-8)
                    file:Close()
                ENDIF
                RETURN TRUE
            CATCH e as Exception
                SELF:Error(e, Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexArea.WriteBlockToFile")
            END TRY
        ENDIF
        RETURN FALSE

    INTERNAL METHOD SetBlockPos(blockNbr AS LONG) AS LOGIC
        // Get the raw data length
        IF blockNbr > 0
            LOCAL iOffset := SELF:GetBlockPos(blockNbr) AS LONG
            // Go to the blockNbr position
            RETURN _oStream:SafeSetPos(iOffset)
        ENDIF
        RETURN FALSE

    INTERNAL METHOD GetDataLen(blockNbr AS LONG) AS LONG
        RETURN SELF:ReadDataLength(blockNbr, OUT NULL, TRUE)

    PRIVATE METHOD ReadDataLength(blockNbr AS LONG, complete OUT LOGIC, lengthOnly AS LOGIC, forWrite := FALSE AS LOGIC) AS LONG
        complete := TRUE
        IF blockNbr == 0
            RETURN 0
        ENDIF
        VAR offset := (INT64)blockNbr * SELF:_blockSize
        // A buffered stream can still supply token bytes beyond the current EOF.
        VAR available := IIF(SELF:IsOpen, _oStream:Length - offset, -1L)
        IF available >= 0 .AND. available < FlexMemoToken.TokenLength .AND. lengthOnly .AND. ;
                !forWrite .AND. !SELF:_oRdd:CheckedMemoAccess()
            RETURN 0
        ENDIF
        VAR token := FlexMemoToken{NULL, _oStream}
        IF blockNbr < 0 .OR. available < FlexMemoToken.TokenLength .OR. !_oStream:SafeSetPos(offset) .OR. !token:Read()
            SELF:Error(FException(), Subcodes.ERDD_READ, Gencode.EG_READ, "FlexArea.GetDataLen")
            RETURN 0
        ENDIF
        // Check the complete block before adding the token size or allocating a buffer.
        VAR length := token:Length
        IF forWrite .AND. SELF:IsFlex .AND. (offset < FoxHeader.FOXHEADER_LENGTH + FlexHeader.FLEXHEADER_LENGTH .OR. ;
                token:DataType == FlexFieldType.IndexBlock .OR. token:DataType == FlexFieldType.Delete)
            SELF:Error(NULL, Subcodes.ERDD_READ, Gencode.EG_CORRUPTION, "FlexArea.GetBlockLen")
        ENDIF
        // A classic length query reports the declared size even when the payload is short.
        // Reading the value then returns blank without allocating from the untrusted length.
        complete := length <= available - FlexMemoToken.TokenLength
        IF length < 0 .OR. length > Int32.MaxValue - FlexMemoToken.TokenLength .OR. ;
                (!complete .AND. (forWrite .OR. SELF:_oRdd:CheckedMemoAccess()))
            SELF:Error(NULL, Subcodes.ERDD_READ, Gencode.EG_CORRUPTION, "FlexArea.GetDataLen")
            RETURN 0
        ENDIF
        // A shared reader can still have a pointer to a merged free range.
        IF SELF:Shared .AND. SELF:IsFlex .AND. token:DataType == FlexFieldType.Delete
            complete := FALSE
            RETURN 0
        ENDIF
        RETURN length

    INTERNAL METHOD GetBlockLen(blockNbr AS LONG, forWrite := FALSE AS LOGIC) AS LONG
        RETURN SELF:ReadDataLength(blockNbr, OUT NULL, TRUE, forWrite) + FlexMemoToken.TokenLength

    INTERNAL METHOD GetBlockPos(blockNbr AS LONG) AS LONG
        RETURN blockNbr * SELF:_blockSize


    INTERNAL METHOD WriteFiller(nToWrite AS LONG, fillByte as Byte) AS LOGIC
        VAR last := IIF(fillByte == 0, 0, 1)
        DO WHILE nToWrite > last
            VAR count := Math.Min(nToWrite - last, Zeroes:Length)
            IF !_oStream:SafeWrite(Zeroes, count)
                SELF:Error(FException(), Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexArea.WriteFiller")
                RETURN FALSE
            ENDIF
            nToWrite -= count
        ENDDO
        IF nToWrite == 1 .AND. !_oStream:SafeWriteByte(fillByte)
            SELF:Error(FException(), Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexArea.WriteFiller")
            RETURN FALSE
        ENDIF
        RETURN TRUE

    PRIVATE STATIC INITONLY Zeroes := BYTE[]{8192} AS BYTE[]

    METHOD WriteBlock (bytes AS BYTE[]) AS LOGIC
        local lOk as LOGIC
        lOk := _oStream:SafeWrite(bytes, bytes:Length)
        IF ! lOk
            SELF:Error(FException(), Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexArea.WriteBlock")
        ENDIF
        return lOk
    END METHOD

    METHOD WriteBlockFiller(nBlockLength AS LONG, fillByte as Byte) AS LOGIC
        // write remainder of block
        LOCAL nToWrite AS LONG
        LOCAL lOk as LOGIC
        nToWrite := SELF:CalculateFillerSpace( nBlockLength)
        IF nToWrite != 0
            lOk := SELF:WriteFiller(nToWrite, fillByte)
        ELSE
            lOk := TRUE
        ENDIF
        RETURN lOk
    end method

    INTERNAL METHOD SetNewFileLength(nNewLength AS INT64) AS VOID
        IF SELF:IsOpen
            IF !_oStream:SafeSetLength(nNewLength)
                SELF:Error(FException(), Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexArea.SetNewFileLength")
                RETURN
            ENDIF
            SELF:_nextFree := (DWORD)(nNewLength / _blockSize)
            SELF:_hotHeader := TRUE
        ENDIF
        RETURN


    /// <include file="XSharp.RDD.Docs.xml" path="doc/FlexArea.PutBlock/*" />
    INTERNAL METHOD PutBlock(nOldPtr as INT, bytes as BYTE[], direct := FALSE AS LOGIC) AS INT
        IF !SELF:LockHeader(TRUE)
            RETURN -1
        ENDIF
        LOCAL blockNr := -1 AS INT
        TRY
            IF SELF:IsFlex
                IF bytes == NULL .OR. bytes:Length < FlexMemoToken.TokenLength
                    SELF:Error(NULL, Subcodes.ERDD_WRITE, Gencode.EG_CORRUPTION, "FlexArea.PutBlock")
                ENDIF
                VAR token := FlexMemoToken{bytes}
                IF token:Length < 0 .OR. token:Length > bytes:Length - FlexMemoToken.TokenLength .OR. ;
                        token:DataType == FlexFieldType.IndexBlock .OR. token:DataType == FlexFieldType.Delete
                    SELF:Error(NULL, Subcodes.ERDD_WRITE, Gencode.EG_CORRUPTION, "FlexArea.PutBlock")
                ENDIF
            ENDIF
            VAR needed := SELF:RoundToBlockSize(bytes:Length)
            VAR prior := IIF(nOldPtr == 0, 0, SELF:RoundToBlockSize(SELF:GetBlockLen(nOldPtr, TRUE)))
            IF prior >= needed
                VAR pos := (INT64)nOldPtr * _blockSize
                SELF:WriteBlockAt(pos, bytes)
                IF prior - needed >= FlexMemoToken.TokenLength .AND. SELF:CanTrack
                    SELF:ReleaseSpace(pos + needed, prior - needed)
                ENDIF
                blockNr := nOldPtr
            ELSE
                blockNr := SELF:AllocateBlock(bytes, needed)
                IF direct .AND. nOldPtr > 0 .AND. blockNr > 0
                    SELF:DeleteBlock(nOldPtr)
                ENDIF
            ENDIF
        FINALLY
            SELF:UnLockHeader()
        END TRY
        RETURN blockNr

    PRIVATE METHOD WriteBlockAt(pos AS INT64, bytes AS BYTE[]) AS VOID
        IF !_oStream:SafeSetPos(pos)
            SELF:Error(FException(), Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexArea.PutBlock")
            RETURN
        ENDIF
        IF SELF:WriteBlock(bytes)
            SELF:WriteBlockFiller(bytes:Length, LEFTOVER_DATASPACE_PAD)
        ENDIF
        RETURN

    INTERNAL METHOD ReadBlockFromFile(nBlock as LONG, cFileName as STRING, direct := FALSE AS LOGIC) AS LONG
        LOCAL bFile AS BYTE[]
        IF XSharp.Core.Functions.File(cFileName)
            TRY
                cFileName := FPathName()
                bFile := System.IO.File.ReadAllBytes(cFileName)
                VAR kind := IIF(bFile:Length > UInt16.MaxValue, FlexFieldType.StringLong, FlexFieldType.String)
                RETURN SELF:PutBlock(nBlock, FlexValueCodec.EncodeBytes(bFile, kind), direct)
            CATCH e as Exception
                SELF:Error(e, Subcodes.ERDD_READ, Gencode.EG_READ, "FlexArea.ReadBlockFromFile")
            END TRY
        ENDIF
        RETURN -1

    INTERNAL METHOD RoundToBlockSize(nSize AS LONG) AS LONG
        IF SELF:_blockSize > 1
            VAR nDiff := nSize % _blockSize
            IF nDiff != 0
                IF nSize > Int32.MaxValue - (_blockSize - nDiff)
                    SELF:Error(NULL, Subcodes.ERDD_WRITE, Gencode.EG_DATAWIDTH, "FlexArea.RoundToBlockSize")
                ENDIF
                nSize += _blockSize - nDiff
            ENDIF
        ENDIF
        RETURN nSize

    INTERNAL METHOD CalculateFillerSpace(nSize AS LONG) AS LONG
        IF SELF:_blockSize > 1
            LOCAL nToFill AS LONG
            nToFill := nSize %  SELF:_blockSize
            IF nToFill > 0
                nToFill := SELF:_blockSize - nToFill
                RETURN nToFill
            ENDIF
        ENDIF
        RETURN 0


    PROPERTY BlockSize 	 AS WORD
        GET
            RETURN _blockSize
        END GET
        SET
            _blockSize := value
            IF value >= MIN_FOXPRO_BLOCKSIZE
                SELF:_foxHeader:BlockSize := value
            ELSEIF SELF:_isFlex
                SELF:_foxHeader:BlockSize := 0
                IF value >= MIN_FOXPRO_BLOCKSIZE
                    SELF:_flexHeader:AltBlockSize := 0
                ELSE
                    SELF:_flexHeader:AltBlockSize := value
                ENDIF
            ENDIF
        END SET
    END PROPERTY

    METHOD Zap() AS LOGIC
        IF SELF:IsOpen
            SELF:_freeIndex := NULL
            SELF:SetNewFileLength(0)
            SELF:_foxHeader:Clear()
            var size := FoxHeader.FOXHEADER_LENGTH
            IF SELF:IsFlex
                SELF:_flexHeader:Clear()
                size += FlexHeader.FLEXHEADER_LENGTH
            ENDIF
            _nextFree :=  (DWORD) SELF:RoundToBlockSize(size) / _blockSize
            SELF:WriteHeader()
            RETURN TRUE
        ENDIF
        RETURN FALSE

    PRIVATE METHOD ReadHeader() AS LOGIC
        VAR savedPos := _oStream:Position
        VAR nFileLen := _oStream:Length

        IF ! SELF:_foxHeader:Read()
            SELF:Error(FException(), Subcodes.ERDD_READ, Gencode.EG_READ, "FlexArea.ReadHeader")
        ENDIF
        _blockSize := SELF:_foxHeader:BlockSize
        _nextFree  := (DWORD) SELF:_foxHeader:NextFree
        // read Flex Header
        IF nFileLen >= 1024
            IF ! SELF:_flexHeader:Read()
                SELF:Error(FException(), Subcodes.ERDD_READ, Gencode.EG_READ, "FlexArea.ReadHeader")
            ENDIF
            _isFlex := SELF:_flexHeader:Valid
            IF _blockSize == 0 .AND. SELF:_flexHeader:AltBlockSize != 0
                SELF:_blockSize     := SELF:_flexHeader:AltBlockSize
            ENDIF
        ELSE
            _isFlex := FALSE
        ENDIF
        IF !_oStream:SafeSetPos(savedPos)
            SELF:Error(FException(), Subcodes.ERDD_READ, Gencode.EG_READ, "FlexArea.ReadHeader")
        ENDIF
        RETURN TRUE

    METHOD WriteHeader() AS VOID
        IF SELF:IsOpen .AND. ! SELF:ReadOnly
            IF SELF:_blockSize >= MIN_FOXPRO_BLOCKSIZE
                SELF:_foxHeader:BlockSize := _blockSize
            ENDIF
            SELF:_foxHeader:NextFree   := (LONG) _nextFree
            IF ! SELF:_foxHeader:Write()
                SELF:Error(FException(), Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexArea.WriteHeader")
            ENDIF
            // write flex header
            IF SELF:IsFlex
                IF SELF:_blockSize >= MIN_FOXPRO_BLOCKSIZE
                    SELF:_flexHeader:AltBlockSize := 0
                ELSE
                    SELF:_flexHeader:AltBlockSize := SELF:_blockSize
                ENDIF
                IF ! SELF:_flexHeader:Write()
                    SELF:Error(FException(), Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexArea.WriteHeader")
                ENDIF
            ENDIF
        ENDIF
        SELF:_hotHeader := FALSE
        RETURN


    INTERNAL METHOD GetBlockType(blockNbr AS INT) AS STRING
        IF SELF:SetBlockPos(blockNbr)
            VAR token := FlexMemoToken{NULL, _oStream}
            IF token:Read()
                RETURN FlexValueCodec.BlockType(token:DataType)
            ENDIF
        ENDIF
        RETURN "?"

    METHOD BlobInfo(nOrdinal AS INT, oBlobInfo as XSharp.RDD.IBlobData) AS OBJECT
        LOCAL blockNr as LONG
        LOCAL oResult := TRUE AS OBJECT
        local bData   as byte[]
        SWITCH nOrdinal

        CASE DbFieldInfo.DBS_BLOB_DIRECT_TYPE
            blockNr := oBlobInfo:Pointer
            oResult := SELF:GetBlockType(blockNr)

        CASE DbFieldInfo.DBS_BLOB_DIRECT_LEN
            blockNr := oBlobInfo:Pointer
            oResult := SELF:GetBlockLen(blockNr)

        CASE DbInfo.BLOB_DIRECT_IMPORT
            blockNr := oBlobInfo:Pointer
            IF oBlobInfo:Data is STRING VAR strValue
                oResult := SELF:ReadBlockFromFile(blockNr, strValue, TRUE)
            ENDIF
        CASE DbInfo.BLOB_DIRECT_EXPORT
            blockNr := oBlobInfo:Pointer
            IF oBlobInfo:Data is STRING VAR strValue
                oResult := SELF:WriteBlockToFile(blockNr, strValue)
            ENDIF
        CASE DbInfo.BLOB_DIRECT_GET
            blockNr := oBlobInfo:Pointer
            bData   := SELF:GetBlock(blockNr)
            oResult := SELF:Codec:DecodeValue(bData)
            if oBlobInfo:Start != 0 .or. oBlobInfo:Length != Int32.MaxValue
                LOCAL nStart as LONG
                LOCAL nLen   as LONG
                IF oResult IS String VAR strValue
                    IF oBlobInfo:Start >= 0
                        nStart := oBlobInfo:Start-1
                    ELSE
                        nStart := strValue:Length + oBlobInfo:Start
                    ENDIF
                    nLen   := Math.Min(strValue:Length - nStart, oBlobInfo:Length)
                    oResult := strValue:Substring(nStart, nLen)
                ELSEIF oResult IS Byte[] VAR bytes
                    IF oBlobInfo:Start >= 0
                        nStart := oBlobInfo:Start-1
                    ELSE
                        nStart := bytes:Length + oBlobInfo:Start
                    ENDIF
                    nLen := Math.Min(bytes:Length - nStart, oBlobInfo:Length)
                    var aResult := Byte[]{nLen}
                    System.Array.Copy(bytes,nStart,aResult,0, nLen)
                    oResult :=aResult
                ENDIF
            ENDIF

        CASE DbInfo.BLOB_DIRECT_PUT
            blockNr := oBlobInfo:Pointer
            bData   := SELF:Codec:EncodeValue(oBlobInfo:Data)
            oResult := SELF:PutBlock(blockNr, bData, TRUE)
        CASE DbInfo.BLOB_ROOT_GET
            oResult := NULL
            IF SELF:_isFlex .AND. SELF:LockHeader(TRUE)
                TRY
                    bData := SELF:GetBlock(SELF:_flexHeader:Root)
                FINALLY
                    SELF:UnLockHeader(TRUE)
                END TRY
                IF bData != NULL
                    oResult := SELF:Codec:DecodeValue(bData)
                ENDIF
            ENDIF
        CASE DbInfo.BLOB_ROOT_PUT
            IF !SELF:_isFlex .OR. !SELF:LockHeader(TRUE)
                RETURN FALSE
            ENDIF
            TRY
                bData := SELF:Codec:EncodeValue(oBlobInfo:Data)
                VAR previous := SELF:_flexHeader:Root
                blockNr := SELF:PutBlock(previous, bData)
                IF blockNr <= 0
                    RETURN FALSE
                ENDIF
                SELF:_flexHeader:Root := blockNr
                SELF:WriteHeader()
                IF previous > 0 .AND. previous != blockNr
                    SELF:DeleteBlock(previous)
                ENDIF
            FINALLY
                SELF:UnLockHeader()
            END TRY
        CASE DbInfo.BLOB_ROOT_LOCK
            IF SELF:_isFlex
                oResult := SELF:_flexHeader:RootLock()
            ENDIF
        CASE DbInfo.BLOB_ROOT_UNLOCK
            IF SELF:_isFlex
                oResult := SELF:_flexHeader:RootUnLock()
            ENDIF
        OTHERWISE
            NOP
        END SWITCH
        RETURN oResult

#region constants
    INTERNAL CONST MIN_FOXPRO_BLOCKSIZE     := 32 AS LONG
#ifdef BLANK_DELETED
    INTERNAL CONST LEFTOVER_DATASPACE_PAD   := 0xAF as byte  // '»'  // data pad to block boundary
    INTERNAL CONST DELETED_DATA             := 0xF0 as byte  // '≡'  // deleted data
#else
    INTERNAL CONST LEFTOVER_DATASPACE_PAD   := 0 as byte
    INTERNAL CONST DELETED_DATA             := 0 as byte
#endif

#endregion
END CLASS
END NAMESPACE
