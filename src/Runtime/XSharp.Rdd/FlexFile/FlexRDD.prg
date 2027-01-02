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

// Keep navigation and the hot record buffer on DBF. Each concrete driver
// must dispatch unhandled requests through its own immediate parent.
PARTIAL CLASS DBF
    PRIVATE METHOD PrepareFlexWrite() AS LOGIC
        SELF:ForceRel()
        // GoHot saves the original index keys before a field changes.
        RETURN SELF:_readRecord() .AND. (SELF:_Hot .OR. SELF:GoHot())

    PRIVATE PROTECTED METHOD TryPutFlexValue(memo AS FlexMemo, position AS INT, value AS OBJECT, written OUT LOGIC) AS LOGIC
        written := FALSE
        IF !SELF:_CheckReadOnlyWrite()
            RETURN TRUE
        ENDIF
        IF SELF:EoF
            written := TRUE
            RETURN TRUE
        ENDIF
        IF !SELF:PrepareFlexWrite()
            RETURN TRUE
        ENDIF
        VAR column := SELF:_GetColumn(position) ASTYPE DbfColumn
        IF column == NULL
            RETURN TRUE
        ENDIF
        IF !column:IsMemo
            written := column:PutValue(value, SELF:_RecordBuffer)
        ELSEIF !SELF:HasMemo
            RETURN FALSE
        ELSE
            written := memo:PutField(position, column, value)
        ENDIF
        RETURN TRUE

    PRIVATE PROTECTED METHOD PutFlexFile(memo AS FlexMemo, position AS INT, fileName AS STRING) AS LOGIC
        RETURN SELF:_CheckReadOnlyWrite() .AND. SELF:PrepareFlexWrite() .AND. memo:PutValueFile(position, fileName)

    // A subclass can query Info from Shared or ReadOnly while AbstractMemo
    // is still constructing the handler.
    PRIVATE PROTECTED METHOD TryFlexInfo(memo AS FlexMemo, ordinal AS INT, value AS OBJECT, result OUT OBJECT) AS LOGIC
        SWITCH ordinal
        CASE DbInfo.DBI_MEMOEXT
            // Closed DBV and FPT drivers have always shared this default.
            result := IIF(memo != NULL .AND. memo:IsOpen, System.IO.Path.GetExtension(memo:FileName), FPTMemo.DefExt)
            IF value IS STRING VAR extension
                FPTMemo.DefExt := extension
            ENDIF
        CASE DbInfo.DBI_MEMOBLOCKSIZE WHEN memo != NULL
        CASE DbInfo.DBI_MEMOFIELD
            VAR blockSize := ordinal == DbInfo.DBI_MEMOBLOCKSIZE
            result := IIF(blockSize, (OBJECT)memo:BlockSize, "")
            IF value != NULL
                TRY
                    VAR number := Convert.ToInt32(value)
                    IF blockSize
                        memo:BlockSize := (WORD)number
                    ELSE
                        result := SELF:GetValue(number)
                    ENDIF
                CATCH ex AS Exception
                    result := ""
                    SELF:_dbfError(ex, Subcodes.ERDD_DATATYPE, Gencode.EG_DATATYPE, "Info")
                END TRY
            ENDIF
        CASE DbInfo.DBI_MEMOTYPE
            result := DB_MEMO_FPT
        CASE DbInfo.DBI_MEMOVERSION
            result := DB_MEMOVER_STD
        OTHERWISE
            result := NULL
            RETURN memo != NULL .AND. memo:TryBlobInfo(ordinal, value, OUT result)
        END SWITCH
        RETURN TRUE
END CLASS

INTERNAL ABSTRACT PARTIAL CLASS FlexMemo
    PRIVATE PROPERTY Raw AS LOGIC GET ((IRawData)SELF:_oRdd):ReturnRawData

    INTERNAL METHOD GetField(position AS INT) AS OBJECT
        VAR column := SELF:_oRdd:_GetColumn(position) ASTYPE DbfColumn
        VAR data := SELF:GetRawValueWithHeader(position)
        VAR raw := SELF:Raw
        IF column != NULL .AND. column:IsNull() .AND. !raw
            RETURN DBNull.Value
        ENDIF
        RETURN SELF:DecodeField(column, data, raw)

    INTERNAL METHOD PutField(position AS INT, column AS DbfColumn, value AS OBJECT) AS LOGIC
        VAR isNull := value == NULL .OR. value == DBNull.Value
        IF isNull .OR. value IS STRING VAR text .AND. text:Length == 0
            RETURN SELF:_oRdd:StoreMemoPointer(column, 0, isNull)
        ENDIF
        VAR data := SELF:EncodeField(column, value, SELF:Raw)
        RETURN SELF:PutValue(position, data) .AND. SELF:_oRdd:StoreMemoPointer(column, SELF:LastWrittenBlockNumber)

    INTERNAL METHOD TryFieldInfo(position AS INT, ordinal AS INT, result OUT OBJECT) AS LOGIC
        result := NULL
        IF !SELF:_oRdd:_isMemoField(position) .OR. ;
                (ordinal != DBS_BLOB_TYPE .AND. ordinal != DBS_BLOB_LEN .AND. ordinal != DBS_BLOB_POINTER)
            RETURN FALSE
        ENDIF
        USING VAR read := SELF:_oRdd:OpenMemoRead(SELF:Area, position, OUT VAR block)
        SWITCH ordinal
        CASE DBS_BLOB_TYPE
            result := SELF:Area:GetBlockType(block)
        CASE DBS_BLOB_LEN
            result := SELF:Area:GetBlockLen(block)
        CASE DBS_BLOB_POINTER
            result := SELF:Area:GetBlockPos(block) + FlexMemoToken.TokenLength
        END SWITCH
        RETURN TRUE
END CLASS

END NAMESPACE
