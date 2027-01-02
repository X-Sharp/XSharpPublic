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

INTERNAL SEALED CLASS FPTMemo INHERIT FlexMemo
    STATIC PROPERTY DefExt AS STRING AUTO

    STATIC CONSTRUCTOR
        DefExt := FPT_MEMOEXT

    CONSTRUCTOR(oRDD AS DBF)
        SUPER(oRDD)

    PROTECTED OVERRIDE METHOD MemoExtension(cDbfName AS STRING) AS STRING
        SWITCH System.IO.Path.GetExtension(cDbfName):ToLower()
        CASE ".vcx"         // Control Library
            RETURN ".VCT"
        CASE ".scx"         // Screen
            RETURN ".SCT"
        CASE ".pjx"         // Project
            RETURN ".PJT"
        CASE ".frx"         // Report
            RETURN ".FRT"
        CASE ".lbx"         // Label
            RETURN ".LBT"
        CASE ".mnx"         // Menu
            RETURN ".MNT"
        CASE ".dbc"         // database container
            RETURN ".dct"
        END SWITCH
        VAR cExt := RuntimeState.GetValue<STRING>(Set.MemoExt)
        IF ! String.IsNullOrEmpty(cExt)
            IF ! cExt.StartsWith(".")
                cExt := "."+cExt
                RuntimeState.SetValue(Set.MemoExt, cExt)
            ENDIF
            RETURN cExt
        ENDIF
        RETURN FPT_MEMOEXT

    INTERNAL METHOD DetachStorage() AS VOID
        SELF:_oStream := NULL
        SELF:_area:SetStream(NULL)
        RETURN

    OVERRIDE METHOD CloseMemFile() AS LOGIC
        RETURN !_oRdd:RejectStorageChange(__FUNCTION__) .AND. SUPER:CloseMemFile()

    OVERRIDE METHOD CreateMemFile(info AS DbOpenInfo) AS LOGIC
        RETURN !_oRdd:RejectStorageChange(__FUNCTION__) .AND. SUPER:CreateMemFile(info)

    OVERRIDE METHOD OpenMemFile(info AS DbOpenInfo) AS LOGIC
        IF !SELF:IsOpen .AND. info?:CursorSource IS DBF VAR source .AND. source:Memo IS FPTMemo VAR memo
            // Use the source's actual file even if SET MEMOEXT has changed.
            SELF:FileName := memo:FileName
            SELF:Extension := memo:Extension
            SELF:BlockSize := memo:BlockSize
            SELF:_ReadOnly := TRUE
            SELF:_Shared := FALSE
            SELF:_oStream := memo:_oStream
            IF _oStream:Length < FoxHeader.FOXHEADER_LENGTH
                _oRdd:_dbfError(ERDD.CORRUPT_HEADER, Gencode.EG_CORRUPTION, "FPTMemo.OpenMemFile")
                RETURN FALSE
            ENDIF
            RETURN SELF:_area:Open(_oStream)
        ENDIF
        RETURN !_oRdd:RejectStorageChange(__FUNCTION__) .AND. SUPER:OpenMemFile(info)
END CLASS

END NAMESPACE
