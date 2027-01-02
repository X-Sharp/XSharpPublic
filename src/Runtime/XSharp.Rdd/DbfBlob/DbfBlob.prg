//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING System.Diagnostics
USING XSharp.RDD.FlexFile

BEGIN NAMESPACE XSharp.RDD
/// <include file="XSharp.RDD.Docs.xml" path="doc/DBFBLOB/*" />
[DebuggerDisplay("{Driver,q} ({Alias,nq})")];
CLASS DBFBLOB INHERIT Workarea
    PRIVATE _blobs AS FlexBlob

    STATIC PROPERTY DefExt AS STRING AUTO
    STATIC CONSTRUCTOR
        DefExt := DBV_MEMOEXT

    CONSTRUCTOR
        SUPER()
        SELF:_blobs := FlexBlob{SELF}

    INTERNAL METHOD Error(ex AS Exception, iSubCode AS DWORD, iGenCode AS DWORD, strFunction AS STRING) AS VOID
        SELF:_dbfError(ex, iSubCode, iGenCode,strFunction)

    /// <inheritdoc />
    OVERRIDE PROPERTY Driver AS STRING GET nameof(DBFBLOB)
    PROTECT PROPERTY IsOpen AS LOGIC GET SELF:_hFile != F_ERROR
    OVERRIDE METHOD Open(info AS DbOpenInfo ) AS LOGIC
        LOCAL isOk AS LOGIC
        SELF:SetOpenInfo(info, DefExt, FALSE)

        SELF:_hFile    := FOpen(SELF:_FileName, SELF:OpenInfo:FileMode)
        IF SELF:IsOpen
            isOk := SELF:_blobs:Area:Open(XSharp.IO.DbStream{SELF:_hFile})
        ELSE
            SELF:Error( FException(),ERDD.OPEN_FILE, XSharp.Gencode.EG_OPEN ,"DBFBLOB.Open")
            isOk := FALSE
        ENDIF
        //
        RETURN isOk

    OVERRIDE METHOD Close() AS LOGIC
        local isOk := FALSE as LOGIC
        IF SELF:IsOpen
            isOk := SUPER:Close()
            isOk := SELF:_blobs:Area:Close() .AND. isOk
            SELF:_hFile := F_ERROR
        ENDIF
        RETURN isOk

    OVERRIDE METHOD Create(info AS DbOpenInfo) AS LOGIC
        LOCAL isOk := FALSE AS LOGIC
        SELF:SetOpenInfo( info, DefExt, TRUE)
        SELF:_hFile    := FCreate2( SELF:_FileName, FO_EXCLUSIVE | FO_UNBUFFERED)
        IF SELF:IsOpen
            VAR stream := XSharp.IO.DbStream{SELF:_hFile}
            SELF:_FileName := stream:FileName
            isOk := SELF:_blobs:Area:Create(stream, 1)
        ELSE
            SELF:Error( FException(), ERDD.CREATE_FILE, XSharp.Gencode.EG_CREATE, "DBFBLOB.Create")
        ENDIF

        RETURN isOk

    OVERRIDE METHOD CreateFields(aFields AS RddFieldInfo[]) AS LOGIC
        SELF:SetFieldExtent(1)
        local oField as RddFieldInfo
        oField := RddFieldInfo{"NOFIELDS","L",1,0}
        SELF:AddField(oField)
        RETURN TRUE

    OVERRIDE METHOD Info(nOrdinal as int, oNewValue as object) AS OBJECT
        IF SELF:_blobs:TryInfo(nOrdinal, oNewValue, OUT VAR result)
            RETURN result
        ENDIF
        RETURN SUPER:Info(nOrdinal, oNewValue)
END CLASS

END NAMESPACE
