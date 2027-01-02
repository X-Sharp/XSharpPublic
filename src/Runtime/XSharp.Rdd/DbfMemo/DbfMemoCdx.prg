//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Diagnostics
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.RDD

/// <summary>DBF tables with CDX indexes and DBV memos.</summary>
[DebuggerDisplay("{Driver,q} ({Alias,nq})")];
CLASS DBFMEMOCDX INHERIT DBFCDX IMPLEMENTS IRawData
    PRIVATE INITONLY _flexMemo AS FlexMemo

    CONSTRUCTOR()
        SUPER()
        SELF:_flexMemo := DBVMemo{SELF}
        SELF:_Memo := SELF:_flexMemo

    OVERRIDE PROPERTY Driver AS STRING GET nameof(DBFMEMOCDX)

    OVERRIDE METHOD Create(openInfo AS DbOpenInfo) AS LOGIC
        IF !SUPER:Create(openInfo)
            RETURN FALSE
        ENDIF
        SELF:_Header:Version := DBFVersion.FoxBaseDBase3NoMemo
        RETURN TRUE

    // Handle DBV fields here, before the CDX parent applies its FPT rules.
    OVERRIDE METHOD GetValue(nFldPos AS LONG) AS OBJECT
        IF SELF:_isMemoField(nFldPos)
            RETURN SELF:_flexMemo:GetField(nFldPos)
        ENDIF
        RETURN SUPER:GetValue(nFldPos)

    OVERRIDE METHOD PutValue(nFldPos AS LONG, oValue AS OBJECT) AS LOGIC
        IF SELF:TryPutFlexValue(SELF:_flexMemo, nFldPos, oValue, OUT VAR written)
            RETURN written
        ENDIF
        RETURN SUPER:PutValue(nFldPos, oValue)

    OVERRIDE METHOD FieldInfo(nFldPos AS LONG, nOrdinal AS LONG, oNewValue AS OBJECT) AS OBJECT
        IF SELF:_flexMemo:TryFieldInfo(nFldPos, nOrdinal, OUT VAR result)
            RETURN result
        ENDIF
        RETURN SUPER:FieldInfo(nFldPos, nOrdinal, oNewValue)

    OVERRIDE METHOD Info(nOrdinal AS INT, oNewValue AS OBJECT) AS OBJECT
        IF SELF:_flexMemo:TryInfo(nOrdinal, oNewValue, OUT VAR result)
            RETURN result
        ENDIF
        RETURN SUPER:Info(nOrdinal, oNewValue)

    OVERRIDE METHOD PutValueFile(nFldPos AS INT, fileName AS STRING) AS LOGIC
        RETURN SELF:PutFlexFile(SELF:_flexMemo, nFldPos, fileName)
END CLASS

END NAMESPACE
