//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING XSharp.RDD.Support
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.Internal
/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/eof/*" />
[FoxProFunction("EOF", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Eof() AS LOGIC
    RETURN XSharp.RT.Functions.Eof()

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/recno/*" />
[FoxProFunction("RECNO", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION RecNo() AS INT
    RETURN VfpRecordNumber(RuntimeState.Workareas:CurrentWorkarea)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/recno/*" />
FUNCTION RecNo(uArea IN USUAL) AS INT
    IF !IsNil(uArea) .AND. !IsString(uArea) .AND. (!IsNumeric(uArea) .OR. uArea < 0 .OR. uArea >= 32768)
        THROW DbTransactionManager.CreateError(17u, "Table number is invalid.")
    ENDIF
    VAR number := _ResolveTransactionArea(uArea, __FUNCTION__)
    RETURN VfpRecordNumber(RuntimeState.Workareas:GetRDD(number))

STATIC FUNCTION VfpRecordNumber(rdd AS IRdd) AS INT
    IF rdd IS IVfpBuffering VAR buffer
        RETURN buffer:BufferRecord
    ENDIF
    RETURN IIF(rdd == NULL, 0, (INT)rdd:RecNo)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/reccount/*" />
[FoxProFunction("RECCOUNT", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION RecCount() AS DWORD
    RETURN XSharp.RT.Functions.RecCount()

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/found/*" />
[FoxProFunction("FOUND", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Found() AS LOGIC
    RETURN XSharp.RT.Functions.Found()

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/bof/*" />
[FoxProFunction("BOF", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Bof() AS LOGIC
    RETURN XSharp.RT.Functions.Bof()

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/used/*" />
[FoxProFunction("USED", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Used() AS LOGIC
    RETURN XSharp.RT.Functions.Used()

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/select/*" />
[FoxProFunction("SELECT", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Select(uWorkArea AS USUAL) AS USUAL
    RETURN XSharp.RT.Functions.Select(uWorkArea)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/alias/*" />
[FoxProFunction("ALIAS", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Alias(uWorkArea AS USUAL) AS STRING
    RETURN XSharp.RT.Functions.Alias(uWorkArea)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/fcount/*" />
[FoxProFunction("FCOUNT", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION FCount(uWorkArea AS USUAL) AS DWORD
    RETURN XSharp.RT.Functions.FCount(uWorkArea)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/header/*" />
[FoxProFunction("HEADER", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Header() AS INT
    RETURN XSharp.RT.Functions.Header()

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/recsize/*" />
[FoxProFunction("RECSIZE", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION RecSize(uArea AS USUAL) AS INT
    RETURN XSharp.RT.Functions.RecSize()

// ---------------------------------------------------------------- //
// TODO(irwin): functions pending to implement
// ---------------------------------------------------------------- //
/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/afields/*" />
[FoxArrayInputParameter(1)];
[FoxProFunction("AFIELDS", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION AFields(ArrayName AS USUAL, eWorkArea := NIL AS USUAL) AS INT
    LOCAL nArea AS DWORD
    LOCAL aFoxArray AS __FoxArray
    IF ArrayName IS __FoxArray var aFox
        aFoxArray := aFox
    ELSE
        var cMessage := __VfpStr(VFPErrors.VFP_VARIABLE_NOT_ARRAY, nameof(ArrayName))
        THROW ArgumentException{cMessage}
    ENDIF
    IF IsNil(eWorkArea)
        nArea := XSharp.RuntimeState.CurrentWorkarea
    ELSE
        nArea := (DWORD) XSharp.RT.Functions.Select(eWorkArea)
    ENDIF

    IF nArea == 0 || !XSharp.RT.Functions.Used(nArea)
        RETURN 0
    ENDIF

    VAR rdd := RuntimeState.Workareas:GetRDD(nArea)
    VAR count := rdd:FieldCount
    IF count == 0
        RETURN 0
    ENDIF

    // Read the requested work area directly. DBSTRUCT encodes flags in the type string.
    aFoxArray:ReDim((DWORD)count, 18)
    FOR LOCAL i := 1 AS INT TO count
        VAR field := rdd:GetField(i)
        aFoxArray[i, 1] := rdd:FieldName(i)
        // VFP has dedicated columns for NULL, NOCPTRANS and AUTOINC.
        VAR extended := field:IsUnicode .OR. field:IsCompressed .OR. field:IsEncrypted
        aFoxArray[i, 2] := IIF(extended, field:FieldTypeFlags, field:FieldTypeStr)
        aFoxArray[i, 3] := field:Length
        aFoxArray[i, 4] := field:Decimals
        aFoxArray[i, 5] := field:IsNullable
        aFoxArray[i, 6] := field:IsBinary .AND. (field:FieldType == DbFieldType.Character .OR. ;
            field:FieldType == DbFieldType.VarChar .OR. field:FieldType == DbFieldType.Memo)
        aFoxArray[i, 7] := field:RuleExpression
        aFoxArray[i, 8] := field:RuleText
        aFoxArray[i, 9] := field:DefaultValue
        FOR LOCAL j := 10 AS INT TO 16
            aFoxArray[i, j] := ""
        NEXT
        aFoxArray[i, 17] := IIF(field:IsAutoIncrement, (INT)rdd:FieldInfo(i, DBS_COUNTER, NULL), 0)
        aFoxArray[i, 18] := IIF(field:IsAutoIncrement, (INT)rdd:FieldInfo(i, DBS_STEP, NULL), 0)
    NEXT
    RETURN count

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/dbf/*" />
[FoxProFunction("DBF", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION DBF(uArea IN USUAL) AS STRING
    RETURN XSharp.RT.Functions.DBF(uArea)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/deleted/*" />
[FoxProFunction("DELETED", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Deleted(uArea IN USUAL) AS LOGIC
    RETURN XSharp.RT.Functions.Deleted(uArea)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/flock/*" />
[FoxProFunction("FLOCK", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Flock(uArea IN USUAL) AS LOGIC
    RETURN XSharp.RT.Functions.Flock(uArea)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/rlock/*" />
[FoxProFunction("RLOCK", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION RLock(uArg1, uArg2) AS LOGIC CLIPPER
    // 0 parameters => block current record in current workarea
    IF PCount() == 0
        RETURN XSharp.RT.Functions.RLock()
    ENDIF

    // 1 parameter => could be either work area (number) or alias (string)
    IF PCount() == 1
        RETURN XSharp.RT.Functions.RLock(uArg1)
    ENDIF

    // 2 parameters => RLock(recordNumber, workArea | tableAlias)
    IF IsString(uArg1)
        VAR previous := DbGetSelect()
        TRY
            DbSelectArea(uArg2)
            VAR rdd := RuntimeState.Workareas:CurrentWorkarea
            IF rdd IS IVfpHeaderLock VAR header
                RETURN LockVfpRecords(rdd, header, (STRING)uArg1)
            ENDIF
            RETURN XSharp.RT.Functions.RLock((STRING)uArg1, uArg2)
        FINALLY
            DbSetSelect(previous)
        END TRY
    ENDIF

    RETURN FALSE

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/lupdate/*" />
[FoxProFunction("LUPDATE", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION LUpdate(uArea IN USUAL) AS DATE
    RETURN XSharp.RT.Functions.LUpdate(uArea)

STATIC FUNCTION LockVfpRecords(rdd AS IRdd, header AS IVfpHeaderLock, records AS STRING) AS LOGIC
    VAR acquired := System.Collections.Generic.List<DWORD>{}
    VAR buffer := rdd ASTYPE IVfpBufferedDml
    LOCAL held := NULL AS System.Collections.Generic.List<DWORD>
    VAR lockedHeader := FALSE
    VAR success := FALSE
    TRY
        FOREACH VAR item IN records:Split(c',')
            IF !Int32.TryParse(item, OUT VAR number) .OR. number < 0
                RETURN FALSE
            ENDIF
            IF number == 0
                IF !header:HasExplicitHeaderLock .AND. (buffer == NULL .OR. !buffer:HasSiblingLock(0, FALSE))
                    IF !header:SetExplicitHeaderLock(TRUE)
                        RETURN FALSE
                    ENDIF
                    lockedHeader := TRUE
                ENDIF
            ELSE
                IF (LOGIC)rdd:RecInfo(DBRI_LOCKED, number, NULL) .OR. ;
                        (buffer != NULL .AND. buffer:HasSiblingLock((DWORD)number, FALSE))
                    IF buffer != NULL
                        held ??= System.Collections.Generic.List<DWORD>{}
                        held:Add((DWORD)number)
                    ENDIF
                    LOOP
                ENDIF
                VAR info := DbLockInfo{}
                info:Method := DbLockInfo.LockMethod.Multiple
                info:RecId := number
                IF !rdd:Lock(REF info)
                    RETURN FALSE
                ENDIF
                acquired:Add((DWORD)number)
            ENDIF
        NEXT
        // Promote existing edit locks only after every requested lock succeeded.
        IF held != NULL
            FOREACH VAR number IN held
                buffer:PromoteLock(number)
            NEXT
        ENDIF
        success := TRUE
        RETURN TRUE
    FINALLY
        IF !success
            FOREACH VAR number IN acquired
                IF buffer != NULL .AND. buffer:HasSiblingLock(number, FALSE)
                    buffer:UnlockShared(number)
                ELSE
                    rdd:UnLock(number)
                ENDIF
            NEXT
            IF lockedHeader
                header:SetExplicitHeaderLock(FALSE)
            ENDIF
        ENDIF
    END TRY

/// <exclude />
FUNCTION __VfpUnlockRecord(record AS INT, area := NIL AS USUAL) AS LOGIC
    VAR previous := DbGetSelect()
    TRY
        IF !IsNil(area)
            DbSelectArea(area)
        ENDIF
        IF record == 0 .AND. RuntimeState.Workareas:CurrentWorkarea IS IVfpHeaderLock VAR header
            RETURN IIF(IsFlocked(), XSharp.RT.Functions.DbUnLock(), header:SetExplicitHeaderLock(FALSE))
        ENDIF
        RETURN XSharp.RT.Functions.DbUnLock(record)
    FINALLY
        DbSetSelect(previous)
    END TRY
