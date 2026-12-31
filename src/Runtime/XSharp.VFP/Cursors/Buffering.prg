//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
//
USING System.Collections.Generic
USING XSharp.RDD
USING XSharp.Internal

INTERNAL FUNCTION _RequireBuffer(area AS DWORD, tableOnly := FALSE AS LOGIC) AS IVfpBuffering
    VAR buffer := RuntimeState.Workareas:GetRDD(area) ASTYPE IVfpBuffering
    IF tableOnly .AND. (buffer == NULL .OR. buffer:BufferMode < 4)
        THROW DbTransactionManager.CreateError(1596u, "Table buffering is not enabled.")
    ENDIF
    IF buffer == NULL .OR. buffer:BufferMode == 1
        THROW DbTransactionManager.CreateError(1586u, "Function requires row or table buffering mode.")
    ENDIF
    RETURN buffer

INTERNAL FUNCTION _BufferValue(field AS USUAL, area AS USUAL, original AS LOGIC) AS USUAL
    VAR number := _ResolveTransactionArea(area, __FUNCTION__)
    VAR buffer := RuntimeState.Workareas:GetRDD(number) ASTYPE IVfpBuffering
    VAR validation := buffer ASTYPE IVfpBufferAccess
    IF buffer == NULL .OR. (buffer:BufferMode == 1 .AND. (validation == NULL .OR. !validation:HasValidationRules))
        _RequireBuffer(number)
    ENDIF
    VAR position := RuntimeState.Workareas:GetRDD(number):FieldIndex((STRING)field)
    IF validation != NULL .AND. (position == 0 .OR. buffer:BufferMode == 1)
        RETURN USUAL{validation:EvaluateBuffer((STRING)field, original)}
    ENDIF
    IF position == 0
        THROW DbTransactionManager.CreateError(12u, "Field not found.")
    ENDIF
    RETURN USUAL{buffer:BufferValue(position, original)}

[FoxProFunction("OLDVAL", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION OldVal(cExpression, uArea) AS USUAL CLIPPER
    RETURN _BufferValue(cExpression, uArea, TRUE)

[FoxProFunction("CURVAL", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION CurVal(cExpression, uArea) AS USUAL CLIPPER
    RETURN _BufferValue(cExpression, uArea, FALSE)

[FoxProFunction("GETNEXTMODIFIED", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION GetNextModified(nRecordNumber, uArea, lNoFire) AS USUAL CLIPPER
    VAR buffer := _RequireBuffer(_ResolveTransactionArea(uArea, __FUNCTION__), TRUE)
    IF buffer IS IVfpBufferAccess VAR validation
        RETURN validation:NextModified((INT)nRecordNumber, !IsNil(lNoFire) .AND. (LOGIC)lNoFire)
    ENDIF
    RETURN buffer:NextModified((INT)nRecordNumber)

[FoxProFunction("TABLEREVERT", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION TableRevert(lAllRows, uArea) AS LONG CLIPPER
    VAR number := _ResolveTransactionArea(uArea, __FUNCTION__)
    VAR buffer := _RequireBuffer(number)
    IF buffer:BufferMode >= 4 .AND. TxnLevel() > 0 .AND. IsTransactable(number)
        THROW DbTransactionManager.CreateError(1593u, "Command cannot be issued within a transaction.")
    ENDIF
    RETURN buffer:RevertRows(!IsNil(lAllRows) .AND. (LOGIC)lAllRows)

[NeedsAccessToLocals(TRUE)];
[FoxProFunction("TABLEUPDATE", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION TableUpdate(nRows, lForce, uArea, cErrorArray) AS LOGIC CLIPPER
    VAR number := _ResolveTransactionArea(uArea, __FUNCTION__)
    VAR buffer := _RequireBuffer(number)
    LOCAL rows := 0 AS INT
    IF !IsNil(nRows)
        rows := IIF(IsLogic(nRows), IIF((LOGIC)nRows, 1, 0), (INT)nRows)
    ENDIF
    IF rows < 0 .OR. rows > 2
        THROW Error.ArgumentError(__FUNCTION__, nameof(nRows), 1, {nRows})
    ENDIF
    VAR failures := IIF(IsString(cErrorArray) .AND. !String.IsNullOrWhiteSpace((STRING)cErrorArray), List<INT>{}, NULL)
    VAR previous := RuntimeState.CurrentWorkarea
    TRY
        RuntimeState.CurrentWorkarea := number
        RuntimeState.LastRddError := NULL
        VAR ok := buffer:SubmitRows(rows, !IsNil(lForce) .AND. (LOGIC)lForce, failures)
        IF !ok .AND. RuntimeState.LastRddError IS Error VAR failure
            failure:Data["TABLEUPDATE.Area"] := number
            failure:Data["TABLEUPDATE.Alias"] := RuntimeState.Workareas:GetRDD(number):Alias:ToUpperInvariant()
        ENDIF
        IF failures != NULL
            IF rows != 2 .OR. failures:Count == 0
                failures:Clear()
                failures:Add(-1)
            ENDIF
            VAR name := (STRING)cErrorArray
            VAR count := (DWORD)failures:Count
            LOCAL target AS __FoxArray
            IF XSharp.MemVar.TryGet(name, OUT VAR current) .AND. current IS __FoxArray VAR existing
                target := existing
                target:ReDim(count)
            ELSE
                target := __FoxArray{count}
                XSharp.MemVar.Put(name, target)
            ENDIF
            FOR VAR i := 1 TO failures:Count
                target[i] := failures[i - 1]
            NEXT
        ENDIF
        RETURN ok
    FINALLY
        RuntimeState.CurrentWorkarea := previous
    END TRY

[FoxArrayInputParameter(1)];
[FoxProFunction("AERROR", FoxFunctionCategory.EnvironmentAndSystem, FoxEngine.LanguageCore, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION AError(arrayName) AS USUAL CLIPPER
    IF !(arrayName IS __FoxArray VAR target) .OR. !(RuntimeState.LastRddError IS Error VAR failure)
        RETURN 0
    ENDIF
    target:ReDim(7)
    target[1] := failure:SubCode
    target[2] := failure:Message
    FOR VAR i := 3 TO 7
        target[i] := DBNull.Value
    NEXT
    IF failure:Data["TABLEUPDATE.Area"] IS DWORD VAR area
        target[4] := area
        IF failure:SubCode == 1585u
            VAR name := (STRING)failure:Data["TABLEUPDATE.Alias"]
            target[2] := "Update conflict in cursor '" + name + "'."
            target[3] := name
        ELSEIF failure:SubCode == 1582u .OR. failure:SubCode == 1583u
            target[2] := failure:Description
            target[3] := failure:Description
        ENDIF
    ENDIF
    RETURN 1
