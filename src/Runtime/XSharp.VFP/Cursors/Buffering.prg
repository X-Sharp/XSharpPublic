//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
//
USING System.Collections.Generic
USING XSharp.RDD
USING XSharp.Internal

INTERNAL FUNCTION _BufferArgumentError() AS Error
    RETURN DbTransactionManager.CreateError(11u, "Function argument value, type, or count is invalid.")

INTERNAL FUNCTION _BufferFlag(value AS USUAL) AS LOGIC
    IF IsNil(value)
        RETURN FALSE
    ENDIF
    IF !IsLogic(value)
        THROW _BufferArgumentError()
    ENDIF
    RETURN (LOGIC)value

INTERNAL FUNCTION _BufferArea(value AS USUAL, propertyAccess := FALSE AS LOGIC, seeking := FALSE AS LOGIC) AS DWORD
    IF !IsNil(value) .AND. !IsString(value) .AND. (!IsNumeric(value) .OR. value < 1 .OR. value >= 32768)
        THROW DbTransactionManager.CreateError(17u, "Table number is invalid.")
    ENDIF
    VAR area := _AreaFromParam(value)
    IF area == 0 .OR. RuntimeState.Workareas:GetRDD(area) == NULL
        IF seeking .AND. !IsString(value)
            THROW _NoSeekOrderError()
        ENDIF
        IF propertyAccess
            THROW DbTransactionManager.CreateError(52u, "No table is open in the current work area.")
        ENDIF
        THROW DbTransactionManager.CreateError(13u, "Alias is not found.")
    ENDIF
    RETURN area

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
    IF IsNil(field)
        THROW DbTransactionManager.CreateError(1229u, "Too few arguments.")
    ENDIF
    IF !IsString(field)
        THROW _BufferArgumentError()
    ENDIF
    IF String.IsNullOrWhiteSpace((STRING)field)
        THROW DbTransactionManager.CreateError(152u, "Missing expression.")
    ENDIF
    VAR number := _BufferArea(area)
    VAR buffer := RuntimeState.Workareas:GetRDD(number) ASTYPE IVfpBuffering
    VAR validation := buffer ASTYPE IVfpBufferAccess
    IF buffer == NULL .OR. (buffer:BufferMode == 1 .AND. (validation == NULL .OR. !validation:HasValidationRules))
        _RequireBuffer(number)
    ENDIF
    VAR position := RuntimeState.Workareas:GetRDD(number):FieldIndex((STRING)field)
    IF validation != NULL .AND. (position == 0 .OR. buffer:BufferMode == 1)
        TRY
            RETURN USUAL{validation:EvaluateBuffer((STRING)field, original)}
        CATCH ex AS Error WHEN ex:SubCode == 1022u
            THROW DbTransactionManager.CreateError(12u, ex:Description)
        END TRY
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
    IF IsNil(nRecordNumber)
        THROW DbTransactionManager.CreateError(1229u, "Too few arguments.")
    ENDIF
    IF !IsNumeric(nRecordNumber)
        THROW _BufferArgumentError()
    ENDIF
    VAR noFire := _BufferFlag(lNoFire)
    VAR buffer := _RequireBuffer(_BufferArea(uArea), TRUE)
    IF buffer IS IVfpBufferAccess VAR validation
        RETURN validation:NextModified((INT)nRecordNumber, noFire)
    ENDIF
    RETURN buffer:NextModified((INT)nRecordNumber)

[FoxProFunction("TABLEREVERT", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION TableRevert(lAllRows, uArea) AS LONG CLIPPER
    VAR number := _BufferArea(uArea)
    VAR buffer := _RequireBuffer(number)
    IF buffer:BufferMode >= 4 .AND. TxnLevel() > 0 .AND. IsTransactable(number)
        THROW DbTransactionManager.CreateError(1593u, "Command cannot be issued within a transaction.")
    ENDIF
    RETURN buffer:RevertRows(_BufferFlag(lAllRows))

[NeedsAccessToLocals(TRUE)];
[FoxProFunction("TABLEUPDATE", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION TableUpdate(nRows, lForce, uArea, cErrorArray) AS LOGIC CLIPPER
    LOCAL rows := 0 AS INT
    IF IsLogic(nRows)
        rows := IIF((LOGIC)nRows, 1, 0)
    ELSEIF !IsNil(nRows)
        IF !IsNumeric(nRows) .OR. nRows < 0 .OR. nRows > 2
            THROW _BufferArgumentError()
        ENDIF
        rows := (INT)Math.Truncate((REAL8)nRows)
    ENDIF
    VAR force := _BufferFlag(lForce)
    VAR number := _BufferArea(uArea)
    VAR buffer := _RequireBuffer(number)
    LOCAL target := NULL AS __FoxArray
    IF cErrorArray IS __FoxArray VAR direct
        target := direct
    ELSEIF !IsNil(cErrorArray)
        IF !IsString(cErrorArray)
            THROW _BufferArgumentError()
        ENDIF
        IF String.IsNullOrWhiteSpace((STRING)cErrorArray) .OR. !XSharp.MemVar.TryGet((STRING)cErrorArray, OUT VAR current) .OR. !(current IS __FoxArray VAR existing)
            THROW DbTransactionManager.CreateError(232u, "Array is not defined.")
        ENDIF
        target := existing
    ENDIF
    VAR failures := IIF(target != NULL .AND. rows == 2, List<INT>{}, NULL)
    VAR previous := RuntimeState.CurrentWorkarea
    TRY
        RuntimeState.CurrentWorkarea := number
        RuntimeState.LastRddError := NULL
        VAR ok := buffer:SubmitRows(rows, force, failures)
        IF target != NULL
            IF failures == NULL .OR. failures:Count == 0
                target:ReDim(1, 1)
                target[1] := -1
            ELSE
                target:ReDim((DWORD)failures:Count)
                FOR VAR i := 1 TO failures:Count
                    target[i] := failures[i - 1]
                NEXT
            ENDIF
        ENDIF
        RETURN ok
    FINALLY
        RuntimeState.CurrentWorkarea := previous
    END TRY

[FoxArrayInputParameter(1)];
[FoxProFunction("AERROR", FoxFunctionCategory.EnvironmentAndSystem, FoxEngine.LanguageCore, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION AError(arrayName) AS USUAL CLIPPER
    VAR failure := RuntimeState.LastRddError ASTYPE Error
    IF failure == NULL .OR. failure:Data:Contains("TABLEUPDATE.Area")
        failure := XSharp.Data.Query.SqlWorkarea.LastBufferError
    ENDIF
    IF !(arrayName IS __FoxArray VAR target) .OR. failure == NULL
        RETURN 0
    ENDIF
    target:ReDim(7)
    target[1] := failure:SubCode
    target[2] := failure:Message
    FOR VAR i := 3 TO 7
        target[i] := DBNull.Value
    NEXT
    IF failure:Data["DBFVFP.ReadOnlyField"] IS STRING VAR field
        target[2] := failure:Description
        target[3] := field
    ELSEIF failure:Data["TABLEUPDATE.Area"] IS DWORD VAR area
        target[4] := area
        IF failure:SubCode == 109u
            target[2] := failure:Description
        ELSEIF failure:SubCode == 1585u
            VAR name := (STRING)failure:Data["TABLEUPDATE.Alias"]
            target[2] := "Update conflict in cursor '" + name + "'."
            target[3] := name
        ELSEIF failure:Data["DBFVFP.CandidateTag"] IS STRING VAR tag
            target[2] := failure:Description
            target[3] := tag
        ELSEIF failure:SubCode == 1582u .OR. failure:SubCode == 1583u
            target[2] := failure:Description
            target[3] := failure:Description
        ENDIF
    ENDIF
    RETURN 1
