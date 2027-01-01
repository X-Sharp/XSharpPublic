//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO
USING System.Text
USING System.Collections.Generic
USING XSharp.RT
USING XSharp.Internal

///  <exclude/>
FUNCTION _cmdDirMake(cDir as STRING) AS VOID
    System.IO.Directory.CreateDirectory(cDir)

///  <exclude/>
FUNCTION _cmdDirChange(cDir as STRING) AS VOID
    System.IO.Directory.SetCurrentDirectory(cDir)

///  <exclude/>
FUNCTION _cmdDirRemove(cDir as STRING) AS VOID
    System.IO.Directory.Delete(cDir,false)

[NeedsAccessToLocals(FALSE)];
FUNCTION __VfpDir(cCommand AS STRING) AS VOID
    LOCAL cSkeleton AS STRING
    LOCAL cToFile AS STRING
    LOCAL lToPrinter AS LOGIC
    LOCAL nPos AS INT
    // Todo: Implement TO PRINTER clause
    cCommand := cCommand:Trim()
    cSkeleton := cCommand
    cToFile := ""
    lToPrinter := .F.

    nPos := cCommand:IndexOf(" TO FILE ", StringComparison.OrdinalIgnoreCase)
    IF nPos >= 0
        cSkeleton := cCommand:Substring(0, nPos):Trim()
        cToFile := cCommand:Substring(nPos + 9):Trim()
    ELSE
        nPos := cCommand:IndexOf(" TO PRINTER", StringComparison.OrdinalIgnoreCase)
        IF nPos >= 0
            cSkeleton := cCommand:Substring(0, nPos):Trim()
            lToPrinter := .T.
        ENDIF
    ENDIF

    IF cSkeleton:StartsWith("(") .AND. cSkeleton:EndsWith(")")
        TRY
            cSkeleton := (STRING) Evaluate(cSkeleton:Substring(1, cSkeleton:Length - 2))
        CATCH
            NOP
        END TRY
    ENDIF

    IF !String.IsNullOrEmpty(cToFile)
        IF cToFile:StartsWith("(") .AND. cToFile:EndsWith(")")
            TRY
                cToFile := (STRING) Evaluate(cToFile:Substring(1, cToFile:Length - 2))
            CATCH
                cToFile := cToFile:Replace(c'"':ToString(), ""):Replace(c'''':ToString(), "")
            END TRY
        ELSE
            cToFile := cToFile:Replace(c'"':ToString(), ""):Replace(c'''':ToString(), "")
        ENDIF
    ENDIF

    IF cSkeleton:StartsWith("LIKE ", StringComparison.OrdinalIgnoreCase)
        cSkeleton := cSkeleton:Substring(5):Trim()
    ELSEIF cSkeleton:StartsWith("ON ", StringComparison.OrdinalIgnoreCase)
        LOCAL cDrive := cSkeleton:Substring(3):Trim() AS STRING
        IF cDrive:Length == 1 ; cSkeleton := cDrive + ":\*.dbf" ; ENDIF
    ENDIF

    LOCAL cPath := "" AS STRING
    LOCAL cPattern := "" AS STRING

    IF String.IsNullOrEmpty(cSkeleton) .OR. cSkeleton == "*"
        cPath := Directory.GetCurrentDirectory()
        cPattern := "*.dbf"
    ELSE
        IF Directory.Exists(cSkeleton)
            cPath := cSkeleton
            cPattern := "*.dbf"
        ELSE
            TRY
                cPath := Path.GetDirectoryName(cSkeleton)
                cPattern := Path.GetFileName(cSkeleton)
            CATCH
                cPath := ""
                cPattern := cSkeleton
            END TRY
            IF String.IsNullOrEmpty(cPath) ; cPath := Directory.GetCurrentDirectory() ; ENDIF
            IF String.IsNullOrEmpty(cPattern) ; cPattern := "*.dbf" ; ENDIF
        ENDIF
    ENDIF

    LOCAL aFiles AS STRING[]
    TRY
        aFiles := Directory.GetFiles(cPath, cPattern)
    CATCH
        aFiles := STRING[]{0}
    END TRY

    LOCAL sb := StringBuilder{} AS StringBuilder

    IF aFiles:Length == 0
        sb:AppendLine("No matching files found.")
    ELSE
        IF cPattern:EndsWith(".dbf", StringComparison.OrdinalIgnoreCase)
            sb:AppendLine(String.Format("{0,-32} {1,10} {2,20} {3,15}", "Database Table/DBF files", "# Records", "Last Update", "Size"))
            LOCAL nTotalBytes := 0 AS INT64
            FOREACH cFile AS STRING IN aFiles
                LOCAL oInfo := FileInfo{cFile} AS FileInfo
                LOCAL nRecs := 0 AS INT
                LOCAL cDate := "" AS STRING
                TRY
                    USING VAR fs := FileStream{cFile, FileMode.Open, FileAccess.Read, FileShare.ReadWrite}
                    USING VAR br := BinaryReader{fs}
                    br:ReadByte()
                    LOCAL y := br:ReadByte() AS BYTE, m := br:ReadByte() AS BYTE, d := br:ReadByte() AS BYTE
                    nRecs := br:ReadInt32()
                    cDate := String.Format("{0:D2}/{1:D2}/{2:D2}", m, d, y % 100)
                CATCH
                    cDate := oInfo:LastWriteTime:ToString("MM/dd/yy")
                END TRY

                IF oInfo:Name:Length > 25
                    sb:AppendLine(oInfo:Name:ToUpper())
                    sb:AppendLine(String.Format("{0,43} {1,20} {2,15}", nRecs, cDate, oInfo:Length))
                ELSE
                    sb:AppendLine(String.Format("{0,-32} {1,10} {2,20} {3,15}", oInfo:Name:ToUpper(), nRecs, cDate, oInfo:Length))
                ENDIF
                nTotalBytes += oInfo:Length
            NEXT
            sb:AppendLine("")
            sb:AppendLine(String.Format("{0} bytes in {1} files.", nTotalBytes, aFiles:Length))
        ELSE
            sb:AppendLine("Directory of " + cPath + "\" + cPattern)
            sb:AppendLine("")
            LOCAL nCol := 0 AS INT
            FOREACH cFile AS STRING IN aFiles
                sb:Append(String.Format("{0,-16}", Path.GetFileName(cFile):ToUpper()))
                nCol++
                IF nCol >= 4 ; sb:AppendLine() ; nCol := 0 ; ENDIF
            NEXT
            IF nCol > 0 ; sb:AppendLine() ; ENDIF
            sb:AppendLine("")
            sb:AppendLine(String.Format("{0,10} files found.", aFiles:Length))
        ENDIF
    ENDIF

    LOCAL cRes := sb:ToString() AS STRING
    IF !String.IsNullOrEmpty(cToFile)
        File.WriteAllText(cToFile, cRes)
    ELSE
        QOut(cRes)
    ENDIF
    IF lToPrinter
        //Todo Implement printing
        NOP
    ENDIF
RETURN

FUNCTION __VfpWait(uMsg AS USUAL, lWindow AS LOGIC, uRow AS USUAL, uCol AS USUAL, ;
    lNoWait AS LOGIC, lNoClear AS LOGIC, uTimeout AS USUAL) AS STRING

    LOCAL cMsg AS STRING

    IF !Environment.UserInteractive
        RETURN ""
    ENDIF

    IF IsNil(uMsg)
        cMsg := IIF(lWindow, "", "Press any key to continue...")
    ELSE
        cMsg := AsString(uMsg)
    ENDIF

    IF Win32.GetConsoleWindow() != IntPtr.Zero
        IF !String.IsNullOrEmpty(cMsg)
            Console.WriteLine()
            Console.Write(cMsg)
        ENDIF
        IF lNoWait
            RETURN ""
        ENDIF
        RETURN __VfpWaitForKey(uTimeout)
    ENDIF

    IF lNoWait
        RETURN ""
    ENDIF
    LOCAL nMsTimeout AS LONG
    nMsTimeout := IIF(IsNil(uTimeout), 0, (LONG)((REAL8) uTimeout * 1000))
    VfpUIService.Provider:ShowMessageBox(cMsg, 0, "Wait", nMsTimeout)
    RETURN ""

FUNCTION __VfpWaitForKey(uTimeout AS USUAL) AS STRING
    LOCAL info AS ConsoleKeyInfo

    TRY
        IF IsNil(uTimeout)
            info := Console.ReadKey(TRUE)
            Console.WriteLine()
            RETURN info:KeyChar:ToString()
        ENDIF

        VAR nEndTicks := Environment.TickCount + (INT)((REAL8) uTimeout * 1000)
        DO WHILE Environment.TickCount < nEndTicks
            IF Console.KeyAvailable
                info := Console.ReadKey(TRUE)
                Console.WriteLine()
                RETURN info:KeyChar:ToString()
            ENDIF
            System.Threading.Thread.Sleep(50)
        ENDDO
        RETURN ""
    CATCH AS System.InvalidOperationException
        RETURN ""
    END TRY

function __VfpWaitClear() as void
    return

/// <exclude/>
FUNCTION __VfpCount(cbFor, cbWhile, nNext, nRecord, lRest, lNoOpt) AS LONG CLIPPER
    DbEval({||TRUE}, cbFor, cbWhile, nNext, nRecord, lRest, lNoOpt)
    _TALLY := RuntimeState.Tally
    RETURN _TALLY

/// <exclude/>
INTERNAL STATIC CLASS VfpCalculateState
    [ThreadStatic];
    STATIC INTERNAL Results AS ARRAY
    [ThreadStatic];
    STATIC INTERNAL NextResult AS LONG
END CLASS

/// <exclude/>
// CALCULATE: aItems holds {cName, cbExpression [, nRate, nInitial]} per aggregate (see FoxProCmd.xh).
// Like VFP: NULL values are ignored (CNT() counts the records), STD() and VAR() are the population values,
// SUM(), MAX() and MIN() of an empty scope give the blank value of the expression's type, MAX() and MIN()
// give .NULL. when all values are NULL, and _TALLY is the number of records in the scope.
// With TO ARRAY, uTarget is the array: it is enlarged when needed, and returned.
FUNCTION __VfpCalculate(uTarget, aItems, cbFor, cbWhile, nNext, nRecord, lRest, lNoOpt, uArea) AS USUAL CLIPPER
    LOCAL aList   := aItems AS ARRAY
    LOCAL nItems  := (LONG) ALen(aList) AS LONG
    LOCAL aNames  := STRING[]{nItems} AS STRING[]
    LOCAL aBlocks := CODEBLOCK[]{nItems} AS CODEBLOCK[]
    LOCAL aValues := USUAL[]{nItems} AS USUAL[]
    LOCAL aHas    := LOGIC[]{nItems} AS LOGIC[]
    LOCAL aCount  := LONG[]{nItems} AS LONG[]
    LOCAL aMean   := REAL8[]{nItems} AS REAL8[]
    LOCAL aM2     := REAL8[]{nItems} AS REAL8[]
    LOCAL aRate   := REAL8[]{nItems} AS REAL8[]
    LOCAL nRecords := 0 AS LONG
    LOCAL nOldArea := 0 AS DWORD
    LOCAL lArea   := FALSE AS LOGIC
    FOR VAR i := 1 TO nItems
        LOCAL aItem := aList[i] AS ARRAY
        aNames[i] := Upper(aItem[1])
        IF IsCodeBlock(aItem[2])
            aBlocks[i] := aItem[2]
        ENDIF
        IF aNames[i] == "NPV"
            aRate[i] := aItem[3]
            aMean[i] := IIF(IsNumeric(aItem[4]), (REAL8) aItem[4], 0.0)   // NPV: initial value, not discounted
        ENDIF
    NEXT
    IF ! IsNil(uArea) .AND. ! (IsString(uArea) .AND. String.IsNullOrWhiteSpace(uArea))
        nOldArea := VoDbGetSelect()
        lArea    := TRUE
        IF IsString(uArea) .AND. Int32.TryParse((STRING) uArea, OUT VAR nArea)
            uArea := nArea
        ENDIF
        DbSelectArea(uArea)
    ENDIF
    TRY
        LOCAL cbAction AS CODEBLOCK
        cbAction := {||
            nRecords += 1
            FOR VAR i := 1 TO nItems
                IF aBlocks[i] == NULL
                    LOOP
                ENDIF
                LOCAL uValue := Eval(aBlocks[i]) AS USUAL
                IF IsNull(uValue)
                    LOOP
                ENDIF
                SWITCH aNames[i]
                CASE "SUM"
                CASE "AVG"
                    aValues[i] := IIF(aHas[i], aValues[i] + uValue, uValue)
                    aCount[i]  += 1
                CASE "MAX"
                    IF ! aHas[i] .OR. uValue > aValues[i]
                        aValues[i] := uValue
                    ENDIF
                CASE "MIN"
                    IF ! aHas[i] .OR. uValue < aValues[i]
                        aValues[i] := uValue
                    ENDIF
                CASE "STD"
                CASE "VAR"
                    // Welford's algorithm
                    LOCAL nValue := (REAL8) uValue AS REAL8
                    aCount[i] += 1
                    LOCAL nDelta := nValue - aMean[i] AS REAL8
                    aMean[i] += nDelta / aCount[i]
                    aM2[i]   += nDelta * (nValue - aMean[i])
                CASE "NPV"
                    aCount[i] += 1
                    aMean[i]  += (REAL8) uValue / Math.Pow(1.0 + aRate[i], aCount[i])
                END SWITCH
                aHas[i] := TRUE
            NEXT
            RETURN TRUE                 // DbEval() stops when the action returns FALSE
            }
        DbEval(cbAction, cbFor, cbWhile, nNext, nRecord, lRest, lNoOpt)
        LOCAL aResult := ArrayNew((DWORD) nItems) AS ARRAY
        FOR VAR i := 1 TO nItems
            LOCAL uResult AS USUAL
            SWITCH aNames[i]
            CASE "CNT"
                uResult := nRecords
            CASE "SUM"
            CASE "MAX"
            CASE "MIN"
                IF aHas[i]
                    uResult := aValues[i]
                ELSEIF nRecords > 0 .AND. aNames[i] != "SUM"
                    uResult := DBNull.Value                 // only NULL values
                ELSE
                    uResult := __VfpCalculateBlank(aBlocks[i])
                ENDIF
            CASE "AVG"
                uResult := IIF(aHas[i], aValues[i] / aCount[i], 0)
            CASE "STD"
                uResult := IIF(aHas[i], Math.Sqrt(aM2[i] / aCount[i]), 0.0)
            CASE "VAR"
                uResult := IIF(aHas[i], aM2[i] / aCount[i], 0.0)
            CASE "NPV"
                uResult := aMean[i]
            OTHERWISE
                uResult := NIL
            END SWITCH
            aResult[i] := uResult
        NEXT
        _TALLY := nRecords
        VfpCalculateState.Results    := aResult
        VfpCalculateState.NextResult := 0
        IF IsArray(uTarget)
            LOCAL aTarget := uTarget AS ARRAY
            IF ALen(aTarget) < (DWORD) nItems
                IF aTarget IS __FoxArray VAR aFox
                    aFox:ReDim((DWORD) nItems)
                ELSE
                    ASize(aTarget, (DWORD) nItems)
                ENDIF
            ENDIF
            FOR VAR i := 1 TO nItems
                aTarget[i] := aResult[i]
            NEXT
            RETURN aTarget
        ENDIF
        RETURN __FoxArray{aResult}
    FINALLY
        IF lArea
            VoDbSetSelect((INT) nOldArea)
        ENDIF
    END TRY

/// <exclude/>
// The blank value of the type of the expression (SUM, MAX and MIN of an empty scope), as VFP returns it
INTERNAL FUNCTION __VfpCalculateBlank(cbExpression AS CODEBLOCK) AS USUAL
    LOCAL uBlank := 0 AS USUAL
    IF cbExpression != NULL
        LOCAL nRecord := RecNo() AS DWORD
        TRY
            IF ! Eof()
                DbGoto(LastRec() + 1)
            ENDIF
            VAR uValue := Eval(cbExpression)
            IF UsualType(uValue) == (DWORD) __UsualType.Currency
                uBlank := (CURRENCY) 0                  // EmptyUsual() gives a Decimal
            ELSEIF ! IsNull(uValue) .AND. ! IsNil(uValue)
                uBlank := EmptyUsual(UsualType(uValue))
            ENDIF
        CATCH
            NOP
        FINALLY
            IF RecNo() != nRecord
                DbGoto(nRecord)
            ENDIF
        END TRY
    ENDIF
    RETURN uBlank

/// <exclude/>
// CALCULATE .. TO <var1>, <var2>: the next result of the last CALCULATE
FUNCTION __VfpCalculateResult() AS USUAL
    LOCAL aResult := VfpCalculateState.Results AS ARRAY
    VfpCalculateState.NextResult += 1
    IF aResult != NULL .AND. VfpCalculateState.NextResult <= (LONG) ALen(aResult)
        RETURN aResult[VfpCalculateState.NextResult]
    ENDIF
    RETURN NIL

/// <exclude/>
FUNCTION __VfpDelete(cbFor, cbWhile, nNext, nRecord, lRest, lNoOpt) AS LONG CLIPPER
    LOCAL nCount := 0 AS LONG
    // _TALLY counts the records actually deleted: a record that was already
    // deleted is visited but not counted, so RuntimeState.Tally (which counts
    // every record matching the scope) cannot be used here
    DbEval({|| nCount += IIF(Deleted(), 0, 1), __DbDelete()}, ;
           cbFor, cbWhile, nNext, nRecord, lRest, lNoOpt)
    _TALLY := nCount
    RETURN nCount

/// <exclude/>
FUNCTION __VfpDeleteRecord() AS LOGIC
    IF Deleted()
        _TALLY := 0
    ELSE
        _TALLY := 1
    ENDIF
    RETURN __DbDelete()

/// <exclude/>
FUNCTION __VfpRecall(cbFor, cbWhile, nNext, nRecord, lRest, lNoOpt) AS LONG CLIPPER
    LOCAL nCount := 0 AS LONG
    LOCAL lOldDeleted AS LOGIC
    // RECALL has to visit the deleted records, which DbEval() skips when
    // SET DELETED is ON. Only the scan is affected: the caller has already
    // positioned the cursor, and VFP does honour SET DELETED for that
    lOldDeleted := SetDeleted(FALSE)
    TRY
        DbEval({|| nCount += IIF(Deleted(), 1, 0), __DbRecall()}, ;
               cbFor, cbWhile, nNext, nRecord, lRest, lNoOpt)
    FINALLY
        SetDeleted(lOldDeleted)
    END TRY
    _TALLY := nCount
    RETURN nCount

/// <exclude/>
FUNCTION __VfpRecallRecord() AS LOGIC
    IF Deleted()
        _TALLY := 1
    ELSE
        _TALLY := 0
    ENDIF
    RETURN __DbRecall()

/// <exclude/>
FUNCTION __VfpAppendBlank() AS LOGIC
    RuntimeState.LastRddError := NULL
    VAR appended := DbAppend()
    IF !appended .AND. RuntimeState.LastRddError IS XSharp.Error VAR error .AND. ;
       (error:Gencode == XSharp.Gencode.EG_DATATYPE .OR. ;
        error:SubCode == 1539u .OR. error:SubCode == 1582u .OR. error:SubCode == 1583u .OR. error:SubCode == 1884u)
        THROW error
    ENDIF
    RETURN appended

/// <exclude/>
// INSERT [BEFORE] BLANK: inserts a blank record after (or before) the current record, as VFP does: the records
// that follow move down one place, with their memos and deleted flag, and the new record becomes current.
// At EOF, or in an empty table, the record is appended. As in VFP 9 the table must be opened exclusively and
// no index may be open.
FUNCTION __VfpInsertBlank(lBefore AS LOGIC) AS LOGIC
    LOCAL oRdd := CoreDb.CWA(__FUNCTION__) AS IRdd
    IF oRdd == NULL
        RETURN FALSE
    ENDIF
    IF oRdd:Shared
        VAR err := Error{Gencode.EG_SHARED, "INSERT", "File must be opened exclusively."}
        err:SubCode := 110
        THROW err
    ENDIF
    IF DbOrderInfo(DBOI_ORDERCOUNT) > 0 .OR. (oRdd IS XSharp.RDD.IVfpBuffering VAR buffer .AND. buffer:BufferMode > 1)
        VAR err := Error{Gencode.EG_UNSUPPORTED, "INSERT", ;
            "INSERT cannot be issued when row or table buffering is enabled or when integrity constraints are in effect."}
        THROW err
    ENDIF
    LOCAL nLast := (LONG) LastRec() AS LONG
    LOCAL nTarget AS LONG
    IF Eof() .OR. nLast == 0
        nTarget := nLast + 1
    ELSEIF lBefore
        nTarget := (LONG) RecNo()
    ELSE
        nTarget := (LONG) RecNo() + 1
    ENDIF
    IF ! __VfpAppendBlank()
        RETURN FALSE
    ENDIF
    IF nTarget <= nLast
        LOCAL nFields := FCount() AS DWORD
        LOCAL aBlank := ArrayNew(nFields) AS ARRAY
        LOCAL aValues := ArrayNew(nFields) AS ARRAY
        LOCAL nField AS DWORD
        // the appended record holds the blank values
        FOR nField := 1 UPTO nFields
            aBlank[nField] := FieldGet(nField)
        NEXT
        // move the records nTarget .. nLast one place down, starting from the end
        LOCAL nRec AS LONG
        FOR nRec := nLast DOWNTO nTarget
            DbGoto(nRec)
            LOCAL lDeleted := Deleted() AS LOGIC
            FOR nField := 1 UPTO nFields
                aValues[nField] := FieldGet(nField)
            NEXT
            DbGoto(nRec + 1)
            FOR nField := 1 UPTO nFields
                FieldPut(nField, aValues[nField])
            NEXT
            IF lDeleted
                DbDelete()
            ELSE
                DbRecall()
            ENDIF
        NEXT
        DbGoto(nTarget)
        FOR nField := 1 UPTO nFields
            FieldPut(nField, aBlank[nField])
        NEXT
        DbRecall()
    ENDIF
    RETURN TRUE

/// <exclude/>
FUNCTION __VfpEditRow(assignments AS System.Action) AS VOID
    VAR rdd := RuntimeState.Workareas:CurrentWorkarea
    VAR buffered := rdd IS XSharp.RDD.IVfpBuffering VAR buffer .AND. buffer:BufferMode > 1
    VAR held := !buffered .AND. rdd IS XSharp.RDD.IVfpBufferedDml VAR fox .AND. fox:HasCurrentLock
    IF rdd IS XSharp.RDD.IDbWriteRules VAR rules .AND. (buffered .OR. rules:HasWriteRules)
        LOCAL ownsLock := !buffered .AND. !held .AND. rdd:Shared .AND. !(LOGIC)rdd:RecInfo(DBRI_LOCKED, NULL, NULL) AS LOGIC
        IF ownsLock
            DbAutoLock()
        ENDIF
        LOCAL ok := FALSE AS LOGIC
        TRY
            ok := IIF(buffered .AND. rdd IS XSharp.RDD.IVfpBufferedDml VAR target, ;
                target:ReplaceRow(assignments), rules:EditRecord(assignments))
            IF !ok
                THROW RuntimeState.LastRddError ?? Error{"Could not update " + rdd:Alias}
            ENDIF
        FINALLY
            IF ownsLock
                IF ok
                    ReleaseFoxRecord(rdd)
                ELSE
                    rdd:UnLock(rdd:RecNo)
                ENDIF
            ENDIF
        END TRY
    ELSEIF held
        assignments()
    ELSE
        DbAutoLock()
        TRY
            assignments()
        FINALLY
            DbAutoUnLock()
        END TRY
    ENDIF
    RETURN

/// <exclude/>
FUNCTION __VfpReplaceRow(assignments AS CODEBLOCK) AS LOGIC
    // At EOF, or in an empty table, VFP replaces nothing and does not
    // evaluate the values, and REPLACE without a scope leaves _TALLY at 0.
    IF Eof()
        RETURN FALSE
    ENDIF
    __VfpEditRow({ =>
        assignments:Eval()
    })
    RETURN TRUE

FUNCTION __VfpFieldSet(cField AS STRING, uValue AS USUAL) AS USUAL
    RETURN ReplaceHelpers.FieldSet(cField, uValue, FALSE)

/// <exclude/>
FUNCTION __VfpFieldSetAdd(cField AS STRING, uValue AS USUAL) AS USUAL
    RETURN ReplaceHelpers.FieldSet(cField, uValue, TRUE)

/// <exclude/>
/// <summary>
/// Marks the value of a REPLACE clause with ADDITIVE: REPLACE f1 WITH x ADDITIVE, f2 WITH y.
/// FoxProCmd.xh writes the clause as f1 WITH __VfpAdditive(x), and __VfpFieldSet appends the value to the field.
/// </summary>
FUNCTION __VfpAdditive(uValue AS USUAL) AS USUAL
    RETURN VfpAdditiveValue{uValue}

/// The value of a REPLACE clause with ADDITIVE, see __VfpAdditive()
INTERNAL SEALED CLASS VfpAdditiveValue
    INTERNAL PROPERTY Value AS USUAL AUTO GET
    INTERNAL CONSTRUCTOR(uValue AS USUAL)
        SELF:Value := uValue
    END CONSTRUCTOR
END CLASS

// REPLACE accepts a field with an alias (alias.field or alias->field).
// The scope is checked in the selected work area, and the value goes to the
// current record of the work area of the alias, like in VFP
INTERNAL STATIC CLASS ReplaceHelpers
    INTERNAL STATIC METHOD FieldSet(cField AS STRING, uValue AS USUAL, lAdditive AS LOGIC) AS USUAL
        IF uValue:IsObject .AND. (OBJECT) uValue IS VfpAdditiveValue VAR oAdditive
            uValue    := oAdditive:Value
            lAdditive := TRUE
        ENDIF
        LOCAL nPos := cField:IndexOf("->") AS INT
        LOCAL nLen := 2 AS INT
        IF nPos < 0
            nPos := cField:IndexOf(c'.')
            nLen := 1
        ENDIF
        IF nPos < 0
            RETURN Write(cField, uValue, lAdditive)
        ENDIF
        VAR cAlias := cField:Substring(0, nPos):Trim()
        VAR cName  := cField:Substring(nPos + nLen):Trim()
        VAR nArea  := RuntimeState.Workareas:FindAlias(cAlias)
        IF nArea == 0
            THROW Error.VoDbError(EG_ARG, EDB_BADALIAS, "REPLACE", nameof(cField), 1, <OBJECT>{cAlias})
        ENDIF
        IF nArea == RuntimeState.CurrentWorkarea
            RETURN Write(cName, uValue, lAdditive)
        ENDIF
        // With the selected work area at EOF there is no record in the scope,
        // and VFP does not write anything
        IF Eof()
            RETURN uValue
        ENDIF
        // The rule only locks the record of the selected work area
        RETURN (nArea)->(WriteLocked(cName, uValue, lAdditive))
    END METHOD

    PRIVATE STATIC METHOD WriteLocked(cName AS STRING, uValue AS USUAL, lAdditive AS LOGIC) AS USUAL
        DbAutoLock()
        TRY
            RETURN Write(cName, uValue, lAdditive)
        FINALLY
            DbAutoUnLock()
        END TRY
    END METHOD

    PRIVATE STATIC METHOD Write(cName AS STRING, uValue AS USUAL, lAdditive AS LOGIC) AS USUAL
        IF lAdditive .AND. FieldPos(cName) != 0
            RETURN __FieldSetAdd(cName, uValue, TRUE)
        ENDIF
        // __FieldSet raises the error when the field does not exist
        RETURN __FieldSet(cName, uValue)
    END METHOD
END CLASS

/// <exclude/>
/// <summary>
/// Runtime implementation of SET PATH TO expr ADDITIVE
/// Adds the folders that are not in the path yet. The path that was there
/// is kept as it is and the new folders are added with a semicolon.
/// </summary>
FUNCTION __VfpSetPathAdditive(uPath AS USUAL) AS VOID
    IF !IsString(uPath)
        THROW Error.ArgumentError(__FUNCTION__, nameof(uPath), ;
            __VfpStr(VFPErrors.VFP_INVALID_PARAMETER, nameof(uPath), "'STRING'"), 1, <OBJECT>{uPath})
    ENDIF

    VAR aSeparators := <CHAR>{c';', c','}
    VAR cPath := SetPath()
    IF cPath == NULL
        cPath := ""
    ENDIF

    // VFP takes the quotes away when they come inside the value. The help
    // tells to write a macro like that: xx = ["Folder2"] and then
    // SET PATH TO &xx ADDITIVE
    VAR cNew := (STRING) uPath
    VAR cTrimmed := cNew:Trim()
    IF cTrimmed:Length > 1
        IF (cTrimmed:StartsWith(e"\"") .AND. cTrimmed:EndsWith(e"\"")) .OR. ;
           (cTrimmed:StartsWith("'") .AND. cTrimmed:EndsWith("'")) .OR. ;
           (cTrimmed:StartsWith("[") .AND. cTrimmed:EndsWith("]"))
            cNew := cTrimmed:Substring(1, cTrimmed:Length - 2)
        ENDIF
    ENDIF

    // VFP compares the full name of the folders, so "data\" and ".\data"
    // are the same folder as "data"
    VAR aFolders := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
    FOREACH VAR cFolder IN cPath:Split(aSeparators, StringSplitOptions.RemoveEmptyEntries)
        aFolders:Add(PathHelpers.FullFolderName(cFolder))
    NEXT

    FOREACH VAR cFolder IN cNew:Split(aSeparators, StringSplitOptions.RemoveEmptyEntries)
        IF String.IsNullOrWhiteSpace(cFolder) .OR. aFolders:Contains(PathHelpers.FullFolderName(cFolder))
            LOOP
        ENDIF
        IF cPath:Length > 0 .AND. !cPath:EndsWith(";") .AND. !cPath:EndsWith(",")
            cPath += ";"
        ENDIF
        cPath += cFolder
    NEXT
    SetPath(cPath)
    RETURN
