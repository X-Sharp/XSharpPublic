//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic
using System.Text
USING XSharp.RDD.Support
USING XSharp.RDD.Enums
USING System.Diagnostics

BEGIN NAMESPACE XSharp.RDD
    /// <include file="XSharp.RDD.Docs.xml" path="doc/TSV/*" />
    [DebuggerDisplay("TSV ({Alias,nq})")];
    CLASS TSV INHERIT CSV
        /// <inheritdoc/>
        OVERRIDE PROPERTY Driver AS STRING GET nameof(TSV)
        CONSTRUCTOR
            SUPER()
            SELF:FieldSeparator := Chr(9)
            SELF:_lHasHeader := TRUE
    END CLASS

    /// <include file="XSharp.RDD.Docs.xml" path="doc/CSV/*" />
    [DebuggerDisplay("CSV ({Alias,nq})")];
    CLASS CSV INHERIT DELIM
        /// <inheritdoc/>
        OVERRIDE PROPERTY Driver AS STRING GET nameof(CSV)

        CONSTRUCTOR
            SUPER()
            SELF:FieldSeparator := ";"
            SELF:_lHasHeader := TRUE
    END CLASS


        /// <include file="XSharp.RDD.Docs.xml" path="doc/DELIM/*" />
    [DebuggerDisplay("DELIM ({Alias,nq})")];
    CLASS DELIM INHERIT TEXTRDD
        PROTECT _oSb as StringBuilder
        PROTECT _lHasHeader as LOGIC
        PRIVATE _csvReader AS System.IO.StreamReader
        PRIVATE _suppliedColumns AS INT
        CONSTRUCTOR
            SUPER()
            _oSb := StringBuilder{}
            SELF:FieldSeparator  := RuntimeState.FieldDelimiter
            SELF:StringDelimiter := RuntimeState.StringDelimiter
            SELF:_lHasHeader := FALSE
        /// <inheritdoc/>
        OVERRIDE PROPERTY Driver AS STRING GET nameof(DELIM)

        PROTECTED OVERRIDE METHOD _readRecord() AS LOGIC STRICT
            IF _BufferValid .OR. SELF:EoF
                return true
            endif
            VAR foxCsv := SELF:_csvReader != NULL
            VAR cLine := IIF(foxCsv, SELF:_csvReader:ReadLine(), FReadLine(SELF:_hFile, 4096))
            IF foxCsv .AND. (cLine == NULL .OR. SELF:_Recno > SELF:_Reccount)
                SELF:EoF := TRUE
                RETURN FALSE
            ENDIF
            IF foxCsv .AND. SELF:_Recno == SELF:_Reccount .AND. cLine:Length > 0 .AND. cLine[cLine:Length - 1] == (CHAR)26
                cLine := cLine:Substring(0, cLine:Length - 1)
            ENDIF
            var inString := FALSE
            VAR cFieldDelim     := SELF:FieldSeparator[0]
            VAR cStringDelim    := SELF:StringDelimiter[0]
            var nIndex   := 0
            _oSb:Clear()
            // now parse the line
            foreach var c in cLine
                IF c == cStringDelim
                    inString := ! inString
                ELSEIF c == cFieldDelim .AND. ! inString
                    SELF:ReadField(nIndex)
                    nIndex += 1
                    IF foxCsv .AND. nIndex == SELF:_Fields:Length
                        EXIT
                    ENDIF
                else
                    _oSb:Append(c)
                endif
            next
            // VFP assigns empty cells between separators and preserves missing trailing defaults.
            IF !foxCsv .OR. (nIndex < SELF:_Fields:Length .AND. cLine:Length > 0 .AND. ;
                (inString .OR. cLine[cLine:Length - 1] != cFieldDelim))
                SELF:ReadField(nIndex)
                nIndex += 1
            ENDIF
            IF !foxCsv .AND. nIndex < SELF:_Fields:Length
                SELF:EoF := TRUE
                RETURN FALSE
            ENDIF
            SELF:_suppliedColumns := nIndex
            DO WHILE nIndex < SELF:_Fields:Length
                SELF:_fieldData[nIndex] := SELF:_Fields[nIndex]:BlankValue()
                nIndex += 1
            ENDDO
            _BufferValid := TRUE
            RETURN TRUE

        PRIVATE METHOD ReadField(index AS INT) AS VOID
            VAR fld := SELF:_Fields[index]
            SELF:_fieldData[index] := IIF(SELF:_csvReader != NULL .AND. _oSb:Length == 0, ;
                fld:BlankValue(), SELF:_getFieldValue(fld, _oSb:ToString()))
            _oSb:Clear()

        PROTECTED OVERRIDE METHOD _writeRecord() AS LOGIC STRICT
            LOCAL nIndex as LONG
            LOCAL hasDelimiter as LOGIC
            _oSb:Clear()
            nIndex := 0
            VAR stringDelimiter := SELF:StringDelimiter
            hasDelimiter := ! String.IsNullOrEmpty(stringDelimiter)
            FOREACH var oField in SELF:_Fields
                var oValue := SELF:_fieldData[nIndex]
                VAR sValue := SELF:_getFieldString(oField, oValue)
                IF nIndex > 0
                    _oSb:Append(SELF:FieldSeparator)
                ENDIF
                SWITCH oField:FieldType
                CASE DbFieldType.Character   // C
                CASE DbFieldType.VarChar     // 'V'
                CASE DbFieldType.VarBinary   // 'Q'
                    IF hasDelimiter
                        _oSb:Append(stringDelimiter)
                    endif
                    if stringDelimiter:Length > 0
                        _oSb:Append(sValue:Replace(stringDelimiter,""))
                    else
                        _oSb:Append(sValue)
                    endif
                     IF hasDelimiter
                        _oSb:Append(stringDelimiter)
                    ENDIF
                CASE DbFieldType.Number         // 'N'
                CASE DbFieldType.Float          // 'F'
                CASE DbFieldType.Double         // 'B'
                CASE DbFieldType.Currency		// 'Y'
                CASE DbFieldType.Integer        // 'I'
                    _oSb:Append(sValue:Trim())
                OTHERWISE
                    _oSb:Append(sValue:Replace(stringDelimiter,""))
                END SWITCH
                nIndex += 1
            NEXT
            _oSb:Append(SELF:_RecordSeparator)
            SELF:_WriteString(_oSb:ToString())
            RETURN TRUE

        PROTECTED OVERRIDE METHOD _getLastRec AS DWORD
            LOCAL dwPos     AS DWORD
            LOCAL nCount := 0 AS DWORD
            LOCAL buffer    AS BYTE[]
            dwPos := FTell(SELF:_hFile)
            FSeek3(SELF:_hFile, 0, FS_SET)
            buffer := BYTE[]{4096}
            VAR afterCR := FALSE
            VAR hasTail := FALSE
            IF RuntimeState.Dialect == XSharpDialect.FoxPro .AND. SELF:GetType() == TYPEOF(CSV)
                // FReadLine is deliberately CRLF-only for VO. VFP also accepts CR and LF.
                SELF:_csvReader := System.IO.StreamReader{FGetStream(SELF:_hFile), StringHelpers.WinEncoding, FALSE, 4096, TRUE}
            ENDIF
            DO WHILE ! FEof(SELF:_hFile)
                VAR numRead := FRead3(SELF:_hFile, buffer, 4096)
                IF SELF:_csvReader != NULL .AND. numRead > 0
                    IF buffer[numRead - 1] == 26 .AND. FEof(SELF:_hFile)
                        numRead--
                    ENDIF
                    IF numRead == 0
                        EXIT
                    ENDIF
                    hasTail := buffer[numRead - 1] != 13 .AND. buffer[numRead - 1] != 10
                ENDIF
                FOR VAR i := 0 TO numRead-1
                    SWITCH buffer[i]
                    CASE 13 // CR
                       nCount++
                       afterCR := TRUE
                    CASE 10 // LF
                        IF ! afterCR
                            nCount++
                        ENDIF
                        afterCR := FALSE
                    OTHERWISE
                        afterCR := FALSE
                    END SWITCH
                NEXT
            ENDDO
            FSeek3(SELF:_hFile, (LONG) dwPos, FS_SET)
            IF hasTail
                nCount++
            ENDIF
            IF SELF:_lHasHeader .AND. (nCount > 0 .OR. SELF:_csvReader == NULL)
                nCount --
            ENDIF
            RETURN nCount

    /// <inheritdoc/>
    OVERRIDE METHOD Create(info AS DbOpenInfo) AS LOGIC
        local lOk as LOGIC
        lOk := SUPER:Create(info)
        IF lOk .and. _lHasHeader
            // Write field headers to CSV file.
            _oSb:Clear()
            FOREACH var fld in SELF:_Fields
                if String.IsNullOrEmpty(fld:Alias)
                    _oSb:Append(fld:Name:ToLower())
                else
                    _oSb:Append(fld:Alias:ToLower())
                endif
                _oSb:Append(SELF:_Separator)
            NEXT
            var result := _oSb:ToString()
            result := result:Substring(0, result:Length-1) +SELF:_RecordSeparator
            SELF:_WriteString(result)
        ENDIF
        RETURN lOk

    /// <inheritdoc/>
    OVERRIDE METHOD Close() AS LOGIC
        SELF:_csvReader?:Dispose()
        SELF:_csvReader := NULL
        RETURN SUPER:Close()

    /// <inheritdoc/>
    OVERRIDE METHOD Trans(info AS DbTransInfo) AS LOGIC
        IF SELF:_csvReader != NULL .AND. FSize(SELF:_hFile) == 0
            SELF:_txtError(NULL, Gencode.EG_ARG, 47u, "APPEND FROM", "No fields found to process.", XSharp.Severity.ES_ERROR)
            RETURN FALSE
        ENDIF
        IF SELF:_csvReader != NULL .AND. info:Destination IS IVfpBufferedDml
            // Consume the input column, letting the destination generate its own key.
            info:MapFields(TRUE)
        ENDIF
        RETURN SUPER:Trans(info)

    /// <inheritdoc/>
    OVERRIDE METHOD TransRec(info AS DbTransInfo) AS LOGIC
        IF SELF:_csvReader != NULL
            IF !SELF:_readRecord()
                RETURN FALSE
            ENDIF
            info:SuppliedColumns := SELF:_suppliedColumns
        ENDIF
        RETURN SUPER:TransRec(info)

    /// <inheritdoc/>
    OVERRIDE METHOD Skip(nToSkip AS LONG) AS LOGIC
        // A FOR expression can reject the first row without ever reading a field.
        IF SELF:_csvReader != NULL .AND. !SELF:_BufferValid .AND. !SELF:EoF
            SELF:_csvReader:ReadLine()
        ENDIF
        RETURN SUPER:Skip(nToSkip)

    /// <inheritdoc/>
    OVERRIDE METHOD GoTop() AS LOGIC
        local lOk as LOGIC
        lOk := SUPER:GoTop()
        IF lOk .and. SELF:_lHasHeader
            IF SELF:_csvReader != NULL
                SELF:_csvReader:DiscardBufferedData()
                SELF:_csvReader:ReadLine()
                SELF:EoF := SELF:_Reccount == 0
            ELSE
                FReadLine(SELF:_hFile, 4096)
            ENDIF
        ENDIF
        RETURN lOk
    END CLASS
END NAMESPACE

