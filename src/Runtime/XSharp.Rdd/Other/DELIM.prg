//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic
using System.Text
USING System.Globalization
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
            IF foxCsv
                RETURN SELF:ReadCsvFields(cLine)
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
                else
                    _oSb:Append(c)
                endif
            next
            SELF:ReadField(nIndex)
            IF nIndex + 1 < SELF:_Fields:Length
                SELF:EoF := TRUE
                RETURN FALSE
            ENDIF
            _BufferValid := TRUE
            RETURN TRUE

        PRIVATE METHOD ReadField(index AS INT) AS VOID
            SELF:_fieldData[index] := SELF:_getFieldValue(SELF:_Fields[index], _oSb:ToString())
            _oSb:Clear()

        PRIVATE METHOD ReadCsvFields(line AS STRING) AS LOGIC
            VAR separator := SELF:FieldSeparator[0]
            VAR quote := SELF:StringDelimiter[0]
            VAR pos := 0
            VAR index := 0
            // A trailing separator omits the next field. Two separators supply a blank.
            DO WHILE pos < line:Length .AND. index < SELF:_Fields:Length
                VAR fld := SELF:_Fields[index]
                VAR text := CsvCell(line, REF pos, separator, quote)
                IF text:Length == 0
                    SELF:_fieldData[index] := fld:BlankValue()
                ELSEIF fld:FieldType == DbFieldType.Date .OR. fld:FieldType == DbFieldType.DateTime
                    SELF:_fieldData[index] := CsvDate(text, fld:FieldType == DbFieldType.DateTime)
                ELSE
                    SELF:_fieldData[index] := VfpImport.ParseNumber(text, fld:FieldType, TRUE) ?? SELF:_getFieldValue(fld, text)
                ENDIF
                index++
            ENDDO
            SELF:_suppliedColumns := index
            DO WHILE index < SELF:_Fields:Length
                SELF:_fieldData[index] := SELF:_Fields[index]:BlankValue()
                index++
            ENDDO
            SELF:_BufferValid := TRUE
            RETURN TRUE

        PRIVATE STATIC METHOD CsvCell(line AS STRING, pos REF INT, separator AS CHAR, quote AS CHAR) AS STRING
            VAR start := pos
            DO WHILE pos < line:Length .AND. System.Char.IsWhiteSpace(line[pos])
                pos++
            ENDDO
            // Only a leading quote opens a quoted field. VFP retains both characters of a doubled quote.
            VAR quoted := pos < line:Length .AND. line[pos] == quote
            IF quoted
                start := pos + 1
                pos := line:IndexOf(quote, start)
                DO WHILE pos >= 0 .AND. pos + 1 < line:Length .AND. line[pos + 1] == quote
                    pos := line:IndexOf(quote, pos + 2)
                ENDDO
            ELSE
                pos := line:IndexOf(separator, start)
            ENDIF
            IF pos < 0
                pos := line:Length
            ENDIF
            VAR text := line:Substring(start, pos - start)
            IF quoted .AND. pos < line:Length
                pos++
            ENDIF
            IF pos < line:Length .AND. line[pos] == separator
                pos++
            ENDIF
            RETURN text

        PRIVATE STATIC INITONLY slashDate := System.Text.RegularExpressions.Regex{ ;
            "\A([0-9]{1,2})/([0-9]{1,2})/([0-9]{1,4})"} AS System.Text.RegularExpressions.Regex
        PRIVATE STATIC INITONLY csvTimes := <STRING>{"H:m:s", "H:m", "h:m:s tt", "h:m tt", "h tt", ;
            "h:m:s t", "h:m t", "h t"} AS STRING[]

        PRIVATE STATIC METHOD CsvDate(text AS STRING, withTime AS LOGIC) AS DateTime
            text := text:Trim()
            IF text:Length == IIF(withTime, 14, 8) .AND. DateTime.TryParseExact(text, ;
                    IIF(withTime, "yyyyMMddHHmmss", "yyyyMMdd"), CultureInfo.InvariantCulture, DateTimeStyles.None, OUT VAR compact)
                RETURN compact
            ENDIF
            IF !withTime
                // Slash dates have a fixed month/day/year order and a literal year.
                VAR parts := slashDate:Match(text)
                IF parts:Success
                    VAR iso := parts:Groups[3]:Value:PadLeft(4, c'0') + parts:Groups[1]:Value:PadLeft(2, c'0') + ;
                        parts:Groups[2]:Value:PadLeft(2, c'0')
                    IF DateTime.TryParseExact(iso, "yyyyMMdd", CultureInfo.InvariantCulture, DateTimeStyles.None, OUT VAR day)
                        RETURN day
                    ENDIF
                ENDIF
                // VFP falls back to the date field's eight-character width.
                RETURN CToDt(text:Substring(0, Math.Min(text:Length, 8)), RuntimeState.DateFormat)
            ENDIF
            // Datetimes use SET DATE and SET EPOCH. A date without a time means midnight.
            VAR split := text:IndexOf(c' ')
            VAR stamp := CToDt(IIF(split < 0, text, text:Substring(0, split)), RuntimeState.DateFormat)
            IF split < 0 .OR. stamp == DateTime.MinValue
                RETURN stamp
            ENDIF
            IF DateTime.TryParseExact(text:Substring(split + 1), csvTimes, CultureInfo.InvariantCulture, ;
                    DateTimeStyles.AllowWhiteSpaces | DateTimeStyles.NoCurrentDateDefault, OUT VAR clock)
                RETURN stamp:Add(clock:TimeOfDay)
            ENDIF
            RETURN DateTime.MinValue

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
        IF SELF:_csvReader != NULL .AND. info:Destination IS IVfpBufferedDml VAR edits
            // Consume the input column, letting the destination generate its own key.
            info:MapFields(TRUE)
            IF info:Scope:ForBlock != NULL
                RETURN edits:AppendProvisionalRows({ buffer =>
                    IF buffer != NULL
                        info:CsvFilter := info:Scope:ForBlock
                    ENDIF
                    RETURN SUPER:Trans(info)
                })
            ENDIF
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

