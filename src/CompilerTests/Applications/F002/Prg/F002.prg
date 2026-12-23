// F002. VFP SET(cSetting, nMode) only reads: TEXTMERGE modes 1-3, PRINTER modes 1-3, NOTIFY.
// SET TEXTMERGE ON | OFF &cShow, where the macro gives SHOW, NOSHOW or nothing. Expected values from VFP 9.

FUNCTION Start() AS VOID
    LOCAL lc AS STRING
    LOCAL lError AS LOGIC
    LOCAL cFile AS STRING
    // TEXTMERGE: reading a mode must not change the setting
    SET TEXTMERGE OFF SHOW
    xAssert( SET("TEXTMERGE", 3) == "SHOW" )
    xAssert( SetTextMerge() == FALSE )
    xAssert( SET("TEXTMERGE", 1) == "<<>>" )
    xAssert( SetTextMerge() == FALSE )
    xAssert( SET("TEXTMERGE", 2) == "" )
    SET TEXTMERGE ON NOSHOW
    xAssert( SET("TEXTMERGE", 3) == "NOSHOW" )
    xAssert( SetTextMerge() == TRUE )
    SET TEXTMERGE DELIMITERS TO "{{", "}}"
    xAssert( SET("TEXTMERGE", 1) == "{{}}" )
    SET TEXTMERGE DELIMITERS TO
    xAssert( SET("TEXTMERGE", 1) == "<<>>" )
    SET TEXTMERGE TO F002.txt
    cFile := System.IO.Path.GetFullPath("F002.txt"):ToLowerInvariant()
    xAssert( SET("TEXTMERGE", 2) == cFile )
    SET TEXTMERGE TO
    xAssert( SET("TEXTMERGE", 2) == "" )
    // save and restore with a macro, as ReportOutput does
    lc := SET("TEXTMERGE", 3)
    SET TEXTMERGE OFF SHOW
    SET TEXTMERGE ON &lc.
    xAssert( SetTextMerge() == TRUE .AND. SET("TEXTMERGE", 3) == "NOSHOW" )
    lc := "SHOW"
    SET TEXTMERGE OFF &lc
    xAssert( SetTextMerge() == FALSE .AND. SET("TEXTMERGE", 3) == "SHOW" )
    lc := ""
    SET TEXTMERGE ON &lc.
    xAssert( SetTextMerge() == TRUE .AND. SET("TEXTMERGE", 3) == "SHOW" )
    SET TEXTMERGE OFF
    // an invalid mode is an error, as in VFP
    lError := FALSE
    TRY
        SET("TEXTMERGE", 5)
    CATCH
        lError := TRUE
    END TRY
    xAssert( lError )
    // PRINTER: 1 = SET PRINTER TO file, 2 = Windows default printer, 3 = VFP default printer (upper case)
    xAssert( SET("PRINTER", 1) == "" )
    xAssert( SET("PRINTER", 2) == SET("PRINTER", 3) )
    xAssert( SET("PRINTER", 2) == Upper(SET("PRINTER", 2)) )
    // NOTIFY
    xAssert( SET("NOTIFY", 1) == "ON" .AND. SET("NOTIFY", 2) == "ON" )
    RETURN

PROC xAssert( l AS LOGIC ) AS VOID
    IF .NOT. l
        THROW Exception{ "Incorrect result in line " + System.Diagnostics.StackTrace{ TRUE }:GetFrame( 1 ):GetFileLineNumber():ToString() }
    ENDIF
    ? "Assertion passed"
