//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.Internal

BEGIN NAMESPACE XSharp.VFP

    /// <summary>One column of the FIELDS clause of BROWSE.</summary>
    PUBLIC CLASS BrowseField
        /// <summary>Field name, or name of the calculated field.</summary>
        PROPERTY Name AS STRING AUTO
        /// <summary>Expression of a calculated field, NULL for a field of the table.</summary>
        PROPERTY Expression AS STRING AUTO
        /// <summary>Column header (:H), NULL for the default header.</summary>
        PROPERTY Caption AS STRING AUTO
        /// <summary>The column cannot be edited (:R).</summary>
        PROPERTY ReadOnly AS LOGIC AUTO
        /// <summary>Column width in characters (:n), 0 for the default width.</summary>
        PROPERTY Width AS LONG AUTO
        /// <summary>Is this a calculated field?</summary>
        PROPERTY IsCalculated AS LOGIC GET ! String.IsNullOrEmpty(SELF:Expression)
    END CLASS

    /// <summary>The clauses of a BROWSE command, for <see cref="IVfpUIProvider.Browse" />.</summary>
    PUBLIC CLASS BrowseSettings
        /// <summary>Window title. Default: the alias.</summary>
        PROPERTY Title AS STRING AUTO
        /// <summary>Alias of the table.</summary>
        PROPERTY Alias AS STRING AUTO
        /// <summary>Columns of the FIELDS clause. Empty: all the fields.</summary>
        PROPERTY Fields AS List<BrowseField> AUTO GET PRIVATE SET
        /// <summary>FOR clause, or NULL. It only selects the rows of the window: it is not a filter on the table.</summary>
        PROPERTY ForCondition AS CODEBLOCK AUTO
        /// <summary>NOEDIT or NOMODIFY: the records cannot be changed (but can be added and deleted, like in VFP).</summary>
        PROPERTY NoEdit AS LOGIC AUTO
        /// <summary>NOAPPEND: no new records.</summary>
        PROPERTY NoAppend AS LOGIC AUTO
        /// <summary>NODELETE: the deleted mark cannot be changed.</summary>
        PROPERTY NoDelete AS LOGIC AUTO
        /// <summary>NOWAIT: the program continues while the window is open.</summary>
        PROPERTY NoWait AS LOGIC AUTO
        /// <summary>TIMEOUT: the window closes after this number of seconds without input. 0: never.</summary>
        PROPERTY Timeout AS REAL8 AUTO

        CONSTRUCTOR()
            SELF:Fields := List<BrowseField>{}
            RETURN

        /// <summary>Reads the text of a FIELDS clause, such as <c>id:R, name:H="Full name":20, init = LEFT(name,1)</c>.</summary>
        PUBLIC METHOD ParseFields(cFields AS STRING) AS VOID
            FOREACH cItem AS STRING IN SplitTopLevel(cFields, c',')
                IF String.IsNullOrWhiteSpace(cItem)
                    LOOP
                ENDIF
                VAR aParts := SplitTopLevel(cItem, c':')
                VAR oField := BrowseField{}
                SELF:SetFieldName(oField, aParts[0]:Trim())
                FOR VAR i := 1 TO aParts:Count - 1
                    SetOption(oField, aParts[i]:Trim())
                NEXT
                SELF:Fields:Add(oField)
            NEXT

        PRIVATE METHOD SetFieldName(oField AS BrowseField, cText AS STRING) AS VOID
            VAR aParts := SplitTopLevel(cText, c'=')
            IF aParts:Count > 1
                // calculated field: name = expression. The expression may contain "=" too
                oField:Name       := aParts[0]:Trim()
                oField:Expression := cText:Substring(cText:IndexOf(c'=') + 1):Trim()
                oField:ReadOnly   := TRUE
                RETURN
            ENDIF
            VAR nPos := cText:LastIndexOf(c'.')
            oField:Name := cText:Substring(nPos + 1):Trim()
            IF nPos > 0
                VAR cAlias := cText:Substring(0, nPos):Trim()
                IF String.Compare(cAlias, SELF:Alias, StringComparison.OrdinalIgnoreCase) != 0 ;
                    .AND. String.Compare(cAlias, "m", StringComparison.OrdinalIgnoreCase) != 0
                    // field of a related table
                    oField:Expression := cText
                    oField:ReadOnly   := TRUE
                ENDIF
            ENDIF

        // The options :V, :F, :E, :W, :B and :P are accepted and ignored
        PRIVATE STATIC METHOD SetOption(oField AS BrowseField, cOption AS STRING) AS VOID
            LOCAL nWidth AS LONG
            VAR cUpper := cOption:ToUpperInvariant()
            IF cUpper == "R"
                oField:ReadOnly := TRUE
            ELSEIF Int32.TryParse(cOption, OUT nWidth)
                oField:Width := nWidth
            ELSEIF cUpper:StartsWith("H") .AND. cOption:Substring(1):TrimStart():StartsWith("=")
                VAR cExpr := cOption:Substring(cOption:IndexOf(c'=') + 1)
                oField:Caption := AllTrim(AsString(Evaluate(cExpr)))
            ENDIF

        // Splits on a separator that is not inside a string, ( ) or [ ]
        PRIVATE STATIC METHOD SplitTopLevel(cText AS STRING, cSeparator AS CHAR) AS List<STRING>
            VAR aResult := List<STRING>{}
            VAR oPart   := StringBuilder{}
            VAR cEnd    := c'\0'
            VAR nParens := 0
            FOREACH cChar AS CHAR IN cText
                IF cEnd != c'\0'
                    IF cChar == cEnd
                        cEnd := c'\0'
                    ENDIF
                ELSEIF cChar == c'"' .OR. cChar == c'\''
                    cEnd := cChar
                ELSEIF cChar == c'['
                    cEnd := c']'
                ELSEIF cChar == c'('
                    nParens += 1
                ELSEIF cChar == c')'
                    nParens -= 1
                ELSEIF cChar == cSeparator .AND. nParens == 0
                    aResult:Add(oPart:ToString())
                    oPart:Clear()
                    LOOP
                ENDIF
                oPart:Append(cChar)
            NEXT
            aResult:Add(oPart:ToString())
            RETURN aResult
    END CLASS
END NAMESPACE

/// <summary>
/// The BROWSE command (see the rule in FoxProCmd.xh). Returns the grid of the window with NOWAIT. Without
/// NOWAIT the result is NULL: the window is closed when the command ends, like in VFP.
/// </summary>
/// <exclude />
[NeedsAccessToLocals(TRUE)];
FUNCTION __FoxBrowse(uTitle := NIL AS USUAL, aFields := NULL_ARRAY AS ARRAY, cbFor := NULL_CODEBLOCK AS CODEBLOCK, ;
    lNoEdit := FALSE AS LOGIC, lNoAppend := FALSE AS LOGIC, lNoDelete := FALSE AS LOGIC, lNoWait := FALSE AS LOGIC, ;
    uTimeout := NIL AS USUAL) AS USUAL
    IF ! Used()
        THROW Error.VoDbError(EG_NOTABLE, EDB_NOTABLE, "BROWSE")
    ENDIF
    VAR oSettings := XSharp.VFP.BrowseSettings{}
    oSettings:Alias    := Alias()
    oSettings:Title    := IIF(IsString(uTitle), (STRING) uTitle, oSettings:Alias)
    oSettings:NoEdit   := lNoEdit
    oSettings:NoAppend := lNoAppend
    oSettings:NoDelete := lNoDelete
    oSettings:NoWait   := lNoWait
    oSettings:Timeout  := IIF(IsNumeric(uTimeout), (REAL8) uTimeout, 0.0)
    VAR cName := ""
    IF aFields != NULL_ARRAY
        // The preprocessor also splits on the commas inside an expression: join the parts
        VAR aText := System.Collections.Generic.List<STRING>{}
        FOREACH uField AS USUAL IN aFields
            aText:Add(AsString(uField))
        NEXT
        VAR cFields := String.Join(",", aText)
        // FIELDS id, city NAME oGrid: the NAME clause is in the text of the last field
        VAR oMatch := System.Text.RegularExpressions.Regex.Match(cFields, "^(.*[^\s,=:(])\s+NAME\s+([\w.]+)\s*$", ;
            System.Text.RegularExpressions.RegexOptions.IgnoreCase)
        IF oMatch:Success
            cFields := oMatch:Groups[1]:Value
            cName   := oMatch:Groups[2]:Value
        ENDIF
        oSettings:ParseFields(cFields)
    ENDIF
    IF cbFor != NULL_CODEBLOCK
        Eval(cbFor)     // an error in the expression must be reported here, not in the window
        oSettings:ForCondition := cbFor
    ENDIF
    LOCAL uResult := XSharp.VFP.VfpUIService.Provider:Browse(oSettings) AS USUAL
    IF ! String.IsNullOrEmpty(cName)
        __FoxStoreTo(cName, uResult)
    ENDIF
    RETURN uResult
