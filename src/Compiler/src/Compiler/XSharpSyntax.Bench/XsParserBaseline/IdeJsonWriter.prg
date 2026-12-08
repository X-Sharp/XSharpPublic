//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// The JSON emitter of XsParserBaseline dump. It produces the text format of
// src\Compiler\src\Compiler\XSharpSyntax.Ide\ide-schema.md byte for byte as IdeJson.Write does (2-space indent, LF,
// one member or element per line, "[]"/"{}" when empty, strings omitted when null or empty). The caller writes the
// members of each object in the schema's declaration order.
//
USING System
USING System.Collections.Generic
USING System.Globalization
USING System.Text

BEGIN NAMESPACE XsParserBaseline

    CLASS IdeJsonWriter
        PRIVATE _sb     AS StringBuilder
        PRIVATE _indent AS INT
        PRIVATE _first  AS LOGIC            // nothing written yet in the current object or array
        PRIVATE _stack  AS Stack<LOGIC>

        CONSTRUCTOR()
            _sb := StringBuilder{4096}
            _stack := Stack<LOGIC>{}
            _first := TRUE

        /// <summary>The document: the root value followed by exactly one LF.</summary>
        OVERRIDE METHOD ToString() AS STRING
            RETURN _sb:ToString() + e"\n"

        PRIVATE METHOD NewLine() AS VOID
            _sb:Append(c'\n')
            _sb:Append(c' ', _indent * 2)

        /// <summary>Starts an object at the current value position (after Name, Item, or at the root).</summary>
        METHOD BeginObject() AS VOID
            _stack:Push(_first)
            _sb:Append(c'{')
            _indent++
            _first := TRUE

        METHOD EndObject() AS VOID
            _indent--
            IF ! _first
                SELF:NewLine()
            ENDIF
            _sb:Append(c'}')
            _first := _stack:Pop()

        METHOD BeginArray() AS VOID
            _stack:Push(_first)
            _sb:Append(c'[')
            _indent++
            _first := TRUE

        METHOD EndArray() AS VOID
            _indent--
            IF ! _first
                SELF:NewLine()
            ENDIF
            _sb:Append(c']')
            _first := _stack:Pop()

        /// <summary>Starts the next array element.</summary>
        METHOD Item() AS VOID
            IF ! _first
                _sb:Append(c',')
            ENDIF
            _first := FALSE
            SELF:NewLine()

        /// <summary>Starts the next object member; its value follows.</summary>
        METHOD Name(name AS STRING) AS VOID
            IF ! _first
                _sb:Append(c',')
            ENDIF
            _first := FALSE
            SELF:NewLine()
            SELF:Str(name)
            _sb:Append(": ")

        /// <summary>A string value, escaped as in ide-schema.md section 2.</summary>
        METHOD Str(value AS STRING) AS VOID
            _sb:Append(c'"')
            FOREACH ch AS CHAR IN value
                SWITCH ch
                CASE c'"'
                    _sb:Append(e"\\\"")
                CASE c'\\'
                    _sb:Append(e"\\\\")
                CASE (CHAR) 8
                    _sb:Append(e"\\b")
                CASE (CHAR) 12
                    _sb:Append(e"\\f")
                CASE (CHAR) 10
                    _sb:Append(e"\\n")
                CASE (CHAR) 13
                    _sb:Append(e"\\r")
                CASE (CHAR) 9
                    _sb:Append(e"\\t")
                OTHERWISE
                    IF ch < (CHAR) 32
                        _sb:Append(e"\\u")
                        _sb:Append(((INT) ch):ToString("x4", CultureInfo.InvariantCulture))
                    ELSE
                        _sb:Append(ch)
                    ENDIF
                END SWITCH
            NEXT
            _sb:Append(c'"')

        /// <summary>A string member; omitted when the value is null or empty.</summary>
        METHOD S(name AS STRING, value AS STRING) AS VOID
            IF ! String.IsNullOrEmpty(value)
                SELF:Name(name)
                SELF:Str(value)
            ENDIF

        METHOD I(name AS STRING, value AS INT) AS VOID
            SELF:Name(name)
            _sb:Append(value:ToString(CultureInfo.InvariantCulture))

        METHOD B(name AS STRING, value AS LOGIC) AS VOID
            SELF:Name(name)
            _sb:Append(IIF(value, "true", "false"))

        /// <summary>A list of strings, always written; a null element is written as "".</summary>
        METHOD Strings(name AS STRING, values AS IEnumerable<STRING>) AS VOID
            SELF:Name(name)
            SELF:BeginArray()
            IF values != NULL
                FOREACH VAR value IN values
                    SELF:Item()
                    SELF:Str(IIF(value == NULL, "", value))
                NEXT
            ENDIF
            SELF:EndArray()
    END CLASS

END NAMESPACE
