//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Linq
USING System.Collections.Generic
USING System.Text
using XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Parsers

PARTIAL CLASS SQLParser
    PRIVATE CONST MaxMacroLength := 1048576 AS INT

    PRIVATE STATIC METHOD ExpandCommandMacros(command AS STRING) AS STRING
        IF String.IsNullOrEmpty(command) .OR. command:IndexOf(c'&') < 0
            RETURN command
        ENDIF
        VAR seen := HashSet<STRING>{StringComparer.Ordinal}
        FOR LOCAL pass := 1 AS INT TO 64
            IF !seen:Add(command)
                EXIT
            ENDIF
            VAR expanded := StringBuilder{command:Length}
            LOCAL quotedBy := c'\0' AS CHAR
            LOCAL changed := FALSE AS LOGIC
            LOCAL index := 0 AS INT
            DO WHILE index < command:Length
                VAR ch := command[index]
                VAR nextChar := IIF(index + 1 < command:Length, command[index + 1], c'\0')
                IF quotedBy == c'\0'
                    IF (ch == c'-' .AND. nextChar == c'-') .OR. (ch == c'/' .AND. nextChar == c'/')
                        VAR endLine := command:IndexOfAny(<CHAR>{c'\r', c'\n'}, index)
                        VAR endComment := IIF(endLine < 0, command:Length, endLine)
                        expanded:Append(command, index, endComment - index)
                        index := endComment
                        LOOP
                    ELSEIF ch == c'/' .AND. nextChar == c'*'
                        VAR endBlock := command:IndexOf("*/", index + 2, StringComparison.Ordinal)
                        VAR endComment := IIF(endBlock < 0, command:Length, endBlock + 2)
                        expanded:Append(command, index, endComment - index)
                        index := endComment
                        LOOP
                    ELSEIF ch == c'"' .OR. ch == c'\'' .OR. ch == c'['
                        quotedBy := IIF(ch == c'[', c']', ch)
                    ENDIF
                ELSEIF ch == quotedBy
                    IF nextChar == quotedBy
                        expanded:Append(ch):Append(nextChar)
                        index += 2
                        LOOP
                    ENDIF
                    quotedBy := c'\0'
                ENDIF

                IF ch == c'&' .AND. nextChar == c'&'
                    expanded:Append("&&")
                    index += 2
                    LOOP
                ENDIF
                IF ch == c'&' .AND. (Char.IsLetter(nextChar) .OR. nextChar == c'_')
                    LOCAL endName := index + 2 AS INT
                    DO WHILE endName < command:Length .AND. (Char.IsLetterOrDigit(command[endName]) .OR. command[endName] == c'_')
                        endName++
                    ENDDO
                    VAR name := command:Substring(index + 1, endName - index - 1)
                    IF XSharp.MemVar.TryGet(name, OUT VAR value) .AND. IsString(value)
                        IF ((STRING)value):Length > MaxMacroLength - expanded:Length
                            THROW Error{"SQL macro expansion is too large"}
                        ENDIF
                        expanded:Append((STRING)value)
                        index := endName
                        IF index < command:Length .AND. command[index] == c'.'
                            index++
                        ENDIF
                        changed := TRUE
                        LOOP
                    ELSEIF quotedBy == c'\0'
                        THROW Error{"SQL macro '&" + name + "' requires a character variable"}
                    ENDIF
                ENDIF
                expanded:Append(ch)
                index++
            ENDDO
            IF !changed
                RETURN command
            ENDIF
            IF expanded:Length > MaxMacroLength
                THROW Error{"SQL macro expansion is too large"}
            ENDIF
            command := expanded:ToString()
        NEXT
        THROW Error{"Recursive SQL macro expansion"}
END CLASS

END NAMESPACE
