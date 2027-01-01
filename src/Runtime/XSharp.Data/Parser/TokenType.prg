// TokenType.prg
// Created by    : robert
// Creation Date : 1/6/2021 3:44:29 PM
// Created for   :
// WorkStation   : NYX


USING System
USING System.Collections.Generic
USING System.Text

BEGIN NAMESPACE XSharp.Parsers
ENUM XTokenType
    MEMBER UNRECOGNIZED := -1
#region Operators
    MEMBER FIRST_OPERATOR := 0
    MEMBER LT := 1
    MEMBER LTE
    MEMBER GT
    MEMBER GTE
    MEMBER EQ
    MEMBER EEQ
    MEMBER DOLLAR
    MEMBER NEQ
    MEMBER POUND
    MEMBER BACKTICK
    MEMBER NULLSAFE_EQ
    MEMBER INC
    MEMBER DEC
    MEMBER PLUS
    MEMBER MINUS
    MEMBER DIV
    MEMBER MOD
    MEMBER EXP
    MEMBER LSHIFT
    MEMBER RSHIFT
    MEMBER TILDE
    MEMBER MULT
    MEMBER QQMARK
    MEMBER QMARK
    MEMBER EXCLAMATIONMARK
    MEMBER ASSIGN_OP
    MEMBER ASSIGN_ADD
    MEMBER ASSIGN_SUB
    MEMBER ASSIGN_EXP
    MEMBER ASSIGN_MUL
    MEMBER ASSIGN_DIV
    MEMBER ASSIGN_MOD
    MEMBER ASSIGN_BITAND
    MEMBER ASSIGN_BITOR
    MEMBER ASSIGN_LSHIFT
    MEMBER ASSIGN_RSHIFT
    MEMBER ASSIGN_XOR
    MEMBER COMMA
    MEMBER AMP
    MEMBER ADDROF
    MEMBER BACKSLASH
    MEMBER ELLIPSIS
    MEMBER UDCSEP
    MEMBER SQUOTE
    MEMBER DQUOTE
    MEMBER LAST_OPERATOR
#endregion
#region Pairs
    MEMBER FIRST_PAIR
    MEMBER LPAREN
    MEMBER RPAREN
    MEMBER LCURLY
    MEMBER RCURLY
    MEMBER LBRKT
    MEMBER RBRKT
    MEMBER LAST_PAIR
#endregion
#region Separators and special characters
    MEMBER FIRST_SEPARATOR
    MEMBER COLON
    MEMBER DOT
    MEMBER PIPE
    MEMBER ALIAS
    MEMBER COLONCOLON
    MEMBER PIPEPIPE
    MEMBER AMPAMP
    MEMBER ATAT
    MEMBER LAST_SEPARATOR
#endregion
#region Logical
    MEMBER LOGIC_OR
    MEMBER LOGIC_AND
    MEMBER LOGIC_NOT
    MEMBER LOGIC_XOR
#endregion
#region Constants
    MEMBER FIRST_CONSTANT
    MEMBER FALSE_CONST
    MEMBER TRUE_CONST
    MEMBER NUMERIC_CONST
    MEMBER DATE_CONST
    MEMBER DATETIME_CONST
    MEMBER SYMBOL_CONST
    MEMBER CHAR_CONST
    MEMBER STRING_CONST
    MEMBER INVALID_STRING_CONST
    MEMBER INVALID_NUMBER
    MEMBER BINARY_CONST
    MEMBER LAST_CONSTANT					// End of Constants
#endregion
#region Identifiers
    MEMBER ID
    MEMBER INCOMPLETE_ID                    // SQL ID that starts with DQuote but has no end
    MEMBER KEYWORD
#endregion
#region Comments
    MEMBER DOC_COMMENT
    MEMBER SL_COMMENT
    MEMBER ML_COMMENT
#endregion
#region Special
    MEMBER LINE_CONT					// Only for languages that have line continuation.
    MEMBER SEMI
    MEMBER WS
    MEMBER NL							// \r and \n
    MEMBER EOS							// End of Statement. Could be semi colon or CRLF for XBase
    MEMBER EOF
    MEMBER LAST := EOF+1
#endregion

#region SQL Keywords          // Only relevant keywords that delimit groups
    MEMBER FIRST_KEYWORD
    MEMBER @@AS
    MEMBER AND
    MEMBER EXISTS
    MEMBER ALTER
    MEMBER AUTOINC
    MEMBER CHECK
	MEMBER CODEPAGE
    MEMBER COLLATE
    MEMBER CREATE
    MEMBER CROSS
    MEMBER CURSOR
    MEMBER DEFAULT
    MEMBER DELETE
    MEMBER DROP
	MEMBER ERROR
    MEMBER FOREIGN
    MEMBER FROM
    MEMBER HAVING
    MEMBER INDEX
    MEMBER INSERT
    MEMBER INTO
    MEMBER IS
    MEMBER JOIN
    MEMBER KEY
	MEMBER NOCPTRANS
	MEMBER NOT
    MEMBER NULL
    MEMBER ON
    MEMBER OR
    MEMBER ORDER
    MEMBER PRIMARY
    MEMBER REFERENCES
    MEMBER SELECT
    MEMBER SET
    MEMBER TABLE
    MEMBER TO
    MEMBER TRIGGER
    MEMBER UNION
	MEMBER UNIQUE
    MEMBER UPDATE
    MEMBER BY
    MEMBER DISTINCT
    MEMBER GROUP
    MEMBER IN
    MEMBER LIKE
    MEMBER TOP
    MEMBER VALUES
    MEMBER VIEW
    MEMBER WHERE
    MEMBER WITH
    MEMBER LAST_KEYWORD
#endregion

#region Special keywords
    MEMBER ANY
    MEMBER ALL
    MEMBER SOME
#endregion

#region Aggregate functions
    MEMBER FIRST_AGGREGATE
    MEMBER COUNT
    MEMBER CNT
    MEMBER SUM
    MEMBER AVG
    MEMBER MIN
    MEMBER MAX
    MEMBER LAST_AGGREGATE
#endregion

#region Special functions
    MEMBER FIRST_FUNCTION
    MEMBER ISNULL
    MEMBER INLIST
    MEMBER LAST_FUNCTION
#endregion

#region Parser-promoted SQL words
    MEMBER FIRST_PROMOTED_WORD
    MEMBER INNER
    MEMBER LEFT
    MEMBER OUTER
    MEMBER RIGHT
    MEMBER FULL
    MEMBER ASC
    MEMBER DESC
    MEMBER ARRAY
    MEMBER NOFILTER
    MEMBER READWRITE
    MEMBER ADD
    MEMBER COLUMN
    MEMBER NAME
    MEMBER FREE
    MEMBER NEXTVALUE
    MEMBER STEP
    MEMBER TAG
    MEMBER FORCE
    MEMBER BETWEEN
    MEMBER CAST
    MEMBER PERCENT
    MEMBER DBF
    MEMBER DATABASE
    MEMBER BUFFERING
    MEMBER NODUP
    MEMBER SQL
    MEMBER REMOTE
    MEMBER CONNECTION
    MEMBER SHARE
    MEMBER PREFERENCE
    MEMBER NOCONSOLE
    MEMBER PLAIN
    MEMBER NOWAIT
    MEMBER FILE
    MEMBER PRINTER
    MEMBER SCREEN
    MEMBER RENAME
    MEMBER NOVALIDATE
    MEMBER FOR
    MEMBER SAVE
    MEMBER LAST_PROMOTED_WORD
#endregion

#region SQL Data Types
    MEMBER FIRST_DATA_TYPE
    MEMBER TYPE_CHAR
    MEMBER TYPE_VARCHAR
    MEMBER TYPE_NUMERIC
    MEMBER TYPE_INTEGER
    MEMBER TYPE_FLOAT
    MEMBER TYPE_DOUBLE
    MEMBER TYPE_CURRENCY
    MEMBER TYPE_DATE
    MEMBER TYPE_DATETIME
    MEMBER TYPE_LOGICAL
    MEMBER TYPE_MEMO
    MEMBER LAST_DATA_TYPE
#endregion

#region Pure VFP scalar functions
    MEMBER FIRST_PURE_FUNCTION
    // String functions
    MEMBER FN_UPPER
    MEMBER FN_LOWER
    MEMBER FN_PROPER
    MEMBER FN_ALLTRIM
    MEMBER FN_LTRIM
    MEMBER FN_RTRIM
    MEMBER FN_TRIM
    MEMBER FN_LEFT
    MEMBER FN_RIGHT
    MEMBER FN_SUBSTR
    MEMBER FN_LEN
    MEMBER FN_PADR
    MEMBER FN_PADL
    MEMBER FN_PADC
    MEMBER FN_SPACE
    MEMBER FN_REPLICATE
    MEMBER FN_STUFF
    MEMBER FN_STRTRAN
    MEMBER FN_CHRTRAN
    MEMBER FN_AT
    MEMBER FN_ATC
    MEMBER FN_RAT
    MEMBER FN_OCCURS
    MEMBER FN_CHR
    MEMBER FN_ASC
    MEMBER FN_STR
    MEMBER FN_VAL
    MEMBER FN_TRANSFORM
    MEMBER FN_BINTOC
    // Numeric functions (MIN/MAX reuse aggregate tokens)
    MEMBER FN_ABS
    MEMBER FN_INT
    MEMBER FN_ROUND
    MEMBER FN_FLOOR
    MEMBER FN_CEILING
    MEMBER FN_MOD
    MEMBER FN_SIGN
    MEMBER FN_SQRT
    MEMBER FN_EXP
    MEMBER FN_LOG
    MEMBER FN_LOG10
    // Deterministic date/time functions
    MEMBER FN_YEAR
    MEMBER FN_MONTH
    MEMBER FN_DAY
    MEMBER FN_DOW
    MEMBER FN_WEEK
    MEMBER FN_CDOW
    MEMBER FN_CMONTH
    MEMBER FN_GOMONTH
    MEMBER FN_DTOC
    MEMBER FN_DTOS
    MEMBER FN_TTOD
    MEMBER FN_DTOT
    MEMBER FN_HOUR
    MEMBER FN_MINUTE
    MEMBER FN_SEC
    MEMBER FN_CTOD
    MEMBER FN_STOD
    MEMBER FN_CTOT
    // Null, conditional, character-class, and wildcard functions (ISNULL/INLIST/BETWEEN reuse existing tokens)
    MEMBER FN_NVL
    MEMBER FN_EVL
    MEMBER FN_EMPTY
    MEMBER FN_IIF
    MEMBER FN_ICASE
    MEMBER FN_VARTYPE
    MEMBER FN_ISBLANK
    MEMBER FN_ISALPHA
    MEMBER FN_ISDIGIT
    MEMBER FN_ISLOWER
    MEMBER FN_ISUPPER
    MEMBER FN_LIKE
    MEMBER LAST_PURE_FUNCTION
#endregion

#region Volatile and state VFP functions
    MEMBER FIRST_VOLATILE_FUNCTION
    // Arity-conditional clock/constructor functions (pure with >= 3 args, volatile with 0 args)
    MEMBER FN_DATE
    MEMBER FN_DATETIME
    // Workarea, state, time, and dynamic evaluation functions
    MEMBER FN_DELETED
    MEMBER FN_RECNO
    MEMBER FN_RECCOUNT
    MEMBER FN_BOF
    MEMBER FN_EOF
    MEMBER FN_FOUND
    MEMBER FN_TYPE
    MEMBER FN_TIME
    MEMBER FN_SECONDS
    MEMBER FN_SYS
    MEMBER FN_RAND
    MEMBER FN_ALIAS
    MEMBER FN_SELECT
    MEMBER FN_USED
    MEMBER FN_EVAL
    MEMBER FN_EVALUATE
    MEMBER FN_EXECSCRIPT
    MEMBER LAST_VOLATILE_FUNCTION
#endregion

    MEMBER ESCAPE

END ENUM


STATIC CLASS TokenAttr
    STATIC INITONLY specialTable AS XTokenType[]
    STATIC CONSTRUCTOR
        specialTable := XTokenType[]{128}
        FOR VAR i := 1 TO specialTable:Length
            specialTable[i] := XTokenType.UNRECOGNIZED
        NEXT
        specialTable[c'('] := XTokenType.LPAREN
        specialTable[c')'] := XTokenType.RPAREN
        specialTable[c'{'] := XTokenType.LCURLY
        specialTable[c'}'] := XTokenType.RCURLY
        specialTable[c'['] := XTokenType.LBRKT
        specialTable[c']'] := XTokenType.RBRKT
        specialTable[c':'] := XTokenType.COLON // :: :=
        specialTable[c','] := XTokenType.COMMA
        specialTable[c'\\']:= XTokenType.BACKSLASH
        specialTable[c'|'] := XTokenType.PIPE // || |=
        specialTable[c'&'] := XTokenType.AMP // && &=
        specialTable[c'@'] := XTokenType.ADDROF // @@id
        specialTable[c'-'] := XTokenType.MINUS // -> -- -=
        specialTable[c'+'] := XTokenType.PLUS // ++ +=
        specialTable[c'/'] := XTokenType.DIV // // /// /* /=
        specialTable[c'%'] := XTokenType.MOD // %=
        specialTable[c'^'] := XTokenType.EXP // ^=
        specialTable[c'<'] := XTokenType.LT // << <<= <= <>
        specialTable[c'>'] := XTokenType.GT // >> >>= >=
        specialTable[c'~'] := XTokenType.TILDE // ~= ~"..."
        specialTable[c'*'] := XTokenType.MULT // *comment *= ** **=
        specialTable[c'?'] := XTokenType.QMARK // ??
        specialTable[c'='] := XTokenType.EQ // == =>
        specialTable[c'$'] := XTokenType.DOLLAR
        specialTable[c'!'] := XTokenType.EXCLAMATIONMARK // !=
        specialTable[c';'] := XTokenType.SEMI // ;\n
        specialTable[c'.'] := XTokenType.DOT // .F. .T. .N. .Y. ... .OR. .AND. .NOT. .XOR.
        specialTable[c'\r'] := XTokenType.NL // \r\r\r...
        specialTable[c'\n'] := XTokenType.NL // \n\n\n...
        specialTable[c'\t'] := XTokenType.WS // ...
        specialTable[c' '] := XTokenType.WS // ...
        specialTable[c'\v'] := XTokenType.WS // ...
        specialTable[c'\f'] := XTokenType.WS // ...
        specialTable[c'#'] := XTokenType.POUND // #sym
        specialTable[c'\''] := XTokenType.SQUOTE
        specialTable[c'"'] := XTokenType.DQUOTE
        specialTable[c'_'] := XTokenType.ID
        specialTable[c'`'] := XTokenType.BACKTICK
        FOR VAR i := (INT) c'A' TO (INT) c'Z'
            specialTable[i] := XTokenType.ID
        NEXT
        FOR VAR i := (INT) c'a' TO (INT) c'z'
            specialTable[i] := XTokenType.ID
        NEXT
        FOR VAR i := (INT) c'0' TO (INT) c'9'
            specialTable[i] := XTokenType.NUMERIC_CONST
        NEXT
        RETURN
END CLASS
END NAMESPACE
