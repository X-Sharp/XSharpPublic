// SQLParser.prg
// Created by    : robert
// Creation Date : 11/9/2023 11:50:41 AM
// Created for   :
// WorkStation   : NYX


USING System
USING System.Linq
USING System.Collections.Generic
USING System.Text
using XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Parsers
/// <include file="XSharp.Data.Docs.xml" path="doc/SQLParser/*" />
PARTIAL CLASS SQLParser
    PRIVATE _list as XTokenList
    PRIVATE _Error as STRING
    PRIVATE _parsingOrderBy AS LOGIC
    PROPERTY Error as STRING GET _Error

    METHOD SetError(message as STRING) AS VOID
        SELF:SetError(message, Lt1)
    METHOD SetError(message as STRING, token as XToken) AS VOID
        IF token == NULL
            _Error := message+" at end of input"
        ELSE
            _Error := message+", found '" + token:Text+"' at position "+token:Start:ToString()
        ENDIF
        RETURN

#region Properties and Methods that are delegated to the XSharpTokenList type
    PRIVATE PROPERTY La1 AS XTokenType => _list:La1
    PRIVATE PROPERTY La2 AS XTokenType => _list:La2
    PRIVATE PROPERTY La3 AS XTokenType => _list:La3
    PRIVATE PROPERTY Lt1 AS XToken => _list:Lt1
    PRIVATE PROPERTY Lt2 AS XToken => _list:Lt2
    PRIVATE PROPERTY Lt3 AS XToken => _list:Lt3
    PRIVATE PROPERTY LastToken AS XToken => _list:LastReadToken
    PRIVATE METHOD La(nToken AS LONG) AS LONG => _list:La(nToken)
    PRIVATE METHOD Lt(nToken AS LONG) AS XToken => _list:Lt(nToken)
    PRIVATE METHOD Eoi() AS LOGIC => _list:Eoi()
    PRIVATE METHOD Eos() AS LOGIC => _list:Eos()
    PRIVATE METHOD Promote(t AS XTokenType) AS VOID => _list:Promote(1, t)
    PRIVATE METHOD Promote(nToken AS LONG, t AS XTokenType) AS VOID => _list:Promote(nToken, t)
    PRIVATE METHOD Consume() AS VOID =>_list:Consume()
    PRIVATE METHOD ConsumeAndGet() AS XToken => _list:ConsumeAndGet()
    PRIVATE METHOD ConsumeAndGetAny(nTypes PARAMS XTokenType[]) AS XToken => _list:ConsumeAndGetAny(nTypes)
    PRIVATE METHOD ConsumeAndGetText() AS STRING => _list:ConsumeAndGetText()
    PRIVATE METHOD Expect(nType AS XTokenType) AS LOGIC => _list:Expect(nType)
    PRIVATE METHOD ExpectAny(nTypes PARAMS XTokenType[]) AS LOGIC => _list:ExpectAny(nTypes)
    PRIVATE METHOD ExpectAndGet(nType AS XTokenType, t OUT XToken) AS LOGIC => _list:ExpectAndGet(nType, OUT t)
    PRIVATE METHOD Matches(nType AS XTokenType) AS LOGIC => _list:La1 == nType
    PRIVATE METHOD Matches(nTypes PARAMS XTokenType[]) AS LOGIC => _list:Matches(nTypes)
    PRIVATE METHOD PushBack() AS VOID => _list:PushBack()
    PRIVATE METHOD ReadLine() AS VOID => _list:ReadLine()
    PRIVATE METHOD ExpectOnThisLine(nType as XTokenType) AS LOGIC
        return _list:ExpectOnThisLine(nType)

#endregion

    CONSTRUCTOR(tokens as XTokenList)
        _list := tokens
        RETURN

    PUBLIC STATIC METHOD FromCommand(command AS STRING) AS SQLParser
        RETURN SQLParser{XTokenList{XSqlLexer{ExpandCommandMacros(command)}:AllTokens()}}

    INTERNAL STATIC METHOD ParseStoredRule(source AS STRING) AS SqlExpressionContext
        VAR parser := SQLParser{XTokenList{XSqlLexer{ExpandCommandMacros(source), TRUE}:AllTokens()}}
        VAR expression := parser:ParseExpressionContext()
        IF !parser:Eoi() .OR. !String.IsNullOrEmpty(parser:Error)
            RETURN NULL
        ENDIF
        RETURN expression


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
            IF expanded:Length > 1048576
                THROW Error{"SQL macro expansion is too large"}
            ENDIF
            command := expanded:ToString()
        NEXT
        THROW Error{"Recursive SQL macro expansion"}

    INTERNAL METHOD ParseCommandName(name OUT STRING) AS LOGIC
        RETURN SELF:ParseTableName(OUT name) .AND. SELF:Eos()

    PRIVATE METHOD ParseIdentifierName(name OUT STRING) AS LOGIC
        IF SELF:Matches(XTokenType.ID)
            name := SELF:ConsumeAndGetText()
            RETURN TRUE
        ENDIF
        IF SELF:Matches(XTokenType.LPAREN) .AND. SELF:ParseTableName(OUT name)
            VAR tokens := XSqlLexer{name}:AllTokens()
            IF tokens:Count == 1 .AND. tokens[0]:Type == XTokenType.ID .AND. tokens[0]:Text == name
                RETURN TRUE
            ENDIF
        ELSE
            name := NULL
        ENDIF
        SELF:SetError("Expected a single SQL identifier")
        RETURN FALSE

    PRIVATE METHOD TokensAsString(tokens AS IList<XToken>, lAddTrivia := TRUE AS LOGIC) AS STRING
        LOCAL sb AS StringBuilder
        IF (tokens == NULL .or. tokens:Count == 0)
            RETURN ""
        ENDIF
        sb := StringBuilder{}

        FOREACH t AS XToken IN tokens
            IF t:HasTrivia .AND. lAddTrivia
                sb:Append(t:Leadingws)
            ENDIF
            sb:Append(t:Text)
        NEXT
        RETURN sb:ToString():Trim()


    METHOD ParseConstraints(token AS XToken, table AS FoxCreateTableContext) AS LOGIC
        // Consume table-level PRIMARY KEY / UNIQUE / FOREIGN KEY / REFERENCES
        // constraints cleanly so ParseCreateCursorTable always advances.
        LOCAL primary := SELF:Expect(XTokenType.PRIMARY) AS LOGIC
        IF primary .OR. SELF:Expect(XTokenType.UNIQUE)
            IF primary .AND. !SELF:Expect(XTokenType.KEY)
                SELF:SetError("Expected KEY after PRIMARY", SELF:Lt1)
                RETURN FALSE
            ENDIF
            VAR keyExpr := SELF:ParseExpressionContext()
            IF keyExpr == NULL
                SELF:SetError("Expected key expression after PRIMARY KEY", SELF:Lt1)
                RETURN FALSE
            ENDIF
            VAR key := FoxKeyContext{}
            key:Expression := keyExpr:ToString():Trim()
            key:Primary := primary
            IF SELF:TryPromote(OUT VAR _, XTokenType.TAG)
                IF !SELF:ExpectAndGet(XTokenType.ID, OUT VAR tag)
                    SELF:SetError("Expected tag name after TAG", SELF:Lt1)
                    RETURN FALSE
                ENDIF
                key:Tag := tag:Text
            ENDIF
            IF !SELF:ParseKeyCollation(OUT VAR collation)
                RETURN FALSE
            ENDIF
            key:Collation := collation
            table:Keys:Add(key)
            RETURN TRUE
        ELSEIF SELF:Expect(XTokenType.FOREIGN)
            IF !SELF:Expect(XTokenType.KEY)
                SELF:SetError("Expected KEY after FOREIGN", SELF:Lt1)
                RETURN FALSE
            ENDIF
            VAR fkExpr := SELF:ParseExpressionContext()
            IF fkExpr == NULL
                SELF:SetError("Expected key expression after FOREIGN KEY", SELF:Lt1)
                RETURN FALSE
            ENDIF
            IF SELF:TryPromote(OUT VAR _, XTokenType.TAG)
                IF !SELF:ExpectAndGet(XTokenType.ID, OUT VAR _)
                    SELF:SetError("Expected tag name after TAG", SELF:Lt1)
                    RETURN FALSE
                ENDIF
            ENDIF
            IF SELF:Matches(XTokenType.ID) .AND. SELF:Lt1:Text:Equals("NODUP", StringComparison.OrdinalIgnoreCase)
                SELF:Consume()
            ENDIF
            IF SELF:Expect(XTokenType.COLLATE)
                IF SELF:Eoi() .OR. SELF:Matches(XTokenType.COMMA) .OR. SELF:Matches(XTokenType.RPAREN)
                    SELF:SetError("Expected collation name after COLLATE", SELF:Lt1)
                    RETURN FALSE
                ENDIF
                SELF:Consume()
            ENDIF
            IF !SELF:Expect(XTokenType.REFERENCES)
                SELF:SetError("Expected REFERENCES in FOREIGN KEY constraint", SELF:Lt1)
                RETURN FALSE
            ENDIF
            IF !SELF:ParseTableName(OUT VAR _)
                SELF:SetError("Expected referenced table name after REFERENCES", SELF:Lt1)
                RETURN FALSE
            ENDIF
            IF SELF:TryPromote(OUT VAR _, XTokenType.TAG)
                IF !SELF:ExpectAndGet(XTokenType.ID, OUT VAR _)
                    SELF:SetError("Expected tag name after REFERENCES TAG", SELF:Lt1)
                    RETURN FALSE
                ENDIF
            ENDIF
            RETURN TRUE
        ELSEIF SELF:Expect(XTokenType.REFERENCES)
            IF !SELF:ParseTableName(OUT VAR _)
                SELF:SetError("Expected referenced table name after REFERENCES", SELF:Lt1)
                RETURN FALSE
            ENDIF
            IF SELF:TryPromote(OUT VAR _, XTokenType.TAG)
                IF !SELF:ExpectAndGet(XTokenType.ID, OUT VAR _)
                    SELF:SetError("Expected tag name after REFERENCES TAG", SELF:Lt1)
                    RETURN FALSE
                ENDIF
            ENDIF
            RETURN TRUE
        ENDIF
        SELF:SetError("Unsupported table constraint in CREATE TABLE", token)
        RETURN FALSE

    PRIVATE METHOD ParseKeyCollation(collation OUT STRING) AS LOGIC
        collation := NULL
        IF SELF:Expect(XTokenType.COLLATE)
            IF SELF:Eoi() .OR. SELF:Matches(XTokenType.COMMA) .OR. SELF:Matches(XTokenType.RPAREN)
                SELF:SetError("Expected collation name after COLLATE", SELF:Lt1)
                RETURN FALSE
            ENDIF
            collation := SELF:ConsumeAndGet():Text:Trim(e"\"'":ToCharArray())
        ENDIF
        RETURN TRUE

    PRIVATE METHOD ParseAutoIncrementInteger(value OUT LONG) AS LOGIC
        LOCAL signText := "" AS STRING
        IF SELF:Matches(XTokenType.PLUS) .OR. SELF:Matches(XTokenType.MINUS)
            signText := SELF:ConsumeAndGet():Text
        ENDIF
        value := 0
        RETURN SELF:ExpectAndGet(XTokenType.NUMERIC_CONST, OUT VAR number) .AND. ;
            Int32.TryParse(signText + number:Text, System.Globalization.NumberStyles.AllowLeadingSign, ;
                System.Globalization.CultureInfo.InvariantCulture, OUT value)

    #region Worker Methods
    METHOD ParseAlterTable() AS FoxAlterTableContext
        /*
        3 MOdes:
        1 Add/Alter Column
        ALTER TABLE TableName1 ADD | ALTER [COLUMN] FieldName1
              FieldType [( nFieldWidth [, nPrecision])] [NULL | NOT NULL] [CHECK lExpression1 [ERROR cMessageText1]]
           [AUTOINC [NEXTVALUE NextValue [STEP StepValue]]] [DEFAULT eExpression1]
           [PRIMARY KEY | UNIQUE [COLLATE cCollateSequence]]
           [REFERENCES TableName2 [TAG TagName1]] [NOCPTRANS] [NOVALIDATE]

            2. Alternative modiffication of column
        ALTER TABLE TableName1 ALTER [COLUMN] FieldName2 [NULL | NOT NULL] [SET DEFAULT eExpression2]
           [SET CHECK lExpression2 [ERROR cMessageText2]] [ DROP DEFAULT ] [ DROP CHECK ] [ NOVALIDATE ]

            3. Drop Column or set Table properties
            ALTER TABLE TableName1 [DROP [COLUMN] FieldName3]
               [SET CHECK lExpression3 [ERRORcMessageText3]] [DROP CHECK]
               [ADD PRIMARY KEY eExpression3 [FOR lExpression4] TAG TagName2
               [COLLATE cCollateSequence]] [DROP PRIMARY KEY]
               [ADD UNIQUE eExpression4 [[FOR lExpression5] TAG TagName3
                  [COLLATE cCollateSequence]]] [DROP UNIQUE TAG TagName4]
               [ADD FOREIGN KEY [eExpression5] [FOR lExpression6] TAG TagName4
                  REFERENCES TableName4 [TAG TagName4][COLLATE cCollateSequence]
                  REFERENCES TableName2 [TAG TagName5]]
               [DROP FOREIGN KEY TAG TagName6 [SAVE]]
               [RENAME COLUMN FieldName4 TO FieldName5] [NOVALIDATE]

        */
        IF ! SELF:Expect(XTokenType.ALTER)
            SELF:SetError("Expected ALTER", SELF:Lt1 )
            return null
        ENDIF
        IF !SELF:Expect(XTokenType.TABLE)
            SELF:SetError("Expected TABLE", SELF:Lt1 )
            return null
        endif
        var table := FoxAlterTableContext{}
        IF !SELF:ParseTableName(OUT VAR alterName)
            SELF:SetError("Expected table name", SELF:Lt1 )
            RETURN null
        ENDIF
        table:Name := alterName
        IF SELF:TryPromote(OUT VAR _, XTokenType.ADD)
            IF !SELF:ParseAlterColumn(table, FoxAlterMode.AddColumn)
                table := NULL
            ENDIF
        ELSEIF SELF:Expect(XTokenType.ALTER)
            IF !SELF:ParseAlterColumn(table, FoxAlterMode.AlterColumn)
                table := NULL
            ENDIF
        ELSEIF SELF:Expect(XTokenType.DROP)
            table:Mode := FoxAlterMode.DropColumn
            SELF:TryPromote(OUT VAR _, XTokenType.COLUMN)
            table:ColumnInfo := FoxColumnContext{}
            IF SELF:ExpectAndGet(XTokenType.ID, OUT VAR dropId)
                table:ColumnInfo:Name := dropId:Text
            ELSE
                table := NULL
            ENDIF
        ELSE
            // This may be a modification of the table properties
            table:Mode := FoxAlterMode.AlterTable
            VAR tokens := List<XToken>{}
            DO WHILE ! SELF:Eos()
                tokens:Add(SELF:ConsumeAndGet())
            ENDDO
            table:TableRules := SELF:TokensAsString(tokens, TRUE)
        ENDIF

        RETURN table

    PRIVATE METHOD ParseAlterColumn(table AS FoxAlterTableContext, mode AS FoxAlterMode) AS LOGIC
        table:Mode := mode
        SELF:TryPromote(OUT VAR _, XTokenType.COLUMN)
        VAR cols := List<FoxColumnContext>{}
        IF SELF:ParseColumn(cols, TRUE)
            table:ColumnInfo := cols:First()
            RETURN TRUE
        ENDIF
        RETURN FALSE

    METHOD ParseCreateTable(table out FoxCreateTableContext) AS LOGIC
        return SELF:ParseCreateCursorTable(out table, TRUE)

    METHOD ParseCreateCursor(table out FoxCreateTableContext) AS LOGIC
        return SELF:ParseCreateCursorTable(out table, FALSE)

    PRIVATE METHOD ParseCreateCursorTable(table out FoxCreateTableContext, lTable as LOGIC) AS LOGIC
        /*
        CREATE CURSOR alias_name
        ...[CODEPAGE=nCodePage]
           (fname1 cFieldType [(nFieldWidth [, nPrecision])] [NULL | NOT NULL]
           [CHECK lExpression [ERROR cMessageText]]
           [AUTOINC [NEXTVALUE NextValue [STEP StepValue]]]
           [DEFAULT eExpression] [UNIQUE [COLLATE cCollateSequence]]
           [NOCPTRANS] [, fname2 ...])
           | FROM ARRAY ArrayName

        CREATE TABLE | DBF TableName1 [NAME LongTableName] [FREE]
            [CODEPAGE = nCodePage]
            ( FieldName1 FieldType [( nFieldWidth [, nPrecision] )] [NULL | NOT NULL]
            [CHECK lExpression1 [ERROR cMessageText1]]
            [AUTOINC [NEXTVALUE NextValue [STEP StepValue]]] [DEFAULT eExpression1]
            [PRIMARY KEY | UNIQUE [COLLATE cCollateSequence]]
            [REFERENCES TableName2 [TAG TagName1]] [NOCPTRANS]
            [, FieldName2 ... ]
            [, PRIMARY KEY eExpression2 TAG TagName2 |, UNIQUE eExpression3 TAG TagName3
            [COLLATE cCollateSequence]]
            [, FOREIGN KEY eExpression4 TAG TagName4 [NODUP]
            [COLLATE cCollateSequence]
            REFERENCES TableName3 [TAG TagName5]] [, CHECK lExpression2 [ERROR cMessageText2]] )
            | FROM ARRAY ArrayName

        */

        local nCP  as XToken

        table := FoxCreateTableContext{}
        table:IsCursor := !lTable
        IF ! SELF:Expect(XTokenType.CREATE)
            return FALSE
        ENDIF
        IF lTable .and. !SELF:Expect(XTokenType.TABLE)
            return FALSE
        endif
        IF !lTable .and. !SELF:Expect(XTokenType.CURSOR)
            return FALSE
        endif
        IF ! SELF:ParseTableName(out var tableName)
            RETURN FALSE
        ENDIF
        table:Name := tableName
        if lTable .and. SELF:TryPromote(OUT VAR _, XTokenType.NAME)
            IF !SELF:ParseTableName(OUT VAR cLongName)
                RETURN FALSE
            ENDIF
            table:LongName := cLongName
        ENDIF
        IF lTable .and. SELF:TryPromote(OUT VAR _, XTokenType.FREE)
            table:Free := TRUE
        ENDIF
        IF SELF:Expect(XTokenType.CODEPAGE)
            nCP := SELF:ConsumeAndGet()
            IF Int32.TryParse( nCP:Text, out var cp)
                table:CodePage := cp
            endif
        ENDIF
        IF SELF:Expect(XTokenType.LPAREN)
            // read fields
            var done := FALSE
            DO WHILE ! SELF:Matches(XTokenType.RPAREN) .and. ! SELF:Eoi() .and. ! done
                IF SELF:Matches(XTokenType.CHECK)
                    IF table:RuleExpression != NULL
                        SELF:SetError("Only one record CHECK rule is allowed", SELF:Lt1)
                        RETURN FALSE
                    ENDIF
                    SELF:Consume()
                    table:RuleExpression := SELF:ParseExpressionContext()
                    IF SELF:Expect(XTokenType.ERROR)
                        table:RuleText := SELF:ParseExpressionContext():ToString()
                    ENDIF
                    SELF:Expect(XTokenType.COMMA)
                    LOOP
                ENDIF
                IF SELF:Matches(XTokenType.PRIMARY) .OR. SELF:Matches(XTokenType.UNIQUE)
                    IF !SELF:ParseConstraints(SELF:Lt1, table)
                        RETURN FALSE
                    ENDIF
                    SELF:Expect(XTokenType.COMMA)
                    LOOP
                ENDIF
                if lTable
                    var Lt := SELF:Lt1
                    switch La1
                    case XTokenType.FOREIGN
                    case XTokenType.PRIMARY
                    case XTokenType.UNIQUE
                    case XTokenType.REFERENCES
                        IF ! SELF:ParseConstraints(Lt, table)
                            RETURN FALSE
                        ENDIF
                        SELF:Expect(XTokenType.COMMA)
                    case XTokenType.ID
                        IF ! SELF:ParseColumn(table:Columns,  lTable)
                            RETURN FALSE
                        ENDIF
                        IF SELF:Expect(XTokenType.COMMA)
                            // Another column
                            LOOP
                        endif
                    case XTokenType.RPAREN
                        done := true
                    case XTokenType.COMMA
                        SELF:Consume()
                    otherwise
                        SELF:SetError("Unexpected token in CREATE TABLE column list", SELF:Lt1)
                        RETURN FALSE
                    end switch
                else
                    IF ! SELF:ParseColumn( table:Columns, lTable)
                        RETURN FALSE
                    ENDIF
                    IF SELF:Expect(XTokenType.COMMA)
                        // Another column
                        LOOP
                    endif
                endif
            ENDDO
            SELF:Expect(XTokenType.RPAREN)
        ENDIF
        IF SELF:Expect(XTokenType.FROM)
            IF SELF:TryPromote(OUT VAR _, XTokenType.ARRAY)
                table:ArrayName := SELF:ConsumeAndGet():Text
            ENDIF
        ENDIF
        // Deduplicate physical DBF field names that collide after 10-char truncation.
        // VFP strategy: keep the first occurrence as-is, rename subsequent collisions
        // by shortening the base and appending a numeric suffix (e.g. CustomerA0, CustomerA1).
        LOCAL usedNames AS HashSet<STRING>
        usedNames := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        foreach var col in table:Columns
            IF ! usedNames:Add(col:Name)
                // Name already taken — find a unique suffixed alternative
                LOCAL suffix AS INT
                LOCAL candidate AS STRING
                suffix := 0
                DO WHILE TRUE
                    LOCAL sfxStr AS STRING
                    sfxStr := suffix:ToString()
                    LOCAL prefixLen := Math.Min(col:Name:Length, Math.Max(0, 10 - sfxStr:Length)) AS INT
                    candidate := col:Name:Substring(0, prefixLen) + sfxStr
                    IF ! usedNames:Contains(candidate)
                        EXIT
                    ENDIF
                    suffix += 1
                ENDDO
                col:Name := candidate
                usedNames:Add(candidate)
            ENDIF
        next
        foreach var column in table:Columns
            IF column:IsAutoIncrement .AND. (column:FieldType != DbFieldType.Integer .OR. column:IsNullable)
                SELF:SetError("AUTOINC requires a nonnullable integer column")
                RETURN FALSE
            ENDIF
            column:Table := table
        next

        RETURN TRUE

    METHOD ParseTableName( name OUT STRING) AS LOGIC
        name := ""
        IF SELF:ExpectAndGet(XTokenType.ID, out var id)
            name := id:Text
            if (name:StartsWith(e"\"") .and. name:EndsWith(e"\""))
                name := name:Substring(1, name:Length - 2)
            ENDIF
            RETURN TRUE
        ENDIF
        IF SELF:ExpectAndGet(XTokenType.STRING_CONST, out var str)
            name := str:Text
            IF name:Length >= 2 .AND. name:StartsWith("'") .AND. name:EndsWith("'")
                name := name:Substring(1, name:Length - 2):Replace("''", "'")
            ENDIF
            RETURN TRUE
        ENDIF
        IF SELF:ExpectAndGet(XTokenType.LPAREN, OUT VAR opening)
            VAR tokens := List<XToken>{}
            LOCAL depth := 1 AS INT
            DO WHILE !SELF:Eos()
                VAR token := SELF:ConsumeAndGet()
                IF token:Type == XTokenType.LPAREN
                    depth++
                ELSEIF token:Type == XTokenType.RPAREN
                    depth--
                    IF depth == 0
                        IF tokens:Count > 0
                            VAR expression := MCompile(SELF:TokensAsString(tokens, TRUE))
                            IF expression != NULL
                                VAR value := expression:Eval()
                                IF IsString(value) .AND. !String.IsNullOrWhiteSpace((STRING)value)
                                    name := (STRING)value
                                    RETURN TRUE
                                ENDIF
                            ENDIF
                        ENDIF
                        SELF:SetError("SQL name requires a character expression", opening)
                        RETURN FALSE
                    ENDIF
                ENDIF
                tokens:Add(token)
            ENDDO
            SELF:SetError("Expected ')' after SQL name expression", opening)
            RETURN FALSE
        ENDIF
        SELF:SetError("Expected TableName", SELF:Lt1 )
        RETURN FALSE


    METHOD ParseColumn(oColumns as List<FoxColumnContext>, lTable as LOGIC) AS LOGIC
        local lOk := FALSE as logic
        var sqlField := FoxColumnContext{}
        oColumns:Add(sqlField)
        IF !SELF:ExpectAndGet(XTokenType.ID, OUT VAR name)
            SELF:SetError("Expected Column Name", SELF:Lt1 )
            RETURN FALSE
        ENDIF
        // Preserve the full identifier as the long name (DBC OBJECTNAME / alias).
        // The physical DBF field name is limited to 10 characters by the VFP spec.
        sqlField:Alias   := name:Text
        sqlField:Caption := name:Text
        IF name:Text:Length > 10
            sqlField:Name := name:Text:Substring(0, 10)
        ELSE
            sqlField:Name := name:Text
        ENDIF
        IF !SELF:ExpectAndGet(XTokenType.ID, OUT VAR oType)
            SELF:SetError("Expected Column Type", SELF:Lt1 )
            RETURN FALSE
        ENDIF
        IF SELF:Expect(XTokenType.LPAREN)
            var len := SELF:ConsumeAndGet()
            if Int32.TryParse(len:Text, out var nLen)
                sqlField:Length := nLen
            else
                SELF:SetError("Expected Length" ,len)
                RETURN FALSE
            endif
            IF SELF:Expect(XTokenType.COMMA)
                var dec := SELF:ConsumeAndGet()
                if Int32.TryParse(dec:Text, out var nDec)
                    sqlField:Decimals := nDec
                else
                    SELF:SetError("Expected Decimals", dec)
                    RETURN FALSE
                endif
            ENDIF
            IF ! SELF:Expect(XTokenType.RPAREN)
                SELF:SetError("Expected ')'")
                return FALSE
            ENDIF
        ENDIF
        LOCAL done := FALSE AS LOGIC
        lOk := TRUE
        DO WHILE !done .and. ! SELF:Eoi() .and. SELF:La1 != XTokenType.RPAREN .and. SELF:La1 != XTokenType.COMMA
            SWITCH SELF:La1
            CASE XTokenType.PRIMARY WHEN SELF:La2 == XTokenType.KEY
                // This is only supported when part of a DBC
                SELF:Consume()
                SELF:Consume()
                sqlField:PrimaryKey := TRUE
                IF !SELF:ParseKeyCollation(OUT VAR primaryCollation)
                    RETURN FALSE
                ENDIF
                sqlField:KeyCollation := primaryCollation
            CASE XTokenType.NOT WHEN SELF:La2 == XTokenType.NULL
                SELF:Consume()
                SELF:Consume()
                sqlField:Flags &= _NOT(DBFFieldFlags.Nullable)
            CASE XTokenType.NULL
                SELF:Consume()
                sqlField:Flags |= DBFFieldFlags.Nullable
            CASE XTokenType.CHECK
                SELF:Consume()
                // Only when in DBC
                sqlField:RuleExpression := SELF:ParseExpressionContext():ToString()
                IF SELF:Expect(XTokenType.ERROR)
                    sqlField:RuleText := SELF:ParseExpressionContext():ToString()
                endif
                LOOP
            CASE XTokenType.AUTOINC
                IF sqlField:IsAutoIncrement
                    SELF:SetError("Duplicate AUTOINC clause")
                    RETURN FALSE
                ENDIF
                SELF:Consume()
                sqlField:Flags |= DBFFieldFlags.AutoIncrement
                sqlField:NextValue := 1
                sqlField:StepValue := 1
                IF SELF:TryPromote(OUT VAR _, XTokenType.NEXTVALUE)
                    IF SELF:ParseAutoIncrementInteger(OUT VAR nextval) .AND. nextval != Int32.MinValue
                        sqlField:NextValue := nextval
                    ELSE
                        SELF:SetError("Expected NextValue")
                        RETURN FALSE
                    endif
                    IF SELF:TryPromote(OUT VAR _, XTokenType.STEP)
                        IF SELF:ParseAutoIncrementInteger(OUT VAR stepval) .AND. stepval >= 1 .AND. stepval <= Byte.MaxValue
                            sqlField:StepValue := stepval
                        ELSE
                            SELF:SetError("Expected StepValue")
                            RETURN FALSE
                        endif
                    ENDIF
                ENDIF
            CASE XTokenType.DEFAULT
                SELF:Consume()
                sqlField:DefaultValue := SELF:ParseExpressionContext():ToString()
            CASE XTokenType.UNIQUE
                // This should create a unique index on the column
                SELF:Consume()
                sqlField:IsUnique := TRUE
                IF !SELF:ParseKeyCollation(OUT VAR uniqueCollation)
                    RETURN FALSE
                ENDIF
                sqlField:KeyCollation := uniqueCollation
            CASE XTokenType.REFERENCES WHEN lTable
                SELF:Consume()
                if SELF:ExpectAndGet(XTokenType.ID, out var foreignTable)
                    sqlField:Foreign := foreignTable:Text
                    IF SELF:TryPromote(OUT VAR _, XTokenType.TAG)
                        if SELF:ExpectAndGet(XTokenType.ID, out var foreignTag)
                            sqlField:ForeignTag := foreignTag:Text
                        else
                            SELF:SetError("Expected TagName")
                            return false
                        endif
                    ENDIF
                else
                    SELF:SetError("Expected Foreign TableName")
                    return false
                endif
            CASE XTokenType.NOCPTRANS
                SELF:Consume()
                sqlField:Flags |= DBFFieldFlags.Binary
            OTHERWISE
                SELF:SetError("Unexpected token ", SELF:Lt1)
                lOk := FALSE
                done := TRUE
            END SWITCH
        ENDDO
        if lOk
            sqlField:FieldType := XSharp.RDD.Support.RddFieldInfo.FindType(oType:Text)
            sqlField:Validate()
        endif
        return lOk

    METHOD ParseDeleteStatement(stmt out FoxDeleteContext) AS LOGIC
        /*
        DELETE [Target] FROM [FORCE] Table_List [, Table_List ...]
           [WHERE FilterCondition1 [AND | OR FilterCondition2 ...]]
        */
        stmt := FoxDeleteContext{}
        IF !SELF:Expect(XTokenType.DELETE)
            RETURN FALSE
        ENDIF
        IF SELF:Matches(XTokenType.ID, XTokenType.STRING_CONST, XTokenType.LPAREN)
            IF SELF:ParseTableName(OUT VAR sName)
                stmt:TableList:Add(sName)
            ELSE
                SELF:SetError("Unexpected token ", SELF:Lt1)
                RETURN FALSE
            ENDIF

            stmt:TableName := sName
        ENDIF
        IF SELF:Expect(XTokenType.FROM)
            IF SELF:TryPromote(OUT VAR _, XTokenType.FORCE)
                stmt:IsForce := TRUE
            ENDIF
            VAR fromCtx := FoxSelectContext{}
            fromCtx:IsForce := stmt:IsForce
            LOCAL sourceIndex := 0 AS INT
            REPEAT
                IF !SELF:ParseSelectTableSource(IIF(sourceIndex == 0, "FROM", "comma"), TRUE, FALSE, ;
                                                OUT VAR sourceName, OUT VAR sourceAlias, OUT VAR derivedQuery, OUT VAR _)
                    RETURN FALSE
                ENDIF
                IF sourceAlias != NULL .AND. fromCtx:TableAliases:ContainsKey(sourceAlias)
                    SELF:SetError("Duplicate table alias: " + sourceAlias)
                    RETURN FALSE
                ENDIF
                IF SELF:IsSelectExplicitJoinStart()
                    SELF:SetError("DELETE requires comma-separated sources")
                    RETURN FALSE
                ENDIF
                SELF:AddSelectTableSource(fromCtx, sourceName, sourceAlias, derivedQuery, NULL)
                IF sourceIndex > 0
                    VAR commaJoin := FoxSelectJoinContext{}
                    commaJoin:Kind := FoxSelectJoinKind.Cross
                    commaJoin:IsCommaSource := TRUE
                    commaJoin:TableName := fromCtx:TableList[sourceIndex]
                    commaJoin:Alias := fromCtx:SourceAliases[sourceIndex]
                    fromCtx:Joins:Add(commaJoin)
                ENDIF
                stmt:TableList:Add(sourceName)
                sourceIndex++
            UNTIL !SELF:Expect(XTokenType.COMMA)
            stmt:FromContext := fromCtx
        ELSEIF SELF:Expect(XTokenType.JOIN)
            DO WHILE SELF:Matches(XTokenType.ID)
                IF SELF:ParseTableName(OUT VAR sName)
                    stmt:TableList:Add(sName)
                ELSE
                    SELF:SetError("Unexpected token ", SELF:Lt1)
                    RETURN FALSE
                ENDIF
                stmt:JoinList:Add(sName)
                SELF:Expect(XTokenType.COMMA)
            ENDDO
        ELSE
            SELF:SetError("Expected FROM or JOIN")
            RETURN FALSE
        ENDIF
        IF SELF:Expect(XTokenType.WHERE)
            stmt:WhereClause := SELF:ParseExpressionContext()
            IF stmt:WhereClause == NULL
                SELF:SetError("Expected DELETE WHERE expression")
                RETURN FALSE
            ENDIF
        ENDIF
        IF SELF:Eos() .OR. SELF:Eoi()
            RETURN TRUE
        ELSE
            SELF:SetError("Expected Where clause or EOS")
            RETURN FALSE
        ENDIF

    METHOD ParseCreateViewStatement(stmt OUT FoxCreateViewContext) AS LOGIC
        stmt := FoxCreateViewContext{}
        IF !SELF:Expect(XTokenType.CREATE)
            SELF:SetError("Expected CREATE", SELF:Lt1)
            RETURN FALSE
        ENDIF
        IF SELF:Matches(XTokenType.ID) .AND. ;
           SELF:Lt1:Text:Equals("SQL", StringComparison.OrdinalIgnoreCase)
            SELF:Consume()
        ENDIF
        IF !SELF:Expect(XTokenType.VIEW)
            SELF:SetError("Expected VIEW", SELF:Lt1)
            RETURN FALSE
        ENDIF
        IF !SELF:ParseIdentifierName(OUT VAR viewName)
            SELF:SetError("Expected view name", SELF:Lt1)
            RETURN FALSE
        ENDIF
        stmt:Name := viewName

        DO WHILE !SELF:Eoi() .AND. !SELF:Eos() .AND. !SELF:Matches(XTokenType.AS)
            VAR optionToken := SELF:ConsumeAndGet()
            IF optionToken:Type == XTokenType.ID .AND. ;
               (optionToken:Text:Equals("REMOTE", StringComparison.OrdinalIgnoreCase) .OR. ;
                optionToken:Text:Equals("CONNECTION", StringComparison.OrdinalIgnoreCase) .OR. ;
                optionToken:Text:Equals("SHARE", StringComparison.OrdinalIgnoreCase))
                stmt:HasUnsupportedRemoteOptions := TRUE
            ENDIF
        ENDDO

        IF !SELF:Expect(XTokenType.AS)
            SELF:SetError("Expected AS before view SELECT definition", SELF:Lt1)
            RETURN FALSE
        ENDIF
        IF !SELF:Matches(XTokenType.SELECT)
            SELF:SetError("Expected SELECT after AS in CREATE VIEW", SELF:Lt1)
            RETURN FALSE
        ENDIF

        VAR selectTokens := List<XToken>{}
        DO WHILE !SELF:Eoi() .AND. !SELF:Eos()
            selectTokens:Add(SELF:ConsumeAndGet())
        ENDDO
        stmt:SelectSql := SELF:TokensAsString(selectTokens, TRUE)

        IF !stmt:HasUnsupportedRemoteOptions
            VAR selectParser := SQLParser{XTokenList{selectTokens}}
            IF !selectParser:ParseSelectStatementCore(OUT VAR selectContext, FALSE)
                SELF:SetError("Invalid SELECT in CREATE VIEW: " + selectParser:Error)
                RETURN FALSE
            ENDIF
            stmt:SelectContext := selectContext
        ENDIF
        RETURN TRUE

    METHOD ParseUpdateStatement(stmt out FoxUpdateContext) AS LOGIC
        /*
            UPDATE Target
               SET Column_Name1 = eExpression1 [, Column_Name2 = eExpression2 ...]
               [FROM [FORCE] Table_List_Item [[, ...] | [JOIN [ Table_List_Item]]]
                WHERE FilterCondition1 [AND | OR FilterCondition2 ...]

            Table_List_Item can have the following syntaxes:
            [DatabaseName!]Table [[AS] Local_Alias]
            DatabaseName! specifies the name of a database containing the table if the table
            is in a noncurrent database. If the table is in a noncurrent database, you must include
            the name of database. Use an exclamation point (!) as a delimiter immediately following
            the database name and preceding the table name.
            Table specifies the name of the table or cursor you want to update data from.
            If no table is open, Visual FoxPro displays the Open dialog box so you can specify the file location.
            After the table opens, it remains open when the query is complete.
            Local_Alias specifies a temporary name for the table specified in Table.
            If you specify a local alias, you must use the local alias instead of the table name in the UPDATE statement. The alias can represent a table or a cursor.

            JOIN provides the capability for specifying one or more secondary tables.
            There is no hard coded limit on the number of tables, aliases, or JOIN clauses per UPDATE statement.
            (Subquery) AS Subquery_Alias

            A subquery specifies a SELECT statement within another SELECT statement. For more information about subqueries in SELECT statements, see the FROM clause in SELECT - SQL Command.



        */
            stmt := FoxUpdateContext{}
            IF ! SELF:Expect(XTokenType.UPDATE)
                SELF:SetError("Expected UPDATE")
                return FALSE
            ENDIF
            IF !SELF:ParseTableName( OUT VAR tableName)
                SELF:SetError("Unexpected token ", SELF:Lt1)
                RETURN FALSE
            ENDIF

            stmt:TableName := tableName
            IF ! SELF:Expect(XTokenType.SET)
                SELF:SetError("Expected SET")
                return FALSE
            ENDIF
            IF ! SELF:Matches(XTokenType.ID)
                SELF:SetError("Expected ID")
                RETURN FALSE
            ENDIF
            do while SELF:Matches(XTokenType.ID)
                var column := SELF:ConsumeAndGetText()
                IF ! SELF:Expect(XTokenType.EQ)
                    SELF:SetError("Expected '='")
                    RETURN FALSE
                ENDIF
                var expr := SELF:ParseExpressionContext()
                stmt:ColumnList:Add(column)
                stmt:ValueList:Add(expr)
                IF ! SELF:Expect(XTokenType.COMMA)
                    // End of list
                    EXIT
                ENDIF
                IF !SELF:Matches(XTokenType.ID)
                    SELF:SetError("Expected UPDATE assignment after comma")
                    RETURN FALSE
                ENDIF
            enddo
            IF SELF:Expect(XTokenType.FROM)
                IF SELF:TryPromote(OUT VAR _, XTokenType.FORCE)
                    stmt:IsForce := TRUE
                ENDIF
                stmt:FromContext := FoxSelectContext{}
                stmt:FromContext:IsForce := stmt:IsForce
                IF !SELF:ParseSelectFromClause(stmt:FromContext, FALSE)
                    RETURN FALSE
                ENDIF
            ENDIF
            IF SELF:Expect(XTokenType.WHERE)
                stmt:WhereClause := SELF:ParseExpressionContext()
            ENDIF
            IF !SELF:Eoi() .AND. !SELF:Eos()
                SELF:SetError("Unexpected token after UPDATE")
                RETURN FALSE
            ENDIF
            RETURN TRUE

    METHOD ParseSelectStatement(stmt OUT FoxSelectContext) AS LOGIC
        RETURN SELF:ParseSelectStatementCore(OUT stmt, TRUE)

    PRIVATE METHOD ParseSelectStatementCore(stmt OUT FoxSelectContext, flexibleInto AS LOGIC) AS LOGIC
        IF !SELF:ParseSelectQueryBody(OUT stmt, flexibleInto) .OR. !SELF:ParseSelectDestination(stmt)
            RETURN FALSE
        ENDIF
        IF !SELF:Eos()
            SELF:SetError("Unexpected token after SELECT statement")
            RETURN FALSE
        ENDIF
        RETURN TRUE

    PRIVATE METHOD ParseSelectDestination(stmt AS FoxSelectContext) AS LOGIC
        IF !SELF:RejectUnsupportedSelectOutputOption()
            RETURN FALSE
        ENDIF
        IF SELF:Matches(XTokenType.INTO) .AND. ;
           (!String.IsNullOrEmpty(stmt:TargetCursor) .OR. !String.IsNullOrEmpty(stmt:TargetArray) .OR. ;
            !String.IsNullOrEmpty(stmt:TargetTable))
            SELF:SetError("SELECT can specify only one INTO destination", SELF:Lt1)
            RETURN FALSE
        ENDIF
        IF SELF:Expect(XTokenType.INTO)
            IF SELF:Expect(XTokenType.CURSOR)
                IF !SELF:ParseIdentifierName(OUT VAR cursorName)
                    RETURN FALSE
                ENDIF
                stmt:TargetCursor := cursorName
                DO WHILE TRUE
                    IF SELF:TryPromote(OUT VAR _, XTokenType.NOFILTER)
                        stmt:TargetCursorNoFilter := TRUE
                    ELSEIF SELF:TryPromote(OUT VAR _, XTokenType.READWRITE)
                        stmt:TargetCursorReadWrite := TRUE
                    ELSE
                        EXIT
                    ENDIF
                ENDDO
            ELSEIF SELF:TryPromote(OUT VAR _, XTokenType.ARRAY)
                IF !SELF:ParseIdentifierName(OUT VAR arrayName)
                    RETURN FALSE
                ENDIF
                stmt:TargetArray := arrayName
            ELSEIF SELF:Expect(XTokenType.TABLE) .OR. SELF:TryPromote(OUT VAR _, XTokenType.DBF)
                IF !SELF:ParseTableName(OUT VAR targetTable)
                    SELF:SetError("Expected table name after INTO TABLE/DBF")
                    RETURN FALSE
                ENDIF
                stmt:TargetTable := targetTable
                IF SELF:TryPromote(OUT VAR _, XTokenType.DATABASE)
                    IF !SELF:ParseTableName(OUT VAR targetDatabase)
                        SELF:SetError("Expected database name after DATABASE")
                        RETURN FALSE
                    ENDIF
                    stmt:TargetDatabase := targetDatabase
                    IF SELF:TryPromote(OUT VAR _, XTokenType.NAME)
                        IF !SELF:ParseTableName(OUT VAR targetTableLongName)
                            SELF:SetError("Expected long table name after NAME")
                            RETURN FALSE
                        ENDIF
                        stmt:TargetTableLongName := targetTableLongName
                    ENDIF
                ELSEIF SELF:IdentifierTokenType(1, XTokenType.NAME) == XTokenType.NAME
                    SELF:SetError("INTO TABLE NAME requires a DATABASE clause", SELF:Lt1)
                    RETURN FALSE
                ENDIF
            ELSE
                SELF:SetError("Expected CURSOR, ARRAY, TABLE, or DBF after INTO")
                RETURN FALSE
            ENDIF
        ENDIF
        RETURN SELF:RejectUnsupportedSelectOutputOption()

    PRIVATE METHOD ParseSelectDestinationOrReject(stmt AS FoxSelectContext, flexibleInto AS LOGIC) AS LOGIC
        IF flexibleInto
            RETURN SELF:ParseSelectDestination(stmt)
        ENDIF
        RETURN SELF:RejectUnsupportedSelectOutputOption()

    PRIVATE METHOD IsUnsupportedSelectDisplayOptionToken(token AS XToken) AS LOGIC
        IF token == NULL .OR. token:Type != XTokenType.ID
            RETURN FALSE
        ENDIF
        VAR text := token:Text
        RETURN String.Equals(text, "PREFERENCE", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(text, "NOCONSOLE", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(text, "PLAIN", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(text, "NOWAIT", StringComparison.OrdinalIgnoreCase)

    PRIVATE METHOD RejectUnsupportedSelectOutputOption() AS LOGIC
        IF SELF:Matches(XTokenType.TO)
            VAR targetToken := SELF:Lt2
            IF targetToken != NULL .AND. targetToken:Type == XTokenType.ID .AND. ;
               (String.Equals(targetToken:Text, "FILE", StringComparison.OrdinalIgnoreCase) .OR. ;
                String.Equals(targetToken:Text, "PRINTER", StringComparison.OrdinalIgnoreCase) .OR. ;
                String.Equals(targetToken:Text, "SCREEN", StringComparison.OrdinalIgnoreCase))
                SELF:SetError("SELECT TO " + targetToken:Text:ToUpperInvariant() + " is not supported", SELF:Lt1)
            ELSE
                SELF:SetError("SELECT TO output clauses are not supported", SELF:Lt1)
            ENDIF
            RETURN FALSE
        ENDIF
        IF SELF:IsUnsupportedSelectDisplayOptionToken(SELF:Lt1)
            SELF:SetError("SELECT " + SELF:Lt1:Text:ToUpperInvariant() + " option is not supported", SELF:Lt1)
            RETURN FALSE
        ENDIF
        RETURN TRUE

    PRIVATE METHOD ParseSelectQueryBody(stmt OUT FoxSelectContext, flexibleInto := FALSE AS LOGIC) AS LOGIC
        stmt := FoxSelectContext{}
        IF !SELF:ParseSelectBranch(OUT stmt, flexibleInto)
            RETURN FALSE
        ENDIF

        DO WHILE SELF:Expect(XTokenType.UNION)
            LOCAL unionAll := FALSE AS LOGIC
            IF SELF:TryPromote(OUT VAR _, XTokenType.ALL)
                unionAll := TRUE
            ELSE
                SELF:Expect(XTokenType.DISTINCT)
            ENDIF
            IF !SELF:Matches(XTokenType.SELECT)
                SELF:SetError("Expected SELECT after UNION")
                RETURN FALSE
            ENDIF

            IF !SELF:ParseSelectBranch(OUT VAR branch)
                RETURN FALSE
            ENDIF
            stmt:UnionAll:Add(unionAll)
            stmt:UnionBranches:Add(branch)
        ENDDO

        IF !SELF:ParseSelectDestinationOrReject(stmt, flexibleInto)
            RETURN FALSE
        ENDIF

        // VFP places one ORDER BY clause after the UNION chain.
        IF SELF:Expect(XTokenType.ORDER) .AND. SELF:Expect(XTokenType.BY)
            DO WHILE TRUE
                SELF:_parsingOrderBy := TRUE
                VAR orderExpression := SELF:ParseExpressionContext()
                SELF:_parsingOrderBy := FALSE
                LOCAL descending := SELF:Expect(XTokenType.DESC) AS LOGIC
                IF !descending
                    SELF:Expect(XTokenType.ASC)
                ENDIF
                stmt:OrderByClause:Add(FoxOrderByItem{orderExpression, descending})
                IF !SELF:Expect(XTokenType.COMMA)
                    EXIT
                ENDIF
            ENDDO
        ENDIF
        IF !flexibleInto .AND. !SELF:RejectUnsupportedSelectOutputOption()
            RETURN FALSE
        ENDIF
        RETURN TRUE

    PRIVATE METHOD ParseSelectBranch(stmt OUT FoxSelectContext, flexibleInto := FALSE AS LOGIC) AS LOGIC
        /*
        SELECT [ALL | DISTINCT] [TOP nExpr [PERCENT]] select_list
           FROM [FORCE] table_list [WITH (NOLOCK)]
           [WHERE condition]
           [GROUP BY group_list]
           [HAVING condition]
        */
        stmt := FoxSelectContext{}
        IF ! SELF:Expect(XTokenType.SELECT)
            RETURN FALSE
        ENDIF

        // Check for DISTINCT or ALL
        IF SELF:Expect(XTokenType.DISTINCT)
            stmt:IsDistinct := TRUE
        ELSE
            SELF:TryPromote(OUT VAR _, XTokenType.ALL)
        ENDIF

        // Check for TOP clause (literal, variable, or parenthesized expression + optional PERCENT)
        IF SELF:Expect(XTokenType.TOP)
            TRY
                stmt:TopExpression := SELF:ParseUnaryArithmeticExpression()
            CATCH e AS Exception
                SELF:SetError("Expected numeric expression after TOP: " + e:Message, SELF:Lt1)
                RETURN FALSE
            END TRY
            stmt:TopCount := stmt:TopExpression:ToString():Trim()
            IF SELF:TryPromote(OUT VAR _, XTokenType.PERCENT)
                stmt:TopPercent := TRUE
            ENDIF
        ENDIF

        IF !SELF:ParseSelectList(stmt) .OR. !SELF:ParseSelectDestinationOrReject(stmt, flexibleInto)
            RETURN FALSE
        ENDIF

        IF ! SELF:Expect(XTokenType.FROM)
            SELF:SetError("Expected FROM clause")
            RETURN FALSE
        ENDIF
        IF SELF:TryPromote(OUT VAR _, XTokenType.FORCE)
            stmt:IsForce := TRUE
        ENDIF

        IF !SELF:ParseSelectFromClause(stmt, TRUE)
            RETURN FALSE
        ENDIF
        IF !SELF:ParseSelectPostFromClauses(stmt, flexibleInto)
            RETURN FALSE
        ENDIF
        RETURN TRUE

    PRIVATE METHOD ParseSelectList(stmt AS FoxSelectContext) AS LOGIC
        IF SELF:Matches(XTokenType.INTO)
            SELF:SetError("Expected SELECT projection before INTO", SELF:Lt1)
            RETURN FALSE
        ENDIF
        IF SELF:Matches(XTokenType.TO)
            RETURN SELF:RejectUnsupportedSelectOutputOption()
        ENDIF
        DO WHILE !SELF:Eos() .AND. !SELF:Matches(XTokenType.FROM) .AND. ;
                 !SELF:Matches(XTokenType.INTO) .AND. !SELF:Matches(XTokenType.TO) .AND. ;
                 !SELF:Matches(XTokenType.UNION) .AND. ;
                 !SELF:Matches(XTokenType.ORDER) .AND. !SELF:Matches(XTokenType.GROUP) .AND. ;
                 !SELF:Matches(XTokenType.HAVING) .AND. !SELF:Matches(XTokenType.WHERE) .AND. ;
                 !SELF:Matches(XTokenType.RPAREN)
            LOCAL expression AS SqlExpressionContext
            LOCAL aliasName := NULL AS STRING
            LOCAL isWildcard := FALSE AS LOGIC
            IF SELF:Matches(XTokenType.MULT)
                SELF:Consume()
                expression := SqlWildcardExpressionContext{}
                isWildcard := TRUE
            ELSEIF SELF:Matches(XTokenType.ID) .AND. SELF:La2 == XTokenType.DOT .AND. ;
                   SELF:La3 == XTokenType.MULT
                LOCAL wildcardTable := SELF:ConsumeAndGetText() AS STRING
                SELF:Consume()
                SELF:Consume()
                expression := SqlWildcardExpressionContext{} { Table := wildcardTable }
                isWildcard := TRUE
            ELSE
                expression := SELF:ParseExpressionContext()
            ENDIF

            IF SELF:Expect(XTokenType.AS)
                IF !SELF:ParseIdentifierName(OUT aliasName)
                    SELF:SetError("Expected column alias after AS", SELF:Lt1)
                    RETURN FALSE
                ENDIF
            ELSEIF !isWildcard .AND. SELF:Matches(XTokenType.ID) .AND. !SELF:Matches(XTokenType.COMMA) .AND. ;
                   !SELF:Matches(XTokenType.FROM) .AND. !SELF:IsUnsupportedSelectDisplayOptionToken(SELF:Lt1)
                aliasName := SELF:ConsumeAndGetText()
            ENDIF

            stmt:SelectList:Add(expression)
            stmt:FieldSelectionList:Add(SqlFieldSelectionContext{} { Expression := expression, Alias := aliasName })
            IF !SELF:Expect(XTokenType.COMMA)
                EXIT
            ENDIF
            IF SELF:Matches(XTokenType.INTO)
                SELF:SetError("Expected SELECT projection after comma", SELF:Lt1)
                RETURN FALSE
            ENDIF
            IF SELF:Matches(XTokenType.TO)
                RETURN SELF:RejectUnsupportedSelectOutputOption()
            ENDIF
        ENDDO
        RETURN TRUE

    PRIVATE METHOD ParseSelectFromClause(stmt AS FoxSelectContext, allowSelectOptions := FALSE AS LOGIC) AS LOGIC
        IF !SELF:ParseSelectJoinChain(stmt, "FROM", FALSE, allowSelectOptions, OUT VAR root, OUT VAR _)
            RETURN FALSE
        ENDIF

        // Comma separates table-expressions with lower precedence than explicit
        // JOIN clauses. Keep the flat source/join lists for flat execution paths
        // while preserving true precedence in FromRoot (and setting HasNestedJoinGroups
        // when a later comma group contains a RIGHT or FULL join so earlier comma
        // groups are never NULL-extended).
        DO WHILE SELF:Matches(XTokenType.COMMA)
            SELF:Consume()
            VAR commaJoin := FoxSelectJoinContext{}
            commaJoin:Kind := FoxSelectJoinKind.Cross
            commaJoin:IsCommaSource := TRUE
            LOCAL commaJoinIndex := stmt:Joins:Count AS INT
            LOCAL rightStartLeaf := stmt:TableList:Count AS INT
            stmt:Joins:Add(commaJoin)

            IF !SELF:ParseSelectJoinChain(stmt, "JOIN", TRUE, allowSelectOptions, OUT VAR right, OUT VAR rightHasRightOrFull)
                RETURN FALSE
            ENDIF
            IF rightStartLeaf < stmt:TableList:Count
                commaJoin:TableName := stmt:TableList[rightStartLeaf]
                commaJoin:Alias := stmt:SourceAliases[rightStartLeaf]
            ENDIF
            IF SELF:Matches(XTokenType.ON)
                SELF:SetError("CROSS JOIN cannot have an ON clause")
                RETURN FALSE
            ENDIF
            IF rightHasRightOrFull
                stmt:HasNestedJoinGroups := TRUE
            ENDIF

            VAR crossNode := FoxSelectFromNode{}
            crossNode:Kind := FoxSelectFromNodeKind.Join
            crossNode:LeftNode := root
            crossNode:RightNode := right
            crossNode:JoinKind := FoxSelectJoinKind.Cross
            crossNode:JoinIndex := commaJoinIndex
            crossNode:IsCommaSource := TRUE
            root := crossNode
        ENDDO
        stmt:FromRoot := root
        RETURN TRUE

    PRIVATE METHOD ParseSelectJoinChain(stmt AS FoxSelectContext, sourcePosition AS STRING, ;
        requireAliasAfterAs AS LOGIC, allowSelectOptions AS LOGIC, ;
        chainRoot OUT FoxSelectFromNode, hasRightOrFull OUT LOGIC) AS LOGIC
        chainRoot := NULL
        hasRightOrFull := FALSE
        IF !SELF:ParseSelectFromSource(stmt, sourcePosition, requireAliasAfterAs, allowSelectOptions, OUT chainRoot)
            RETURN FALSE
        ENDIF

        DO WHILE SELF:IsSelectExplicitJoinStart()
            IF !SELF:ParseSelectExplicitJoinType(OUT VAR joinKind)
                RETURN FALSE
            ENDIF

            IF !SELF:ParseSelectFromSource(stmt, "JOIN", TRUE, allowSelectOptions, OUT VAR right)
                RETURN FALSE
            ENDIF

            VAR joinContext := FoxSelectJoinContext{}
            IF right:Kind == FoxSelectFromNodeKind.Source
                joinContext:TableName := stmt:TableList[right:LeafIndex]
                joinContext:Alias := stmt:SourceAliases[right:LeafIndex]
            ENDIF
            joinContext:Kind := joinKind
            IF joinKind == FoxSelectJoinKind.Right .OR. joinKind == FoxSelectJoinKind.Full
                hasRightOrFull := TRUE
            ENDIF
            IF joinKind == FoxSelectJoinKind.Inner .OR. ;
               joinKind == FoxSelectJoinKind.Left .OR. joinKind == FoxSelectJoinKind.Right .OR. ;
               joinKind == FoxSelectJoinKind.Full
                IF !SELF:Expect(XTokenType.ON)
                    SELF:SetError("Expected ON clause for JOIN")
                    RETURN FALSE
                ENDIF
                joinContext:OnClause := SELF:ParseExpressionContext()
                IF joinContext:OnClause == NULL
                    SELF:SetError("Expected join condition after ON")
                    RETURN FALSE
                ENDIF
            ELSEIF SELF:Matches(XTokenType.ON)
                SELF:SetError("CROSS JOIN cannot have an ON clause")
                RETURN FALSE
            ENDIF
            stmt:Joins:Add(joinContext)

            VAR joinNode := FoxSelectFromNode{}
            joinNode:Kind := FoxSelectFromNodeKind.Join
            joinNode:LeftNode := chainRoot
            joinNode:RightNode := right
            joinNode:JoinKind := joinKind
            joinNode:OnClause := joinContext:OnClause
            joinNode:JoinIndex := stmt:Joins:Count - 1
            chainRoot := joinNode
        ENDDO
        RETURN TRUE

    PRIVATE METHOD StartsJoinGroup() AS LOGIC
        IF !SELF:Matches(XTokenType.LPAREN) .OR. SELF:La2 == XTokenType.SELECT
            RETURN FALSE
        ENDIF
        LOCAL depth := 1 AS INT
        FOR LOCAL offset := 2 AS INT UPTO Int32.MaxValue
            VAR kind := SELF:_list:La(offset)
            SWITCH kind
            CASE XTokenType.EOF
            CASE XTokenType.EOS
                RETURN FALSE
            CASE XTokenType.LPAREN
                depth++
            CASE XTokenType.RPAREN
                depth--
                IF depth == 0
                    RETURN FALSE
                ENDIF
            CASE XTokenType.JOIN
            CASE XTokenType.SELECT
                RETURN TRUE
            CASE XTokenType.COMMA
                IF depth == 1
                    RETURN TRUE
                ENDIF
            END SWITCH
        NEXT
        RETURN FALSE

    PRIVATE METHOD ParseSelectFromSource(stmt AS FoxSelectContext, sourcePosition AS STRING, ;
        requireAliasAfterAs AS LOGIC, allowSelectOptions AS LOGIC, sourceNode OUT FoxSelectFromNode) AS LOGIC
        sourceNode := NULL
        IF SELF:StartsJoinGroup()
            SELF:Consume()
            LOCAL group AS FoxSelectContext
            group := FoxSelectContext{}
            IF !SELF:ParseSelectFromClause(group, allowSelectOptions)
                RETURN FALSE
            ENDIF
            IF !SELF:Expect(XTokenType.RPAREN)
                SELF:SetError("Expected ')' after joined table group")
                RETURN FALSE
            ENDIF
            IF SELF:Matches(XTokenType.WITH)
                SELF:SetError("WITH (BUFFERING = ...) must be specified on individual tables, not join groups", SELF:Lt1)
                RETURN FALSE
            ENDIF
            IF !SELF:MergeSelectFromGroup(stmt, group, OUT sourceNode)
                RETURN FALSE
            ENDIF
            stmt:HasNestedJoinGroups := TRUE
            SELF:PromoteSelectJoinModifierAhead()
            RETURN TRUE
        ENDIF

        IF !SELF:ParseSelectTableSource(sourcePosition, requireAliasAfterAs, allowSelectOptions, ;
                                       OUT VAR tableName, OUT VAR tableAlias, OUT VAR derivedQuery, ;
                                       OUT VAR bufferingExpression)
            RETURN FALSE
        ENDIF
        IF tableAlias != NULL .AND. stmt:TableAliases:ContainsKey(tableAlias)
            SELF:SetError("Duplicate table alias: " + tableAlias)
            RETURN FALSE
        ENDIF
        SELF:AddSelectTableSource(stmt, tableName, tableAlias, derivedQuery, bufferingExpression)
        sourceNode := FoxSelectFromNode{}
        sourceNode:Kind := FoxSelectFromNodeKind.Source
        sourceNode:LeafIndex := stmt:TableList:Count - 1
        RETURN TRUE

    PRIVATE METHOD MergeSelectFromGroup(target AS FoxSelectContext, group AS FoxSelectContext, ;
        sourceNode OUT FoxSelectFromNode) AS LOGIC
        sourceNode := NULL
        LOCAL leafOffset := target:TableList:Count AS INT
        LOCAL joinOffset := target:Joins:Count AS INT

        FOREACH VAR aliasEntry IN group:TableAliases
            IF target:TableAliases:ContainsKey(aliasEntry:Key)
                SELF:SetError("Duplicate table alias: " + aliasEntry:Key)
                RETURN FALSE
            ENDIF
        NEXT

        FOREACH VAR tableName IN group:TableList
            target:TableList:Add(tableName)
        NEXT
        FOREACH VAR aliasName IN group:SourceAliases
            target:SourceAliases:Add(aliasName)
        NEXT
        FOREACH VAR bufferingExpr IN group:SourceBufferingExpressions
            target:SourceBufferingExpressions:Add(bufferingExpr)
        NEXT
        FOREACH VAR aliasEntry IN group:TableAliases
            target:TableAliases[aliasEntry:Key] := aliasEntry:Value
        NEXT
        FOREACH VAR derivedEntry IN group:DerivedTables
            target:DerivedTables[derivedEntry:Key] := derivedEntry:Value
        NEXT
        FOREACH VAR joinContext IN group:Joins
            VAR copy := FoxSelectJoinContext{}
            copy:TableName := joinContext:TableName
            copy:Alias := joinContext:Alias
            copy:Kind := joinContext:Kind
            copy:OnClause := joinContext:OnClause
            copy:IsCommaSource := joinContext:IsCommaSource
            target:Joins:Add(copy)
        NEXT

        sourceNode := SELF:CloneSelectFromNode(group:FromRoot, leafOffset, joinOffset)
        RETURN sourceNode != NULL

    PRIVATE METHOD CloneSelectFromNode(source AS FoxSelectFromNode, leafOffset AS INT, ;
        joinOffset AS INT) AS FoxSelectFromNode
        IF source == NULL
            RETURN NULL
        ENDIF
        VAR copy := FoxSelectFromNode{}
        copy:Kind := source:Kind
        copy:LeafIndex := source:LeafIndex + leafOffset
        copy:JoinKind := source:JoinKind
        copy:OnClause := source:OnClause
        copy:JoinIndex := source:JoinIndex + joinOffset
        copy:IsCommaSource := source:IsCommaSource
        copy:LeftNode := SELF:CloneSelectFromNode(source:LeftNode, leafOffset, joinOffset)
        copy:RightNode := SELF:CloneSelectFromNode(source:RightNode, leafOffset, joinOffset)
        RETURN copy

    PRIVATE METHOD IsSelectExplicitJoinStart() AS LOGIC
        RETURN SELF:Matches(XTokenType.JOIN) .OR. ;
               SELF:Matches(XTokenType.CROSS) .OR. SELF:IsSelectJoinModifier(SELF:La1)

    PRIVATE METHOD ParseSelectExplicitJoinType(joinKind OUT FoxSelectJoinKind) AS LOGIC
        joinKind := FoxSelectJoinKind.Inner
        IF SELF:Matches(XTokenType.CROSS)
            SELF:ConsumeAndGet()
            IF !SELF:Expect(XTokenType.JOIN)
                SELF:SetError("Expected JOIN after CROSS")
                RETURN FALSE
            ENDIF
            joinKind := FoxSelectJoinKind.Cross
            RETURN TRUE
        ELSEIF SELF:Matches(XTokenType.LEFT) .OR. SELF:Matches(XTokenType.RIGHT) .OR. ;
               SELF:Matches(XTokenType.FULL)
            VAR joinToken := SELF:ConsumeAndGet()
            IF !SELF:Expect(XTokenType.OUTER)
                SELF:TryPromote(OUT VAR _, XTokenType.OUTER)
            ENDIF
            IF !SELF:Expect(XTokenType.JOIN)
                SELF:SetError("Expected JOIN after " + joinToken:Text + " [OUTER]")
                RETURN FALSE
            ENDIF
            IF joinToken:Type == XTokenType.LEFT
                joinKind := FoxSelectJoinKind.Left
            ELSEIF joinToken:Type == XTokenType.RIGHT
                joinKind := FoxSelectJoinKind.Right
            ELSE
                joinKind := FoxSelectJoinKind.Full
            ENDIF
            RETURN TRUE
        ENDIF

        IF SELF:Matches(XTokenType.OUTER)
            SELF:SetError("OUTER must follow LEFT, RIGHT, or FULL")
            RETURN FALSE
        ENDIF
        IF SELF:Matches(XTokenType.INNER)
            SELF:ConsumeAndGet()
        ENDIF
        IF !SELF:Expect(XTokenType.JOIN)
            SELF:SetError("Expected JOIN")
            RETURN FALSE
        ENDIF
        joinKind := FoxSelectJoinKind.Inner
        RETURN TRUE

    PRIVATE METHOD ParseSelectTableSource(sourcePosition AS STRING, requireAliasAfterAs AS LOGIC, ;
        allowSelectOptions AS LOGIC, tableName OUT STRING, tableAlias OUT STRING, ;
        derivedQuery OUT FoxSelectContext, bufferingExpression OUT SqlExpressionContext) AS LOGIC
        tableName := NULL
        tableAlias := NULL
        derivedQuery := NULL
        bufferingExpression := NULL
        IF SELF:Matches(XTokenType.LPAREN) .AND. SELF:La2 == XTokenType.SELECT
            SELF:Consume()
            IF !SELF:ParseSelectQueryBody(OUT derivedQuery)
                RETURN FALSE
            ENDIF
            IF !SELF:Expect(XTokenType.RPAREN)
                SELF:SetError("Expected ')' after derived table SELECT")
                RETURN FALSE
            ENDIF
            IF SELF:Expect(XTokenType.AS)
                IF !SELF:ParseIdentifierName(OUT tableAlias)
                    SELF:SetError("Expected alias after derived table")
                    RETURN FALSE
                ENDIF
            ELSEIF SELF:Matches(XTokenType.ID) .AND. ;
                   (!allowSelectOptions .OR. !SELF:IsUnsupportedSelectDisplayOptionToken(SELF:Lt1))
                tableAlias := SELF:ConsumeAndGetText()
            ELSE
                SELF:SetError("A derived table requires an alias")
                RETURN FALSE
            ENDIF
            IF SELF:Matches(XTokenType.WITH)
                SELF:SetError("WITH (BUFFERING = ...) cannot be applied to a derived table", SELF:Lt1)
                RETURN FALSE
            ENDIF
            tableName := tableAlias
            SELF:PromoteSelectJoinModifierAhead()
            RETURN TRUE
        ENDIF

        IF !SELF:ParseTableName(OUT tableName)
            SELF:SetError("Expected table name after " + sourcePosition)
            RETURN FALSE
        ENDIF
        LOCAL hasAs AS LOGIC
        hasAs := SELF:Expect(XTokenType.AS)
        IF hasAs
            IF SELF:Matches(XTokenType.ID, XTokenType.LPAREN)
                IF !SELF:ParseIdentifierName(OUT tableAlias)
                    RETURN FALSE
                ENDIF
            ELSEIF requireAliasAfterAs
                SELF:SetError("Expected table alias after AS")
                RETURN FALSE
            ENDIF
        ELSEIF SELF:Matches(XTokenType.ID) .AND. !SELF:PromoteSelectJoinModifierAhead() .AND. ;
               (!allowSelectOptions .OR. !SELF:IsUnsupportedSelectDisplayOptionToken(SELF:Lt1))
            tableAlias := SELF:ConsumeAndGetText()
        ENDIF
        IF !SELF:ParseSelectTableBuffering(allowSelectOptions, OUT bufferingExpression)
            RETURN FALSE
        ENDIF
        SELF:PromoteSelectJoinModifierAhead()
        RETURN TRUE

    PRIVATE METHOD ParseSelectTableBuffering(allowTableBuffering AS LOGIC, ;
        bufferingExpression OUT SqlExpressionContext) AS LOGIC
        bufferingExpression := NULL
        IF !SELF:Matches(XTokenType.WITH)
            RETURN TRUE
        ENDIF
        IF !allowTableBuffering
            SELF:SetError("WITH (BUFFERING = ...) is only supported in SELECT FROM clauses", SELF:Lt1)
            RETURN FALSE
        ENDIF
        SELF:Consume()
        IF !SELF:Expect(XTokenType.LPAREN)
            SELF:SetError("Expected '(' after WITH", SELF:Lt1)
            RETURN FALSE
        ENDIF
        IF !SELF:TryPromote(OUT VAR _, XTokenType.BUFFERING)
            SELF:SetError("Only WITH (BUFFERING = lExpr) is supported in SELECT FROM clauses", SELF:Lt1)
            RETURN FALSE
        ENDIF
        IF !SELF:Expect(XTokenType.EQ)
            SELF:SetError("Expected '=' after BUFFERING", SELF:Lt1)
            RETURN FALSE
        ENDIF
        IF SELF:Eos() .OR. SELF:Matches(XTokenType.RPAREN)
            SELF:SetError("Expected logical expression after BUFFERING =", SELF:Lt1)
            RETURN FALSE
        ENDIF
        bufferingExpression := SELF:ParseExpressionContext()
        IF bufferingExpression == NULL
            SELF:SetError("Expected logical expression after BUFFERING =", SELF:Lt1)
            RETURN FALSE
        ENDIF
        IF !SELF:Expect(XTokenType.RPAREN)
            SELF:SetError("Expected ')' after WITH (BUFFERING = ...)", SELF:Lt1)
            RETURN FALSE
        ENDIF
        RETURN TRUE

    PRIVATE METHOD PromoteSelectJoinModifierAhead() AS LOGIC
        LOCAL modifier AS XTokenType
        modifier := SELF:IdentifierTokenType(1, XTokenType.INNER, XTokenType.LEFT, ;
            XTokenType.RIGHT, XTokenType.FULL, XTokenType.OUTER)
        IF !SELF:IsSelectJoinModifier(modifier)
            RETURN FALSE
        ENDIF

        IF (modifier == XTokenType.LEFT .OR. modifier == XTokenType.RIGHT .OR. ;
            modifier == XTokenType.FULL) .AND. SELF:La2 != XTokenType.JOIN
            IF SELF:La2 != XTokenType.ID .OR. SELF:La3 != XTokenType.JOIN .OR. ;
               SELF:IdentifierTokenType(2, XTokenType.OUTER) != XTokenType.OUTER
                RETURN FALSE
            ENDIF
            SELF:Promote(2, XTokenType.OUTER)
        ELSEIF modifier != XTokenType.LEFT .AND. SELF:La2 != XTokenType.JOIN
            RETURN FALSE
        ENDIF

        SELF:Promote(1, modifier)
        RETURN TRUE

    PRIVATE METHOD IsSelectJoinModifier(tokenType AS XTokenType) AS LOGIC
        RETURN tokenType == XTokenType.INNER .OR. tokenType == XTokenType.LEFT .OR. ;
               tokenType == XTokenType.RIGHT .OR. tokenType == XTokenType.FULL .OR. ;
               tokenType == XTokenType.OUTER

    PRIVATE METHOD AddSelectTableSource(stmt AS FoxSelectContext, tableName AS STRING, tableAlias AS STRING, ;
        derivedQuery AS FoxSelectContext, bufferingExpression := NULL AS SqlExpressionContext) AS VOID
        stmt:TableList:Add(tableName)
        VAR sourceAlias := tableAlias ?? tableName
        stmt:SourceAliases:Add(sourceAlias)
        stmt:SourceBufferingExpressions:Add(bufferingExpression)
        stmt:TableAliases[sourceAlias] := tableName
        IF derivedQuery != NULL
            stmt:DerivedTables[tableAlias] := derivedQuery
        ENDIF
        RETURN

    PRIVATE METHOD ParseSelectPostFromClauses(stmt AS FoxSelectContext, flexibleInto AS LOGIC) AS LOGIC
        IF !SELF:ParseSelectDestinationOrReject(stmt, flexibleInto)
            RETURN FALSE
        ENDIF
        IF SELF:Expect(XTokenType.WHERE)
            stmt:WhereClause := SELF:ParseExpressionContext()
        ENDIF
        IF !SELF:ParseSelectDestinationOrReject(stmt, flexibleInto)
            RETURN FALSE
        ENDIF
        IF SELF:Expect(XTokenType.GROUP) .AND. SELF:Expect(XTokenType.BY)
            DO WHILE TRUE
                VAR groupItem := SELF:ParseExpressionContext()
                stmt:GroupByItems:Add(groupItem)
                IF !SELF:Expect(XTokenType.COMMA)
                    EXIT
                ENDIF
            ENDDO
            IF stmt:GroupByItems:Count > 0
                stmt:GroupByClause := stmt:GroupByItems[0]
            ENDIF
        ENDIF
        IF !SELF:ParseSelectDestinationOrReject(stmt, flexibleInto)
            RETURN FALSE
        ENDIF
        IF SELF:Expect(XTokenType.HAVING)
            stmt:HavingClause := SELF:ParseExpressionContext()
        ENDIF
        RETURN SELF:ParseSelectDestinationOrReject(stmt, flexibleInto)

    METHOD ParseInsertStatement(stmt out FoxInsertContext) AS LOGIC
        /*
        INSERT INTO table_name [(column1, column2, column3, ...)]
        VALUES (value1, value2, value3, ...)

        Or:
        INSERT INTO table_name [(column1, column2, column3, ...)]
        SELECT column1, column2, ...
        FROM table_name
        WHERE condition;
        */
        stmt := FoxInsertContext{}
        IF ! SELF:Expect(XTokenType.INSERT)
            return FALSE
        ENDIF

        IF ! SELF:Expect(XTokenType.INTO)
            SELF:SetError("Expected INTO after INSERT")
            RETURN FALSE
        ENDIF

        // Parse table name
        IF SELF:Matches(XTokenType.ID, XTokenType.STRING_CONST, XTokenType.LPAREN)
            IF !SELF:ParseTableName(OUT VAR name)
                SELF:SetError("Expected table name after INTO")
                RETURN FALSE
            ENDIF
            stmt:TableName := name
        ELSE
            SELF:SetError("Expected table name after INTO")
            RETURN FALSE
        ENDIF

        // Parse optional column list
        IF SELF:Expect(XTokenType.LPAREN)
            DO WHILE SELF:Matches(XTokenType.ID)
                var columnName := SELF:ConsumeAndGetText()
                stmt:ColumnList:Add(columnName)

                IF ! SELF:Expect(XTokenType.COMMA)
                    EXIT  // End of column list
                ENDIF
            ENDDO
            IF ! SELF:Expect(XTokenType.RPAREN)
                SELF:SetError("Expected closing parenthesis for column list")
                RETURN FALSE
            ENDIF
        ENDIF

        // Check if it's INSERT ... VALUES or INSERT ... SELECT
        IF SELF:Expect(XTokenType.VALUES)
            // Handle INSERT ... VALUES
            IF ! SELF:Expect(XTokenType.LPAREN)
                SELF:SetError("Expected opening parenthesis after VALUES")
                RETURN FALSE
            ENDIF

            DO WHILE ! SELF:Matches(XTokenType.RPAREN) .AND. ! SELF:Eos()
                var value := SELF:ParseExpressionContext()
                stmt:ValueList:Add(value)

                IF ! SELF:Expect(XTokenType.COMMA)
                    EXIT  // End of value list
                ENDIF
            ENDDO

            IF ! SELF:Expect(XTokenType.RPAREN)
                SELF:SetError("Expected closing parenthesis for values list")
                RETURN FALSE
            ENDIF
        ELSEIF SELF:Expect(XTokenType.SELECT)
            // Handle INSERT ... SELECT
            // For now, store the entire SELECT statement as a string
            var sb := StringBuilder{}
            // Move back to the SELECT token to parse the whole SELECT statement
            SELF:PushBack()
            DO WHILE ! SELF:Eos() .AND. ! SELF:Eoi()
                var token := SELF:ConsumeAndGet()
                sb:Append(token:Leadingws)
                sb:Append(token:Text)
            ENDDO
            stmt:SelectStmt := sb:ToString()
        ELSE
            SELF:SetError("Expected VALUES or SELECT after table specification")
            RETURN FALSE
        ENDIF

        return TRUE


#endregion
END CLASS
END NAMESPACE



