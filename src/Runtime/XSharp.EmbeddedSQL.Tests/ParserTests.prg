// ParserTests.prg
USING System
USING XunitAssert := Xunit.Assert
USING System.Diagnostics
USING System.Collections.Generic
USING System.Linq
USING System.Text
USING XSharp.Parsers
USING XSharp.RDD.Enums
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.VFP

#include "FoxProSql.xh"

FUNCTION TestParserPromotedSqlWords() AS VOID
    VAR lexer := XSqlLexer{e"N'it''s' /* hidden */ \"a\"\"b\" -- hidden\n.T. .null. .5e+2 **= 'x''y'"}
    FOREACH VAR expected IN <XTokenType>{XTokenType.STRING_CONST, XTokenType.ID, XTokenType.TRUE_CONST, ;
        XTokenType.NULL, XTokenType.NUMERIC_CONST, XTokenType.ASSIGN_EXP, XTokenType.STRING_CONST}
        XunitAssert.Equal(expected, lexer:NextToken():Type)
    NEXT
    XunitAssert.Null(lexer:NextToken())
    XunitAssert.Equal(XTokenType.INVALID_STRING_CONST, XSqlLexer{"'open"}:NextToken():Type)
    XunitAssert.Equal(XTokenType.INCOMPLETE_ID, XSqlLexer{e"\"open"}:NextToken():Type)

    VAR call := SQLParser.FromCommand("iIf(a.id > 0, ROUND(a.qty * 2, 1), CAST(0 AS N(6,1)))"):ParseExpressionContext()
    VAR conditional := call ASTYPE SqlFunctionCallExpressionContext
    XunitAssert.NotNull(conditional)
    XunitAssert.Equal(XTokenType.FN_IIF, conditional:FunctionToken:Type)
    XunitAssert.Equal(3, conditional:Exprs:Count)
    XunitAssert.True(conditional:Exprs[2] IS SqlCastExpressionContext)
    FOREACH VAR invalidCall IN <STRING>{"IIF(a, b)", "ROUND(a, 2, 3)", "ICASE(a)", "VARTYPE()", "INLIST(a)"}
        XunitAssert.ThrowsAny<ArgumentException>({ => SQLParser.FromCommand(invalidCall):ParseExpressionContext() })
    NEXT

    FOREACH VAR invalid IN <STRING>{"CREATE TABLE x CODEPAGE 850 (id I)", ;
        "CREATE CURSOR x CODEPAGE = invalid (id I)", "CREATE TABLE x FROM", ;
        "CREATE TABLE x FROM ARRAY", "CREATE TABLE x (id I) FROM ARRAY fields", ;
        "CREATE CURSOR x (id I", "CREATE TABLE x FROM ARRAY fields extra"}
        VAR parser := SQLParser.FromCommand(invalid)
        IF invalid:Contains("CURSOR")
            XunitAssert.False(parser:ParseCreateCursor(OUT VAR _), invalid)
        ELSE
            XunitAssert.False(parser:ParseCreateTable(OUT VAR _), invalid)
        ENDIF
    NEXT
    FOREACH VAR clause IN <STRING>{"ALTER COLUMN id SET NULL", "ALTER COLUMN id DROP NULL", ;
        "ALTER COLUMN id NOT", "ALTER COLUMN id DROP DEFAULT DROP DEFAULT", "DROP PRIMARY", ;
        "DROP UNIQUE", "RENAME COLUMN id", "RENAME COLUMN id TO", "SET DEFAULT 4", ;
        "ADD FOREIGN KEY pid TAG child", "DROP FOREIGN KEY TAG", "DROP CHECK extra"}
        XunitAssert.Null(SQLParser.FromCommand("ALTER TABLE sample " + clause):ParseAlterTable())
    NEXT
    VAR modeTwo := SQLParser.FromCommand("ALTER TABLE sample ALTER COLUMN code NULL SET DEFAULT 5 SET CHECK code > 0 NOVALIDATE"):ParseAlterTable()
    XunitAssert.NotNull(modeTwo)
    XunitAssert.True(modeTwo:ChangeCheck .AND. modeTwo:ChangeDefault .AND. modeTwo:ChangeNull .AND. modeTwo:NoValidate)

    VAR addTokens := XSqlLexer{"ALTER TABLE sample aDd cOlUmN extra C(10)"}:AllTokens()
    IF !ParserHasTokenType(addTokens, "aDd", XTokenType.ID) .OR. ;
       !ParserHasTokenType(addTokens, "cOlUmN", XTokenType.ID)
        THROW Exception{"DDL-only words should start as identifiers in the lexer"}
    ENDIF
    VAR addParser := SQLParser{XTokenList{addTokens}}
    VAR addContext := addParser:ParseAlterTable()
    IF addContext == NULL .OR. addContext:Mode != FoxAlterMode.AddColumn .OR. ;
       addContext:ColumnInfo:Name != "extra" .OR. ;
       !ParserHasTokenType(addTokens, "aDd", XTokenType.ADD) .OR. ;
       !ParserHasTokenType(addTokens, "cOlUmN", XTokenType.COLUMN)
        THROW Exception{"ALTER TABLE ADD COLUMN should promote words at their grammar positions: " + addParser:Error}
    ENDIF

    VAR alterTokens := XSqlLexer{"ALTER TABLE sample ALTER cOlUmN extra C(10)"}:AllTokens()
    VAR alterParser := SQLParser{XTokenList{alterTokens}}
    VAR alterContext := alterParser:ParseAlterTable()
    IF alterContext == NULL .OR. alterContext:Mode != FoxAlterMode.AlterColumn .OR. ;
       alterContext:ColumnInfo:Name != "extra" .OR. ;
       !ParserHasTokenType(alterTokens, "cOlUmN", XTokenType.COLUMN)
        THROW Exception{"ALTER TABLE ALTER COLUMN should promote COLUMN: " + alterParser:Error}
    ENDIF

    VAR dropTokens := XSqlLexer{"ALTER TABLE sample DROP cOlUmN extra"}:AllTokens()
    VAR dropParser := SQLParser{XTokenList{dropTokens}}
    VAR dropContext := dropParser:ParseAlterTable()
    IF dropContext == NULL .OR. dropContext:Mode != FoxAlterMode.DropColumn .OR. ;
       dropContext:ColumnInfo:Name != "extra" .OR. ;
       !ParserHasTokenType(dropTokens, "cOlUmN", XTokenType.COLUMN)
        THROW Exception{"ALTER TABLE DROP COLUMN should promote COLUMN: " + dropParser:Error}
    ENDIF

    VAR doubles := SQLParser.FromCommand("CREATE TABLE sample (a B, b B(0), c B(18))")
    IF !doubles:ParseCreateTable(OUT VAR fields) .OR. fields:Columns:Count != 3 .OR. ;
       fields:Columns[0]:Decimals != (INT)RuntimeState.Decimals .OR. fields:Columns[1]:Decimals != 0 .OR. ;
       fields:Columns[2]:Decimals != 18 .OR. fields:Columns[2]:Length != 8
        THROW Exception{"Unexpected Double scale or width"}
    ENDIF
    FOREACH VAR invalidScale IN <STRING>{"19", "255", "8,3", "-1"}
        IF SQLParser.FromCommand("CREATE TABLE sample (a B(" + invalidScale + "))"):ParseCreateTable(OUT VAR _)
            THROW Exception{"Invalid Double scale accepted " + invalidScale}
        ENDIF
    NEXT

    VAR createTokens := XSqlLexer{"CREATE TABLE sample nAmE LongName fReE (id I)"}:AllTokens()
    IF !ParserHasTokenType(createTokens, "nAmE", XTokenType.ID) .OR. ;
       !ParserHasTokenType(createTokens, "fReE", XTokenType.ID)
        THROW Exception{"CREATE TABLE options should start as identifiers in the lexer"}
    ENDIF
    VAR createParser := SQLParser{XTokenList{createTokens}}
    IF !createParser:ParseCreateTable(OUT VAR createContext) .OR. ;
       createContext:LongName != "LongName" .OR. !createContext:Free .OR. ;
       !ParserHasTokenType(createTokens, "nAmE", XTokenType.NAME) .OR. ;
       !ParserHasTokenType(createTokens, "fReE", XTokenType.FREE)
        THROW Exception{"CREATE TABLE NAME and FREE should promote at their grammar positions: " + createParser:Error}
    ENDIF

    VAR arrayTokens := XSqlLexer{"CREATE TABLE sample FROM aRrAy FieldNames"}:AllTokens()
    VAR arrayParser := SQLParser{XTokenList{arrayTokens}}
    IF !arrayParser:ParseCreateTable(OUT VAR arrayContext) .OR. ;
       arrayContext:ArrayName != "FieldNames" .OR. ;
       !ParserHasTokenType(arrayTokens, "aRrAy", XTokenType.ARRAY)
        THROW Exception{"CREATE TABLE FROM ARRAY should promote ARRAY in its grammar position: " + arrayParser:Error}
    ENDIF

    VAR autoIncTokens := XSqlLexer{"CREATE TABLE sample (item I AUTOINC nExTvAlUe 10 sTeP 3)"}:AllTokens()
    IF !ParserHasTokenType(autoIncTokens, "nExTvAlUe", XTokenType.ID) .OR. ;
       !ParserHasTokenType(autoIncTokens, "sTeP", XTokenType.ID)
        THROW Exception{"AUTOINC options should start as identifiers in the lexer"}
    ENDIF
    VAR autoIncParser := SQLParser{XTokenList{autoIncTokens}}
    IF !autoIncParser:ParseCreateTable(OUT VAR autoIncContext) .OR. autoIncContext:Columns:Count != 1 .OR. ;
       autoIncContext:Columns[0]:NextValue != 10 .OR. autoIncContext:Columns[0]:StepValue != 3 .OR. ;
       !ParserHasTokenType(autoIncTokens, "nExTvAlUe", XTokenType.NEXTVALUE) .OR. ;
       !ParserHasTokenType(autoIncTokens, "sTeP", XTokenType.STEP)
        THROW Exception{"AUTOINC NEXTVALUE and STEP should parse and promote: " + autoIncParser:Error}
    ENDIF

    VAR optionTokens := XSqlLexer{"CREATE CURSOR sample (id I AUTOINC NEXTVALUE step + f(1,2) STEP nextvalue DEFAULT 8, label C(8))"}:AllTokens()
    VAR optionParser := SQLParser{XTokenList{optionTokens}}
    XunitAssert.True(optionParser:ParseCreateCursor(OUT VAR options), optionParser:Error)
    XunitAssert.Equal(2, options:Columns:Count)
    XunitAssert.Equal("8", options:Columns[0]:DefaultValue:Trim())
    XunitAssert.True(ParserHasTokenType(optionTokens, "step", XTokenType.ID))
    XunitAssert.True(optionTokens:Any({ tok => tok:Type == XTokenType.ID .AND. tok:Text == "nextvalue" }))
    XunitAssert.True(optionTokens:Any({ tok => tok:Type == XTokenType.STEP }))
    FOREACH VAR invalid IN <STRING>{"1 +", "(1 + 2", "3 STEP", "4 STEP 2 STEP 3", "1 NEXTVALUE 3", "ABS(1,)"}
        VAR spec := "id I AUTOINC NEXTVALUE " + invalid
        XunitAssert.False(SQLParser.FromCommand("CREATE CURSOR sample (" + spec + ")"):ParseCreateCursor(OUT VAR _), invalid)
        XunitAssert.Null(SQLParser.FromCommand("ALTER TABLE sample ADD COLUMN " + spec):ParseAlterTable())
    NEXT

    VAR signedAutoIncParser := SQLParser.FromCommand(;
        "CREATE CURSOR sample (lowid I AUTOINC NEXTVALUE - 2147483647 STEP + 255, defaultid I AUTOINC)")
    IF !signedAutoIncParser:ParseCreateCursor(OUT VAR signedAutoInc) .OR. ;
       signedAutoInc:Columns[0]:NextValue != -2147483647 .OR. signedAutoInc:Columns[0]:StepValue != 255 .OR. ;
       signedAutoInc:Columns[1]:NextValue != 1 .OR. signedAutoInc:Columns[1]:StepValue != 1
        THROW Exception{"AUTOINC should parse signed integers and defaults: " + signedAutoIncParser:Error}
    ENDIF

    VAR tagTokens := XSqlLexer{"CREATE TABLE child (parent I REFERENCES parent TAG parent_idx)"}:AllTokens()
    VAR tagParser := SQLParser{XTokenList{tagTokens}}
    IF !tagParser:ParseCreateTable(OUT VAR tagContext) .OR. tagContext:Columns:Count != 1 .OR. ;
       tagContext:Columns[0]:ForeignTag != "parent_idx" .OR. ;
       !ParserHasTokenType(tagTokens, "TAG", XTokenType.TAG)
        THROW Exception{"REFERENCES TAG should parse and promote TAG: " + tagParser:Error}
    ENDIF

    VAR deleteTokens := XSqlLexer{"DELETE FROM fOrCe source WHERE id = 1"}:AllTokens()
    IF !ParserHasTokenType(deleteTokens, "fOrCe", XTokenType.ID)
        THROW Exception{"DELETE FORCE should start as an identifier in the lexer"}
    ENDIF
    VAR deleteParser := SQLParser{XTokenList{deleteTokens}}
    IF !deleteParser:ParseDeleteStatement(OUT VAR deleteContext) .OR. !deleteContext:IsForce .OR. ;
       deleteContext:TableList:Count != 1 .OR. deleteContext:TableList[0] != "source" .OR. ;
       deleteContext:FromContext == NULL .OR. deleteContext:FromContext:TableList:Count != 1 .OR. ;
       !ParserHasTokenType(deleteTokens, "fOrCe", XTokenType.FORCE)
        THROW Exception{"DELETE FROM FORCE should parse and promote FORCE: " + deleteParser:Error}
    ENDIF

    VAR aliasedDeleteParser := SQLParser.FromCommand( ;
        "DELETE t FROM target AS t, source s, (SELECT Id FROM extra) d WHERE t.Id = s.Id AND s.Id = d.Id")
    IF !aliasedDeleteParser:ParseDeleteStatement(OUT VAR aliasedDeleteCtx) .OR. ;
       aliasedDeleteCtx:TableName != "t" .OR. aliasedDeleteCtx:FromContext == NULL .OR. ;
       aliasedDeleteCtx:FromContext:TableList:Count != 3 .OR. ;
       aliasedDeleteCtx:FromContext:Joins:Count != 2 .OR. ;
       !aliasedDeleteCtx:FromContext:TableAliases:ContainsKey("t") .OR. ;
       !aliasedDeleteCtx:FromContext:TableAliases:ContainsKey("s") .OR. ;
       !aliasedDeleteCtx:FromContext:DerivedTables:ContainsKey("d")
        THROW Exception{"Aliased multi-source/derived DELETE should parse cleanly: " + aliasedDeleteParser:Error}
    ENDIF

    FOREACH VAR badDelete IN <STRING>{ ;
        "DELETE a FROM t1 a, t2 a WHERE a.Id = 1", ;
        "DELETE t FROM target t INNER JOIN source s ON t.Id = s.Id" }
        VAR badDeleteParser := SQLParser.FromCommand(badDelete)
        IF badDeleteParser:ParseDeleteStatement(OUT VAR _)
            THROW Exception{"Invalid DELETE syntax should be rejected: " + badDelete}
        ENDIF
    NEXT

    FOREACH VAR invalidRange IN <STRING>{"BETWEEN(Id, 1)", "BeTwEeN(Id, 1, 2, 3)"}
        LOCAL rejected := FALSE AS LOGIC
        TRY
            VAR rangeParser := SQLParser.FromCommand("SELECT Id FROM target WHERE " + invalidRange)
            rejected := !rangeParser:ParseSelectStatement(OUT VAR _)
        CATCH argError AS ArgumentException
            rejected := argError:Message:Contains("exactly three")
        END TRY
        IF !rejected
            THROW Exception{"Expected BETWEEN() arity error"}
        ENDIF
    NEXT

    VAR updateTokens := XSqlLexer{"UPDATE target SET value = 1 FROM FORCE source WHERE target.value = source.value"}:AllTokens()
    VAR updateParser := SQLParser{XTokenList{updateTokens}}
    IF !updateParser:ParseUpdateStatement(OUT VAR updateContext) .OR. !updateContext:IsForce .OR. ;
       updateContext:FromContext == NULL .OR. !updateContext:FromContext:IsForce .OR. ;
       updateContext:FromContext:TableList:Count != 1 .OR. updateContext:FromContext:TableList[0] != "source" .OR. ;
       !ParserHasTokenType(updateTokens, "FORCE", XTokenType.FORCE)
        THROW Exception{"UPDATE FROM FORCE should parse and promote FORCE: " + updateParser:Error}
    ENDIF

    VAR joinedUpdateParser := SQLParser{XTokenList{XSqlLexer{ ;
        "UPDATE target SET value = 1 FROM source AS s INNER JOIN extra e ON s.id = e.id WHERE target.id = s.id"}:AllTokens()}}
    IF !joinedUpdateParser:ParseUpdateStatement(OUT VAR joinedUpdate) .OR. ;
       joinedUpdate:FromContext == NULL .OR. joinedUpdate:FromContext:TableList:Count != 2 .OR. ;
       joinedUpdate:FromContext:Joins:Count != 1 .OR. ;
       joinedUpdate:FromContext:TableAliases["s"] != "source" .OR. ;
       joinedUpdate:FromContext:Joins[0]:Kind != FoxSelectJoinKind.Inner .OR. ;
       joinedUpdate:FromContext:Joins[0]:OnClause == NULL
        THROW Exception{"UPDATE FROM should reuse SELECT's structured JOIN source parsing: " + joinedUpdateParser:Error}
    ENDIF

    VAR derivedUpdateParser := SQLParser{XTokenList{XSqlLexer{ ;
        "UPDATE target SET value = d.value FROM (SELECT id, value FROM source) AS d WHERE target.id = d.id"}:AllTokens()}}
    IF !derivedUpdateParser:ParseUpdateStatement(OUT VAR derivedUpdate) .OR. ;
       derivedUpdate:FromContext == NULL .OR. ;
       derivedUpdate:FromContext:DerivedTables:Count != 1 .OR. ;
       !derivedUpdate:FromContext:DerivedTables:ContainsKey("d")
        THROW Exception{"UPDATE FROM should parse a derived SELECT source: " + derivedUpdateParser:Error}
    ENDIF

    VAR groupedUpdateParser := SQLParser{XTokenList{XSqlLexer{ ;
        "UPDATE target SET value = 1 FROM target LEFT JOIN (middle m RIGHT JOIN extra e ON m.id = e.id) ON target.id = e.id"}:AllTokens()}}
    IF !groupedUpdateParser:ParseUpdateStatement(OUT VAR groupedUpdate) .OR. ;
       groupedUpdate:FromContext == NULL .OR. !groupedUpdate:FromContext:HasNestedJoinGroups .OR. ;
       groupedUpdate:FromContext:TableList:Count != 3 .OR. ;
       groupedUpdate:FromContext:SourceAliases:Count != 3 .OR. ;
       groupedUpdate:FromContext:Joins:Count != 2 .OR. ;
       groupedUpdate:FromContext:Joins[0]:Kind != FoxSelectJoinKind.Right .OR. ;
       groupedUpdate:FromContext:Joins[1]:Kind != FoxSelectJoinKind.Left
        THROW Exception{"UPDATE FROM should retain parenthesized JOIN grouping in its source tree: " + groupedUpdateParser:Error}
    ENDIF

    VAR identifierTokens := XSqlLexer{"SELECT add, column, name, free, nextvalue, step, tag, force FROM source"}:AllTokens()
    VAR identifierParser := SQLParser{XTokenList{identifierTokens}}
    IF !identifierParser:ParseSelectStatement(OUT VAR _) .OR. ;
       !ParserHasTokenType(identifierTokens, "add", XTokenType.ID) .OR. ;
       !ParserHasTokenType(identifierTokens, "column", XTokenType.ID) .OR. ;
       !ParserHasTokenType(identifierTokens, "name", XTokenType.ID) .OR. ;
       !ParserHasTokenType(identifierTokens, "free", XTokenType.ID) .OR. ;
       !ParserHasTokenType(identifierTokens, "nextvalue", XTokenType.ID) .OR. ;
       !ParserHasTokenType(identifierTokens, "step", XTokenType.ID) .OR. ;
       !ParserHasTokenType(identifierTokens, "tag", XTokenType.ID) .OR. ;
       !ParserHasTokenType(identifierTokens, "force", XTokenType.ID)
        THROW Exception{"Parser-only DDL and DML words should remain usable as ordinary identifiers: " + identifierParser:Error}
    ENDIF

    RETURN

FUNCTION ParserHasTokenType(tokens AS IList<XToken>, text AS STRING, tokenType AS XTokenType) AS LOGIC
    FOREACH VAR token IN tokens
        IF token:Text:Equals(text, StringComparison.OrdinalIgnoreCase)
            RETURN token:Type == tokenType
        ENDIF
    NEXT
    RETURN FALSE

FUNCTION TestSqlKeywordColumns() AS VOID
    // VFP 9.0.7423 accepts every keyword after a qualifier or AS, but reserves
    // different words at the start of a projection, assignment or declaration.
    VAR requiresQualifier := HashSet<XTokenType>{} {XTokenType.ORDER, XTokenType.GROUP, XTokenType.FROM, XTokenType.WHERE, ;
        XTokenType.TO, XTokenType.HAVING, XTokenType.VALUES, XTokenType.SET, XTokenType.JOIN, XTokenType.ON, ;
        XTokenType.AS, XTokenType.DISTINCT, XTokenType.UNION, XTokenType.INTO}
    FOR LOCAL i := (INT)XTokenType.FIRST_KEYWORD + 1 AS INT TO (INT)XTokenType.LAST_KEYWORD - 1
        VAR kind := (XTokenType)i
        VAR word := kind:ToString()
        XunitAssert.Equal(word, __SqlResolveName(word))
        VAR inlineColumn := kind != XTokenType.CHECK .AND. kind != XTokenType.PRIMARY .AND. ;
            kind != XTokenType.FOREIGN .AND. kind != XTokenType.UNIQUE
        VAR sql := "CREATE CURSOR src (id I, " + word + " I)"
        VAR declared := SQLParser.FromCommand(sql):ParseCreateCursor(OUT VAR schema) .AND. ;
            schema:Columns:Count == 2 .AND. schema:Columns[1]:Name == word
        XunitAssert.True(declared == inlineColumn, sql)

        sql := "INSERT INTO src (id, " + word + ") VALUES (1, 2)"
        XunitAssert.True(SQLParser.FromCommand(sql):ParseInsertStatement(OUT VAR ins), sql)
        XunitAssert.Equal(word, ins:ColumnList[1])
        sql := "UPDATE src SET src." + word + " = 2"
        XunitAssert.True(SQLParser.FromCommand(sql):ParseUpdateStatement(OUT VAR qualified), sql)
        XunitAssert.Equal(word, qualified:ColumnList[0])
        sql := "UPDATE src SET " + word + " = 2"
        VAR bareTarget := !requiresQualifier:Contains(kind)
        XunitAssert.True(SQLParser.FromCommand(sql):ParseUpdateStatement(OUT VAR assignment) == bareTarget, sql)
        IF bareTarget
            XunitAssert.Equal(word, assignment:ColumnList[0])
        ENDIF

        VAR stmt := ParseKeywordSelectForTest("SELECT s." + word + " AS " + word + " FROM src s", TRUE)
        VAR column := XunitAssert.IsType<SqlNameExpressionContext>(stmt:SelectList[0])
        XunitAssert.Equal("s", column:Table)
        XunitAssert.Equal(word, column:Name)
        XunitAssert.Equal(word, stmt:FieldSelectionList[0]:Alias)
        VAR implicitAlias := bareTarget .AND. kind != XTokenType.AND .AND. kind != XTokenType.OR
        stmt := ParseKeywordSelectForTest("SELECT id " + word + " FROM src", implicitAlias)
        IF implicitAlias
            XunitAssert.Equal(word, stmt:FieldSelectionList[0]:Alias)
        ENDIF

        FOR LOCAL pos := 0 AS INT TO 1
            VAR allowed := kind != XTokenType.NOT .AND. (pos == 1 .OR. ;
                (kind != XTokenType.FROM .AND. kind != XTokenType.TOP .AND. kind != XTokenType.DISTINCT .AND. kind != XTokenType.UNION))
            stmt := ParseKeywordSelectForTest("SELECT " + IIF(pos == 0, "", "id, ") + word + " FROM src", allowed)
            IF allowed
                IF kind == XTokenType.NULL
                    XunitAssert.IsType<SqlLiteralExpressionContext>(stmt:SelectList[pos])
                ELSE
                    XunitAssert.Equal(word, XunitAssert.IsType<SqlNameExpressionContext>(stmt:SelectList[pos]):Name)
                ENDIF
            ENDIF
        NEXT
    NEXT

    VAR tokens := XSqlLexer{"SELECT oRdEr FROM src ORDER BY src->Order"}:AllTokens()
    XunitAssert.Equal(XTokenType.ORDER, tokens[1]:Type)
    XunitAssert.True(SQLParser{XTokenList{tokens}}:ParseSelectStatement(OUT VAR ordered))
    XunitAssert.Equal("oRdEr", XunitAssert.IsType<SqlNameExpressionContext>(ordered:SelectList[0]):Name)
    XunitAssert.Equal(XTokenType.ID, tokens[1]:Type)
    XunitAssert.Equal(XTokenType.ORDER, tokens[4]:Type)
    XunitAssert.Equal(XTokenType.BY, tokens[5]:Type)
    XunitAssert.Equal(XTokenType.ID, tokens[8]:Type)

    tokens := XSqlLexer{"CREATE TABLE src (Key I PRIMARY KEY, Error I CHECK Error >= 0 ERROR 'bad')"}:AllTokens()
    XunitAssert.True(SQLParser{XTokenList{tokens}}:ParseCreateTable(OUT VAR tableCtx))
    XunitAssert.True(tableCtx:Columns[0]:PrimaryKey)
    XunitAssert.Equal(XTokenType.ID, tokens[4]:Type)
    XunitAssert.Equal(XTokenType.KEY, tokens[7]:Type)
    XunitAssert.Equal(XTokenType.ID, tokens[9]:Type)
    XunitAssert.Equal(XTokenType.ID, tokens[12]:Type)
    XunitAssert.Equal(XTokenType.ERROR, tokens[15]:Type)

    FOREACH VAR aliasName IN <STRING>{"IS", "IN", "LIKE", "NOT"}
        FOREACH VAR tail IN <STRING>{", Error FROM src", " FROM 'src.dbf'", ;
            " FROM (SELECT id FROM src) s", " INTO CURSOR result FROM src"}
            VAR aliased := ParseKeywordSelectForTest("SELECT id " + aliasName + tail, TRUE)
            XunitAssert.Equal(aliasName, aliased:FieldSelectionList[0]:Alias)
        NEXT
    NEXT
    VAR aliases := ParseKeywordSelectForTest("SELECT To printer, Into cursor, 2 = 3 NOT FROM src", TRUE)
    XunitAssert.Equal("printer", aliases:FieldSelectionList[0]:Alias)
    XunitAssert.Equal("cursor", aliases:FieldSelectionList[1]:Alias)
    XunitAssert.Equal("NOT", aliases:FieldSelectionList[2]:Alias)
    FOREACH VAR invalid IN <STRING>{"SELECT FROM src", "SELECT id, FROM src", "SELECT Order BY Order FROM src", ;
        "SELECT src..NULL. FROM src", "SELECT id AS .AND. FROM src", "SELECT id, INTO CURSOR dst FROM src", ;
        "SELECT id TO PRINTER FROM src", "SELECT id, TO SCREEN extra FROM src"}
        ParseKeywordSelectForTest(invalid, FALSE)
    NEXT
    FOREACH VAR invalid IN <STRING>{"Order BY", "Key,Error", ".AND.", ".NULL."}
        XunitAssert.ThrowsAny<Error>({ => __SqlResolveName(invalid) })
    NEXT
    XunitAssert.False(SQLParser.FromCommand("INSERT INTO src (Key,) VALUES (1)"):ParseInsertStatement(OUT VAR _))
    RETURN

FUNCTION ParseKeywordSelectForTest(sql AS STRING, expected AS LOGIC) AS FoxSelectContext
    VAR parser := SQLParser.FromCommand(sql)
    TRY
        IF parser:ParseSelectStatement(OUT VAR stmt)
            XunitAssert.True(expected, sql)
            RETURN stmt
        ENDIF
    CATCH AS ArgumentException WHEN !expected
        RETURN NULL
    END TRY
    XunitAssert.False(expected, sql + " " + parser:Error)
    RETURN NULL

FUNCTION TestSelectParsing() AS VOID

    LOCAL selectSql AS STRING
    selectSql := "SELECT DISTINCT TOP 10 CustomerID, CompanyName, ContactName FROM Customers WHERE City = 'New York' ORDER BY CompanyName DESC, CustomerID ASC"

    VAR lexer := XSqlLexer{selectSql}
    VAR tokens := lexer:AllTokens()
    VAR parser := SqlParser{XTokenList{tokens}}
    IF parser:ParseSelectStatement(OUT VAR selectCtx)
        IF selectCtx:OrderByClause:Count != 2 .OR. ;
           !selectCtx:OrderByClause[0]:Descending .OR. ;
           selectCtx:OrderByClause[1]:Descending
            THROW Exception{"ORDER BY should preserve both keys and their directions"}
        ENDIF
        XunitAssert.Equal("10", selectCtx:TopCount)
        XunitAssert.True(selectCtx:IsDistinct)
        XunitAssert.Equal(3, selectCtx:SelectList:Count)
        XunitAssert.Equal(1, selectCtx:TableList:Count)
        XunitAssert.NotNull(selectCtx:WhereClause)
    ELSE
        THROW Exception{ "Failed to parse SELECT statement: " + parser:Error }
    ENDIF

    VAR mixedWildcardParser := SQLParser{XTokenList{XSqlLexer{"SELECT Id, source.*, Label + '!' AS Decorated FROM source"}:AllTokens()}}
    IF !mixedWildcardParser:ParseSelectStatement(OUT VAR mixedWildcardCtx) .OR. ;
       mixedWildcardCtx:SelectList:Count != 3 .OR. ;
       !(mixedWildcardCtx:SelectList[1] IS SqlWildcardExpressionContext VAR qualifiedWildcard) .OR. ;
       qualifiedWildcard:Table != "source"
        THROW Exception{"SELECT should parse a qualified wildcard in the middle of a mixed projection: " + mixedWildcardParser:Error}
    ENDIF

    VAR bareWildcardParser := SQLParser{XTokenList{XSqlLexer{"SELECT *, Id, Label FROM source"}:AllTokens()}}
    IF !bareWildcardParser:ParseSelectStatement(OUT VAR bareWildcardCtx) .OR. ;
       !(bareWildcardCtx:SelectList[0] IS SqlWildcardExpressionContext)
        THROW Exception{"SELECT should parse a bare wildcard before named projection items: " + bareWildcardParser:Error}
    ENDIF

    VAR trailingWildcardParser := SQLParser{XTokenList{XSqlLexer{"SELECT Id, * FROM source"}:AllTokens()}}
    IF !trailingWildcardParser:ParseSelectStatement(OUT VAR trailingWildcardCtx) .OR. ;
       !(trailingWildcardCtx:SelectList[1] IS SqlWildcardExpressionContext)
        THROW Exception{"SELECT should parse a bare wildcard after named projection items: " + trailingWildcardParser:Error}
    ENDIF

    VAR arrayOutputTokens := XSqlLexer{"SELECT Id FROM Customers INTO ARRAY CustomerRows"}:AllTokens()
    LOCAL arrayWordStartedAsId := ParserHasTokenType(arrayOutputTokens, "ARRAY", XTokenType.ID) AS LOGIC
    VAR arrayOutputParser := SQLParser{XTokenList{arrayOutputTokens}}
    IF !arrayOutputParser:ParseSelectStatement(OUT VAR arrayOutputCtx)
        THROW Exception{"SELECT INTO ARRAY should retain its target and not set a cursor target: " + arrayOutputParser:Error}
    ENDIF
    IF arrayOutputCtx:TargetArray != "CustomerRows" .OR. !String.IsNullOrEmpty(arrayOutputCtx:TargetCursor) .OR. ;
       !arrayWordStartedAsId .OR. !ParserHasTokenType(arrayOutputTokens, "ARRAY", XTokenType.ARRAY)
        THROW Exception{"SELECT INTO ARRAY should retain its target and promote ARRAY only in its grammar position"}
    ENDIF

    VAR invalidArrayOutputParser := SQLParser{XTokenList{XSqlLexer{"SELECT Id FROM Customers INTO ARRAY"}:AllTokens()}}
    IF invalidArrayOutputParser:ParseSelectStatement(OUT VAR _)
        THROW Exception{"SELECT INTO ARRAY without a target should be rejected"}
    ENDIF

    VAR tableOutputParser := SQLParser{XTokenList{XSqlLexer{"SELECT Id FROM Customers INTO TABLE customer_copy"}:AllTokens()}}
    IF !tableOutputParser:ParseSelectStatement(OUT VAR tableOutputCtx) .OR. ;
       tableOutputCtx:TargetTable != "customer_copy" .OR. ;
       !String.IsNullOrEmpty(tableOutputCtx:TargetCursor) .OR. !String.IsNullOrEmpty(tableOutputCtx:TargetArray)
        THROW Exception{"SELECT INTO TABLE should retain a persistent table target: " + tableOutputParser:Error}
    ENDIF

    VAR cursorOptionsParser := SQLParser{XTokenList{XSqlLexer{"SELECT Id FROM Customers INTO CURSOR customer_rows NOFILTER READWRITE"}:AllTokens()}}
    IF !cursorOptionsParser:ParseSelectStatement(OUT VAR cursorOptionsCtx) .OR. ;
       cursorOptionsCtx:TargetCursor != "customer_rows" .OR. ;
       !cursorOptionsCtx:TargetCursorNoFilter .OR. !cursorOptionsCtx:TargetCursorReadWrite
        THROW Exception{"INTO CURSOR should retain NOFILTER and READWRITE options: " + cursorOptionsParser:Error}
    ENDIF

    VAR joinLexer := XSqlLexer{"SELECT a.Id FROM TableA a JOIN TableB b ON a.Id = b.Id INNER JOIN TableC c ON b.Id = c.Id"}
    VAR joinParser := SqlParser{XTokenList{joinLexer:AllTokens()}}
    IF !joinParser:ParseSelectStatement(OUT VAR joinCtx) .OR. joinCtx:Joins:Count != 2
        THROW Exception{"Failed to parse chained INNER JOIN metadata: " + joinParser:Error}
    ENDIF

    VAR aggregateLexer := XSqlLexer{"SELECT Region, sum(Amount) / count(*) + Tax AS Adjusted FROM Sales GROUP BY Region HAVING sum(Amount) > 0"}
    VAR aggregateParser := SQLParser{XTokenList{aggregateLexer:AllTokens()}}
    IF !aggregateParser:ParseSelectStatement(OUT VAR aggregateCtx)
        THROW Exception{"Failed to parse composed aggregate expression: " + aggregateParser:Error}
    ENDIF
    IF aggregateCtx:SelectList:Count != 2 .OR. aggregateCtx:GroupByItems:Count != 1
        THROW Exception{"Aggregate SELECT should preserve select and grouping items"}
    ENDIF
    VAR aggregateProjectionText := aggregateCtx:SelectList[1]:ToString():ToUpperInvariant()
    IF !aggregateProjectionText:Contains("SUM(AMOUNT)") .OR. ;
       !aggregateProjectionText:Contains("COUNT(*)")
        THROW Exception{"Aggregate expression should preserve COUNT and SUM calls"}
    ENDIF

    VAR functionParser := SQLParser{XTokenList{XSqlLexer{"SELECT isnull(inlist(Id, 1, 2)) AS IsMatch FROM Sales"}:AllTokens()}}
    IF !functionParser:ParseSelectStatement(OUT VAR functionCtx) .OR. ;
       !(functionCtx:SelectList[0] IS SqlFunctionCallExpressionContext VAR outerFunction) .OR. ;
       !outerFunction:FunctionToken:Text:Equals("isnull", StringComparison.OrdinalIgnoreCase) .OR. outerFunction:Exprs:Count != 1 .OR. ;
       !(outerFunction:Exprs[0] IS SqlFunctionCallExpressionContext VAR innerFunction) .OR. ;
       !innerFunction:FunctionToken:Text:Equals("inlist", StringComparison.OrdinalIgnoreCase) .OR. innerFunction:Exprs:Count != 3
        THROW Exception{"Nested function arguments should be stored in inherited Exprs lists: " + functionParser:Error}
    ENDIF

    VAR outerJoinLexer := XSqlLexer{"SELECT a.Id FROM TableA a LEFT OUTER JOIN TableB b ON a.Id = b.Id"}
    VAR outerJoinParser := SqlParser{XTokenList{outerJoinLexer:AllTokens()}}
    IF !outerJoinParser:ParseSelectStatement(OUT VAR outerJoinCtx) .OR. ;
       outerJoinCtx:Joins:Count != 1 .OR. outerJoinCtx:Joins[0]:Kind != FoxSelectJoinKind.Left
        THROW Exception{"LEFT OUTER JOIN should parse as a left join: " + outerJoinParser:Error}
    ENDIF

    VAR unaliasedOuterParser := SQLParser{XTokenList{XSqlLexer{"SELECT TableA.Id FROM TableA LEFT OUTER JOIN TableB ON TableA.Id = TableB.Id"}:AllTokens()}}
    IF !unaliasedOuterParser:ParseSelectStatement(OUT VAR unaliasedOuterCtx) .OR. ;
       unaliasedOuterCtx:Joins:Count != 1 .OR. unaliasedOuterCtx:Joins[0]:Kind != FoxSelectJoinKind.Left
        THROW Exception{"LEFT OUTER JOIN modifiers should not be consumed as an implicit table alias: " + unaliasedOuterParser:Error}
    ENDIF

    VAR rightJoinParser := SQLParser{XTokenList{XSqlLexer{ ;
        "SELECT a.Id FROM TableA a RIGHT OUTER JOIN TableB b ON a.Id = b.Id"}:AllTokens()}}
    IF !rightJoinParser:ParseSelectStatement(OUT VAR rightJoinContext) .OR. ;
       rightJoinContext:Joins:Count != 1 .OR. rightJoinContext:Joins[0]:Kind != FoxSelectJoinKind.Right
        THROW Exception{"RIGHT OUTER JOIN should parse with join-kind metadata: " + rightJoinParser:Error}
    ENDIF

    VAR fullJoinParser := SQLParser{XTokenList{XSqlLexer{ ;
        "SELECT a.Id FROM TableA a FULL OUTER JOIN TableB b ON a.Id = b.Id"}:AllTokens()}}
    IF !fullJoinParser:ParseSelectStatement(OUT VAR fullJoinContext) .OR. ;
       fullJoinContext:Joins:Count != 1 .OR. fullJoinContext:Joins[0]:Kind != FoxSelectJoinKind.Full
        THROW Exception{"FULL OUTER JOIN should parse with join-kind metadata: " + fullJoinParser:Error}
    ENDIF

    // Comma binds looser than explicit RIGHT/FULL JOIN so earlier comma groups are not NULL-extended.
    VAR commaRightParser := SQLParser{XTokenList{XSqlLexer{ ;
        "SELECT a.Id, b.Id, c.Id FROM TableA a, TableB b RIGHT JOIN TableC c ON b.Id = c.Id"}:AllTokens()}}
    IF !commaRightParser:ParseSelectStatement(OUT VAR commaRightCtx) .OR. ;
       !commaRightCtx:HasNestedJoinGroups .OR. commaRightCtx:TableList:Count != 3 .OR. ;
       commaRightCtx:Joins:Count != 2 .OR. !commaRightCtx:Joins[0]:IsCommaSource .OR. ;
       commaRightCtx:Joins[0]:Kind != FoxSelectJoinKind.Cross .OR. ;
       commaRightCtx:Joins[1]:Kind != FoxSelectJoinKind.Right
        THROW Exception{"Comma + RIGHT JOIN must preserve comma/RIGHT metadata and enable grouped join precedence"}
    ENDIF

    VAR commaFullParser := SQLParser{XTokenList{XSqlLexer{ ;
        "SELECT a.Id, b.Id, c.Id FROM TableA a, TableB b FULL OUTER JOIN TableC c ON b.Id = c.Id"}:AllTokens()}}
    IF !commaFullParser:ParseSelectStatement(OUT VAR commaFullCtx) .OR. ;
       !commaFullCtx:HasNestedJoinGroups .OR. commaFullCtx:Joins:Count != 2 .OR. ;
       commaFullCtx:Joins[1]:Kind != FoxSelectJoinKind.Full
        THROW Exception{"Comma + FULL JOIN must preserve comma/FULL metadata and enable grouped join precedence"}
    ENDIF

    VAR commaLeftParser := SQLParser{XTokenList{XSqlLexer{ ;
        "SELECT a.Id, c.Id FROM TableA a, TableB b LEFT JOIN TableC c ON b.Id = c.Id"}:AllTokens()}}
    IF !commaLeftParser:ParseSelectStatement(OUT VAR commaLeftCtx) .OR. commaLeftCtx:HasNestedJoinGroups .OR. ;
       commaLeftCtx:Joins:Count != 2 .OR. commaLeftCtx:Joins[1]:Kind != FoxSelectJoinKind.Left
        THROW Exception{"Comma + LEFT JOIN should retain flat execution when no RIGHT/FULL join follows the comma"}
    ENDIF

    VAR invalidOuterJoinParser := SQLParser{XTokenList{XSqlLexer{ ;
        "SELECT a.Id FROM TableA a OUTER JOIN TableB b ON a.Id = b.Id"}:AllTokens()}}
    IF invalidOuterJoinParser:ParseSelectStatement(OUT VAR _) .OR. ;
       !invalidOuterJoinParser:Error:Contains("OUTER must follow")
        THROW Exception{"OUTER JOIN without a join direction should be rejected"}
    ENDIF

    VAR chainedOuterLexer := XSqlLexer{"SELECT a.Id FROM TableA a LEFT JOIN TableB b ON a.Id = b.Id LEFT OUTER JOIN TableC c ON b.Id = c.Id"}
    VAR chainedOuterParser := SqlParser{XTokenList{chainedOuterLexer:AllTokens()}}
    IF !chainedOuterParser:ParseSelectStatement(OUT VAR chainedOuterCtx) .OR. ;
       chainedOuterCtx:Joins:Count != 2 .OR. ;
       chainedOuterCtx:Joins[0]:Kind != FoxSelectJoinKind.Left .OR. ;
       chainedOuterCtx:Joins[1]:Kind != FoxSelectJoinKind.Left
        THROW Exception{"Chained LEFT JOIN forms should parse with left-join metadata: " + chainedOuterParser:Error}
    ENDIF

    VAR promotionSql := "select a.Id from TableA a left outer join TableB b on a.Id = b.Id " + ;
        "inner join TableC c on b.Id = c.Id union all select d.Id from TableD d " + ;
        "order by a.Id asc, c.Id desc into cursor result nofilter readwrite"
    VAR promotionTokens := XSqlLexer{promotionSql}:AllTokens()
    IF !ParserHasTokenType(promotionTokens, "left", XTokenType.ID) .OR. ;
       !ParserHasTokenType(promotionTokens, "outer", XTokenType.ID) .OR. ;
       !ParserHasTokenType(promotionTokens, "inner", XTokenType.ID) .OR. ;
       !ParserHasTokenType(promotionTokens, "asc", XTokenType.ID) .OR. ;
       !ParserHasTokenType(promotionTokens, "desc", XTokenType.ID) .OR. ;
       !ParserHasTokenType(promotionTokens, "all", XTokenType.ID) .OR. ;
       !ParserHasTokenType(promotionTokens, "nofilter", XTokenType.ID) .OR. ;
       !ParserHasTokenType(promotionTokens, "readwrite", XTokenType.ID)
        THROW Exception{"SQL lexer should leave parser-only SELECT words as IDs"}
    ENDIF
    VAR promotionParser := SQLParser{XTokenList{promotionTokens}}
    IF !promotionParser:ParseSelectStatement(OUT VAR promotionCtx) .OR. ;
       promotionCtx:Joins:Count != 2 .OR. promotionCtx:Joins[0]:Kind != FoxSelectJoinKind.Left .OR. ;
       promotionCtx:Joins[1]:Kind != FoxSelectJoinKind.Inner .OR. ;
       promotionCtx:OrderByClause:Count != 2 .OR. promotionCtx:OrderByClause[0]:Descending .OR. ;
       !promotionCtx:OrderByClause[1]:Descending .OR. promotionCtx:UnionAll:Count != 1 .OR. ;
       !promotionCtx:UnionAll[0] .OR. !promotionCtx:TargetCursorNoFilter .OR. ;
       !promotionCtx:TargetCursorReadWrite .OR. ;
       !ParserHasTokenType(promotionTokens, "left", XTokenType.LEFT) .OR. ;
       !ParserHasTokenType(promotionTokens, "outer", XTokenType.OUTER) .OR. ;
       !ParserHasTokenType(promotionTokens, "inner", XTokenType.INNER) .OR. ;
       !ParserHasTokenType(promotionTokens, "asc", XTokenType.ASC) .OR. ;
       !ParserHasTokenType(promotionTokens, "desc", XTokenType.DESC) .OR. ;
       !ParserHasTokenType(promotionTokens, "all", XTokenType.ALL) .OR. ;
       !ParserHasTokenType(promotionTokens, "nofilter", XTokenType.NOFILTER) .OR. ;
       !ParserHasTokenType(promotionTokens, "readwrite", XTokenType.READWRITE)
        THROW Exception{"SELECT words should promote in their grammar positions: " + promotionParser:Error}
    ENDIF

    VAR keywordIdentifierTokens := XSqlLexer{"SELECT left, inner, asc FROM TableA left"}:AllTokens()
    VAR keywordIdentifierParser := SQLParser{XTokenList{keywordIdentifierTokens}}
    IF !keywordIdentifierParser:ParseSelectStatement(OUT VAR keywordIdentifierCtx) .OR. ;
       keywordIdentifierCtx:SelectList:Count != 3 .OR. ;
       !keywordIdentifierCtx:TableAliases:ContainsKey("left")
        THROW Exception{"Join modifiers and order directions should remain usable as identifiers: " + keywordIdentifierParser:Error}
    ENDIF
    IF !ParserHasTokenType(keywordIdentifierTokens, "left", XTokenType.ID) .OR. ;
       !ParserHasTokenType(keywordIdentifierTokens, "inner", XTokenType.ID) .OR. ;
       !ParserHasTokenType(keywordIdentifierTokens, "asc", XTokenType.ID)
        THROW Exception{"A parser-only SQL word should remain an ID outside its grammar position"}
    ENDIF

    VAR missingOnLexer := XSqlLexer{"SELECT a.Id FROM TableA a JOIN TableB b"}
    VAR missingOnParser := SqlParser{XTokenList{missingOnLexer:AllTokens()}}
    IF missingOnParser:ParseSelectStatement(OUT VAR _)
        THROW Exception{"JOIN without ON should be rejected"}
    ENDIF

    VAR missingOuterOnLexer := XSqlLexer{"SELECT a.Id FROM TableA a LEFT JOIN TableB b"}
    VAR missingOuterOnParser := SqlParser{XTokenList{missingOuterOnLexer:AllTokens()}}
    IF missingOuterOnParser:ParseSelectStatement(OUT VAR _)
        THROW Exception{"LEFT JOIN without ON should be rejected"}
    ENDIF

    VAR unionLexer := XSqlLexer{"SELECT Id FROM FirstTable UNION ALL SELECT Id FROM SecondTable UNION SELECT Id FROM ThirdTable ORDER BY Id DESC INTO CURSOR UnionResult"}
    VAR unionParser := SQLParser{XTokenList{unionLexer:AllTokens()}}
    IF !unionParser:ParseSelectStatement(OUT VAR unionCtx)
        THROW Exception{"Failed to parse UNION chain: " + unionParser:Error}
    ENDIF
    IF unionCtx:UnionBranches:Count != 2 .OR. unionCtx:UnionAll:Count != 2 .OR. ;
       !unionCtx:UnionAll[0] .OR. unionCtx:UnionAll[1] .OR. ;
       unionCtx:OrderByClause:Count != 1 .OR. unionCtx:TargetCursor != "UnionResult"
        THROW Exception{"UNION should preserve operators and final ORDER BY/INTO clauses"}
    ENDIF

    VAR derivedLexer := XSqlLexer{"SELECT d.Id FROM (SELECT c.Id FROM Child c WHERE c.Id > 1) d WHERE d.Id < 5"}
    VAR derivedParser := SQLParser{XTokenList{derivedLexer:AllTokens()}}
    IF !derivedParser:ParseSelectStatement(OUT VAR derivedCtx) .OR. ;
       derivedCtx:DerivedTables:Count != 1 .OR. ;
       !derivedCtx:DerivedTables:ContainsKey("d") .OR. ;
       derivedCtx:DerivedTables["d"]:SelectList:Count != 1
        THROW Exception{"Aliased FROM subqueries should parse and retain their SELECT context: " + derivedParser:Error}
    ENDIF
    FOREACH VAR derivedJoinSql IN <STRING>{ ;
        "SELECT p.Id, d.Id FROM Parent p INNER JOIN (SELECT c.Id FROM Child c) d ON p.Id = d.Id", ;
        "SELECT d.Id, p.Id FROM (SELECT c.Id FROM Child c) AS d JOIN Parent p ON d.Id = p.Id" }
        VAR derivedJoinParser := SQLParser{XTokenList{XSqlLexer{derivedJoinSql}:AllTokens()}}
        IF !derivedJoinParser:ParseSelectStatement(OUT VAR derivedJoinCtx) .OR. ;
           derivedJoinCtx:DerivedTables:Count != 1 .OR. derivedJoinCtx:Joins:Count != 1 .OR. ;
           derivedJoinCtx:Joins[0]:Kind != FoxSelectJoinKind.Inner .OR. derivedJoinCtx:TableList:Count != 2
            THROW Exception{"INNER JOIN should accept one derived source in either position: " + derivedJoinParser:Error}
        ENDIF
    NEXT
    VAR multipleDerivedSql := "SELECT a.Id, b.Id, p.Id FROM (SELECT c.Id FROM Child c) a " + ;
        "INNER JOIN (SELECT x.Id FROM Other x) b ON a.Id = b.Id " + ;
        "INNER JOIN Parent p ON b.Id = p.Id"
    VAR multipleDerivedParser := SQLParser{XTokenList{XSqlLexer{multipleDerivedSql}:AllTokens()}}
    IF !multipleDerivedParser:ParseSelectStatement(OUT VAR multipleDerivedCtx) .OR. ;
       multipleDerivedCtx:DerivedTables:Count != 2 .OR. multipleDerivedCtx:TableList:Count != 3 .OR. ;
       multipleDerivedCtx:Joins:Count != 2 .OR. multipleDerivedCtx:Joins[0]:Kind != FoxSelectJoinKind.Inner .OR. ;
       multipleDerivedCtx:Joins[1]:Kind != FoxSelectJoinKind.Inner
        THROW Exception{"Multiple derived sources should parse in an explicit INNER JOIN chain: " + multipleDerivedParser:Error}
    ENDIF
    FOREACH VAR derivedJoinSql IN <STRING>{ ;
        "SELECT d.Id FROM (SELECT c.Id FROM Child c) d, Other o", ;
        "SELECT d.Id FROM (SELECT c.Id FROM Child c) d CROSS JOIN Other o", ;
        "SELECT d.Id FROM Other o CROSS JOIN (SELECT c.Id FROM Child c) d", ;
        "SELECT d.Id, o.Id FROM (SELECT c.Id FROM Child c) d LEFT JOIN Other o ON d.Id = o.Id", ;
        "SELECT d.Id, o.Id FROM Other o LEFT JOIN (SELECT c.Id FROM Child c) d ON o.Id = d.Id", ;
        "SELECT d.Id, o.Id FROM Other o, (SELECT c.Id FROM Child c) d LEFT JOIN Third t ON d.Id = t.Id" }
        VAR mixedDerivedParser := SQLParser{XTokenList{XSqlLexer{derivedJoinSql}:AllTokens()}}
        IF !mixedDerivedParser:ParseSelectStatement(OUT VAR mixedDerivedCtx) .OR. ;
           mixedDerivedCtx:TableList:Count != mixedDerivedCtx:Joins:Count + 1 .OR. ;
           mixedDerivedCtx:DerivedTables:Count != 1
            THROW Exception{"Derived tables should parse in comma, CROSS, LEFT, and mixed source lists: " + mixedDerivedParser:Error}
        ENDIF
    NEXT
    FOREACH VAR invalidDerivedSql IN <STRING>{ ;
        "SELECT d.Id FROM (SELECT c.Id FROM Child c)", ;
        "SELECT d.Id FROM (SELECT c.Id FROM Child c", ;
        "SELECT a.Id FROM (SELECT c.Id FROM Child c) a INNER JOIN (SELECT x.Id FROM Other x) a ON a.Id = a.Id", ;
        "SELECT d.Id FROM Parent p INNER JOIN (SELECT c.Id FROM Child c)", ;
        "SELECT d.Id FROM Parent p INNER JOIN (SELECT c.Id FROM Child c) d LEFT JOIN Other o ON d.Id = o.Id", ;
        "SELECT a.Id FROM Parent p INNER JOIN (SELECT c.Id FROM Child c) a LEFT JOIN (SELECT x.Id FROM Other x) b ON a.Id = b.Id" }
        VAR invalidDerivedParser := SQLParser{XTokenList{XSqlLexer{invalidDerivedSql}:AllTokens()}}
        IF invalidDerivedParser:ParseSelectStatement(OUT VAR _)
            THROW Exception{"Invalid or unsupported derived table form should be rejected: " + invalidDerivedSql}
        ENDIF
    NEXT

    VAR inLexer := XSqlLexer{"SELECT a.Id FROM Parent a WHERE a.Id IN (SELECT b.Id FROM Child b WHERE b.Active = .T.)"}
    VAR scalarLexer := XSqlLexer{"SELECT a.Id FROM Parent a WHERE a.Id >= (SELECT b.Id FROM Child b WHERE b.Active = .T.)"}
    VAR scalarParser := SQLParser{XTokenList{scalarLexer:AllTokens()}}
    IF !scalarParser:ParseSelectStatement(OUT VAR scalarCtx) .OR. ;
       !(scalarCtx:WhereClause IS SqlCompareExpressionContext VAR scalarComparison) .OR. ;
       !(scalarComparison:Right IS SqlSubqueryExpressionContext VAR scalarExpression) .OR. ;
       !scalarExpression:IsScalar() .OR. scalarExpression:LeadingToken:Type != XTokenType.LPAREN
        THROW Exception{"Scalar comparison should use the shared subquery node with its opening parenthesis token"}
    ENDIF
    VAR scalarProjectionParser := SQLParser{XTokenList{XSqlLexer{"SELECT (SELECT b.Id FROM Child b) AS ChildId FROM Parent"}:AllTokens()}}
    IF !scalarProjectionParser:ParseSelectStatement(OUT VAR scalarProjectionCtx) .OR. ;
       scalarProjectionCtx:SelectList:Count != 1 .OR. ;
       !(scalarProjectionCtx:SelectList[0] IS SqlSubqueryExpressionContext VAR scalarProjectionSubquery) .OR. ;
       !scalarProjectionSubquery:IsScalar() .OR. ;
       scalarProjectionCtx:FieldSelectionList[0]:Alias != "ChildId"
        THROW Exception{"Scalar SELECT-list subquery should parse as a named projection"}
    ENDIF
    VAR scalarExpressionParser := SQLParser{XTokenList{XSqlLexer{"SELECT a.Id + (SELECT b.Id FROM Child b) AS Total FROM Parent a"}:AllTokens()}}
    IF !scalarExpressionParser:ParseSelectStatement(OUT VAR scalarExpressionCtx) .OR. ;
       scalarExpressionCtx:SelectList:Count != 1 .OR. ;
       !(scalarExpressionCtx:SelectList[0] IS SqlBinaryExpressionContext VAR scalarProjectionExpression) .OR. ;
       !(scalarProjectionExpression:Right IS SqlSubqueryExpressionContext VAR projectionSubquery) .OR. ;
       !projectionSubquery:IsScalar()
        THROW Exception{"Scalar subqueries should parse inside projection expressions"}
    ENDIF
    FOREACH VAR quantifier IN <STRING>{"ANY", "SOME", "ALL"}
        VAR quantifiedParser := SQLParser{XTokenList{XSqlLexer{"SELECT a.Id FROM Parent a WHERE a.Id >= " + quantifier + " (SELECT b.Id FROM Child b)"}:AllTokens()}}
        LOCAL expectedQuantifier AS XTokenType
        SWITCH quantifier
        CASE "ANY"
            expectedQuantifier := XTokenType.ANY
        CASE "SOME"
            expectedQuantifier := XTokenType.SOME
        CASE "ALL"
            expectedQuantifier := XTokenType.ALL
        END SWITCH
        IF !quantifiedParser:ParseSelectStatement(OUT VAR quantifiedCtx) .OR. ;
           !(quantifiedCtx:WhereClause IS SqlSubqueryExpressionContext VAR quantifiedExpression) .OR. ;
           !quantifiedExpression:IsQuantified() .OR. quantifiedExpression:LeadingToken:Type != expectedQuantifier .OR. ;
           quantifiedExpression:Op:Type != XTokenType.GTE .OR. ;
           quantifiedExpression:Subquery:SelectList:Count != 1
            THROW Exception{"Quantified comparison should preserve the leading token, operator, and subquery: " + quantifier}
        ENDIF
    NEXT
    VAR existsLexer := XSqlLexer{"SELECT a.Id FROM Parent a WHERE NOT EXISTS (SELECT b.Id FROM Child b WHERE b.Id = a.Id)"}
    VAR existsParser := SQLParser{XTokenList{existsLexer:AllTokens()}}
    IF !existsParser:ParseSelectStatement(OUT VAR existsCtx) .OR. ;
       !(existsCtx:WhereClause IS SqlPrefixExpressionContext VAR existsPrefix) .OR. ;
       !(existsPrefix:Expr IS SqlSubqueryExpressionContext VAR existsExpression) .OR. ;
       !existsExpression:IsExists() .OR. existsExpression:LeadingToken:Type != XTokenType.EXISTS
        THROW Exception{"NOT EXISTS should parse as a negated subquery predicate"}
    ENDIF
    VAR badExistsLexer := XSqlLexer{"SELECT Id FROM Parent WHERE EXISTS (SELECT Id FROM Child"}
    VAR badExistsParser := SQLParser{XTokenList{badExistsLexer:AllTokens()}}
    LOCAL badExistsRejected := FALSE AS LOGIC
    TRY
        badExistsRejected := !badExistsParser:ParseSelectStatement(OUT VAR _)
    CATCH AS ArgumentException
        badExistsRejected := TRUE
    END TRY
    IF !badExistsRejected
        THROW Exception{"Unclosed EXISTS subquery should be rejected"}
    ENDIF
    FOREACH VAR malformed IN <STRING>{ ;
        "SELECT Id FROM Parent WHERE EXISTS ()", ;
        "SELECT Id FROM Parent WHERE EXISTS SELECT Id FROM Child", ;
        "SELECT Id FROM Parent WHERE EXISTS (SELECT Id FROM Child INTO CURSOR c WHERE Id = 1)", ;
        "SELECT Id FROM Parent WHERE Id IN (SELECT Id FROM Child INTO CURSOR c WHERE Id = 1)", ;
        "SELECT Id FROM Parent WHERE Id = (SELECT Id FROM Child", ;
        "SELECT Id FROM Parent WHERE Id = (SELECT Id FROM Child INTO CURSOR c WHERE Id = 1)", ;
        "SELECT Id FROM Parent WHERE Id >= ANY ()", ;
        "SELECT Id FROM Parent WHERE Id >= SOME SELECT Id FROM Child" }
        LOCAL rejected := FALSE AS LOGIC
        TRY
            VAR malformedParser := SQLParser{XTokenList{XSqlLexer{malformed}:AllTokens()}}
            rejected := !malformedParser:ParseSelectStatement(OUT VAR _)
        CATCH AS Exception
            rejected := TRUE
        END TRY
        IF !rejected
            THROW Exception{"Malformed subquery should be rejected: " + malformed}
        ENDIF
    NEXT
    VAR inParser := SQLParser{XTokenList{inLexer:AllTokens()}}
    IF !inParser:ParseSelectStatement(OUT VAR inCtx) .OR. ;
       !(inCtx:WhereClause IS SqlSubqueryExpressionContext VAR inExpression) .OR. ;
       !inExpression:IsIn() .OR. inExpression:LeadingToken:Type != XTokenType.IN
        THROW Exception{"IN subquery predicate should use the shared subquery node and preserve its leading token"}
    ENDIF
    IF inExpression:Subquery:TableList:Count != 1 .OR. inExpression:Subquery:WhereClause == NULL
        THROW Exception{"IN subquery should retain its SELECT source and WHERE clause"}
    ENDIF

    VAR notInLexer := XSqlLexer{"SELECT Id FROM Parent WHERE Id NOT IN (SELECT Id FROM Child)"}
    VAR notInParser := SQLParser{XTokenList{notInLexer:AllTokens()}}
    IF !notInParser:ParseSelectStatement(OUT VAR notInCtx) .OR. ;
       !(notInCtx:WhereClause IS SqlSubqueryExpressionContext VAR notInExpression) .OR. ;
       !notInExpression:IsIn() .OR. ;
       !notInExpression:IsNegated
        THROW Exception{"NOT IN subquery should preserve negation"}
    ENDIF

    VAR inListLexer := XSqlLexer{"SELECT Id FROM Parent WHERE Id IN (1, 2, 3)"}
    VAR inListParser := SQLParser{XTokenList{inListLexer:AllTokens()}}
    IF !inListParser:ParseSelectStatement(OUT VAR inListCtx) .OR. ;
       !(inListCtx:WhereClause IS SqlInListExpressionContext VAR inListExpression) .OR. ;
       inListExpression:Items:Count != 3
        THROW Exception{"Existing literal IN lists should remain parseable"}
    ENDIF

    VAR incompleteUnionLexer := XSqlLexer{"SELECT Id FROM FirstTable UNION"}
    VAR incompleteUnionParser := SQLParser{XTokenList{incompleteUnionLexer:AllTokens()}}
    IF incompleteUnionParser:ParseSelectStatement(OUT VAR _)
        THROW Exception{"UNION without a following SELECT should be rejected"}
    ENDIF

    VAR misplacedUnionLexer := XSqlLexer{"SELECT Id FROM FirstTable ORDER BY Id UNION ALL SELECT Id FROM SecondTable"}
    VAR misplacedUnionParser := SQLParser{XTokenList{misplacedUnionLexer:AllTokens()}}
    IF misplacedUnionParser:ParseSelectStatement(OUT VAR _)
        THROW Exception{"ORDER BY before the UNION chain should be rejected"}
    ENDIF

    RETURN

FUNCTION TestInsertParsing() AS VOID

    LOCAL insertSql AS STRING
    insertSql := "INSERT INTO Employees (FirstName, LastName, Salary) VALUES ('John', 'Doe', 50000)"

    VAR lexer := XSqlLexer{insertSql}
    VAR tokens := lexer:AllTokens()
    VAR parser := SqlParser{XTokenList{tokens}}
    IF !parser:ParseInsertStatement(OUT VAR insertCtx)
        THROW Exception{"Failed to parse INSERT statement: " + parser:Error}
    ENDIF

    XunitAssert.Equal("EMPLOYEES", insertCtx:TableName:ToUpperInvariant())
    XunitAssert.Equal("FIRSTNAME,LASTNAME,SALARY", String.Join(",", insertCtx:ColumnList):ToUpperInvariant())
    XunitAssert.Equal(3, insertCtx:ValueList:Count)
    XunitAssert.Equal("'John'", insertCtx:ValueList[0]:ToString():Trim())
    XunitAssert.Equal("'Doe'", insertCtx:ValueList[1]:ToString():Trim())
    XunitAssert.Equal("50000", insertCtx:ValueList[2]:ToString():Trim())

    RETURN

FUNCTION TestAliasArrowFieldParsing() AS VOID
    FOREACH VAR sql IN <STRING>{ ;
        "SELECT orders->qty FROM orders WHERE orders->qty > 3", ;
        "UPDATE orders SET qty = orders->qty + 1 WHERE orders->qty > 3", ;
        "DELETE FROM orders WHERE orders->qty > 3" }
        VAR parser := SQLParser.FromCommand(sql)
        LOCAL parsed := FALSE AS LOGIC
        IF sql:StartsWith("SELECT", StringComparison.OrdinalIgnoreCase)
            parsed := parser:ParseSelectStatement(OUT VAR _)
        ELSEIF sql:StartsWith("UPDATE", StringComparison.OrdinalIgnoreCase)
            parsed := parser:ParseUpdateStatement(OUT VAR _)
        ELSE
            parsed := parser:ParseDeleteStatement(OUT VAR _)
        ENDIF
        XunitAssert.True(parsed, sql + " => " + parser:Error)
    NEXT

    FOREACH VAR sql IN <STRING>{ ;
        "SELECT qty FROM orders WHERE orders-> > 3", ;
        "UPDATE orders SET qty = 1 WHERE orders->", ;
        "DELETE FROM orders WHERE ->qty > 3" }
        VAR parser := SQLParser.FromCommand(sql)
        LOCAL parsed := FALSE AS LOGIC
        TRY
            IF sql:StartsWith("SELECT", StringComparison.OrdinalIgnoreCase)
                parsed := parser:ParseSelectStatement(OUT VAR _)
            ELSEIF sql:StartsWith("UPDATE", StringComparison.OrdinalIgnoreCase)
                parsed := parser:ParseUpdateStatement(OUT VAR _)
            ELSE
                parsed := parser:ParseDeleteStatement(OUT VAR _)
            ENDIF
        CATCH
            parsed := FALSE
        END TRY
        XunitAssert.False(parsed, sql)
    NEXT
    RETURN

FUNCTION TestFieldResolution() AS VOID
    // Test the field resolution functionality
    VAR sqlText := "SELECT field1, table2.field2 FROM table1, table2 WHERE table1.id = table2.id"
    VAR lexer := XSqlLexer{sqlText}
    VAR tokens := lexer:AllTokens()
    VAR parser := SQLParser{XTokenList{tokens}}

    CREATE CURSOR table1 (ID N(5), field1 C(20))
    CREATE CURSOR table2 (ID N(5), field2 C(20))

    IF !parser:ParseSelectStatement(OUT VAR selectCtx)
        THROW Exception{"Failed to parse: " + parser:Error}
    ENDIF

    XunitAssert.Equal("TABLE1->FIELD1", selectCtx:SelectList[0]:ToResolvedString(selectCtx:TableAliases):Trim():ToUpperInvariant())
    XunitAssert.Equal("TABLE2->FIELD2", selectCtx:SelectList[1]:ToResolvedString(selectCtx:TableAliases):Trim():ToUpperInvariant())
    VAR resolvedWhere := selectCtx:WhereClause:ToResolvedString(selectCtx:TableAliases):ToUpperInvariant()
    XunitAssert.Contains("TABLE1->ID", resolvedWhere)
    XunitAssert.Contains("TABLE2->ID", resolvedWhere)

    USE IN table1
    USE IN table2

    RETURN

FUNCTION TestTableResolution() AS VOID
    // Test the table resolution mechanism
    LOCAL sql AS STRING
    sql := "SELECT Customers.Name, Orders.Total FROM Customers, Orders WHERE Customers.Id = Orders.CustomerId"
    VAR lexer := XSqlLexer{sql}
    VAR tokens := lexer:AllTokens()
    VAR parser := SQLParser{XTokenList{tokens}}

    CREATE CURSOR customers (ID N(5), Name c(20))
    CREATE CURSOR orders (Id N(5), CustomerId N(5), TotalVal C(20))

    IF !parser:ParseSelectStatement(OUT VAR selectCtx)
        THROW Exception{"Failed to parse: " + parser:Error}
    ENDIF

    XunitAssert.Equal("CUSTOMERS,ORDERS", String.Join(",", selectCtx:TableList):ToUpperInvariant())
    XunitAssert.Equal("CUSTOMERS", String.Join(",", selectCtx:SelectList[0]:GetTableDependencies(selectCtx:TableAliases)):ToUpperInvariant())
    XunitAssert.Equal("ORDERS", String.Join(",", selectCtx:SelectList[1]:GetTableDependencies(selectCtx:TableAliases)):ToUpperInvariant())
    VAR whereDeps := selectCtx:WhereClause:GetTableDependencies(selectCtx:TableAliases)
    XunitAssert.Equal(2, whereDeps:Count)
    XunitAssert.Contains("CUSTOMERS", String.Join(",", whereDeps):ToUpperInvariant())
    XunitAssert.Contains("ORDERS", String.Join(",", whereDeps):ToUpperInvariant())

    // Verify parsing succeeded
    IF selectCtx:TableList:Count == 0 .OR. selectCtx:SelectList:Count == 0
        THROW Exception{"Failed: Parsing did not produce expected results"}
    ENDIF

    lexer := XSqlLexer{"SELECT CustomerId, ProductId FROM Sales GROUP BY CustomerId, ProductId HAVING CustomerId > 0"}
    parser := SQLParser{XTokenList{lexer:AllTokens()}}
    IF !parser:ParseSelectStatement(OUT VAR groupByCtx)
        THROW Exception{"Failed to parse multi-key GROUP BY: " + parser:Error}
    ENDIF
    IF groupByCtx:GroupByItems:Count != 2 .OR. groupByCtx:GroupByClause != groupByCtx:GroupByItems[0]
        THROW Exception{"GROUP BY should preserve all keys and the legacy first-key property"}
    ENDIF
    IF groupByCtx:HavingClause == NULL
        THROW Exception{"HAVING should be parsed after a multi-key GROUP BY"}
    ENDIF

    // Test another SQL statement with different constructs
    sql := "SELECT c.Name, o.Total FROM Customers c, Orders o WHERE c.Id = o.CustomerId AND o.Total > 100"


    lexer := XSqlLexer{sql}
    tokens := lexer:AllTokens()
    parser := SQLParser{XTokenList{tokens}}

    IF !parser:ParseSelectStatement(OUT VAR aliasedCtx)
        THROW Exception{"Failed to parse: " + parser:Error}
    ENDIF

    XunitAssert.Equal("CUSTOMERS", String.Join(",", aliasedCtx:SelectList[0]:GetTableDependencies(aliasedCtx:TableAliases)):ToUpperInvariant())
    XunitAssert.Equal("ORDERS", String.Join(",", aliasedCtx:SelectList[1]:GetTableDependencies(aliasedCtx:TableAliases)):ToUpperInvariant())
    whereDeps := aliasedCtx:WhereClause:GetTableDependencies(aliasedCtx:TableAliases)
    XunitAssert.Equal(2, whereDeps:Count)
    XunitAssert.Contains("CUSTOMERS", String.Join(",", whereDeps):ToUpperInvariant())
    XunitAssert.Contains("ORDERS", String.Join(",", whereDeps):ToUpperInvariant())

    // Verify parsing succeeded with aliases
    IF aliasedCtx:TableList:Count == 0 .OR. aliasedCtx:SelectList:Count == 0
        THROW Exception{"Failed: Parsing did not produce expected results"}
    ENDIF

    USE IN customers
    USE IN orders

    RETURN

FUNCTION TestSqlParser () AS VOID
    VAR expression := ParseSqlExpressionForTest("xi = 1 AND (yi+1)+table.zed = 2")
    XunitAssert.IsType<SqlLogicExpressionContext>(expression)

    VAR chainedComparison := ParseSqlExpressionForTest("a = b = c")
    IF !(chainedComparison IS SqlCompositeExpressionContext)
        THROW Exception{"Parser did not preserve a chained comparison as a composite expression"}
    ENDIF
    VAR chainedComparisonContext := (SqlCompositeExpressionContext)chainedComparison
    IF chainedComparisonContext:Names:Count != 3 .OR. ;
       chainedComparisonContext:Names[0]:Name != "a" .OR. ;
       chainedComparisonContext:Names[1]:Name != "b" .OR. ;
       chainedComparisonContext:Names[2]:Name != "c" .OR. ;
       chainedComparison:ToString() != "a = b = c"
        THROW Exception{"Chained comparisons should retain each identifier once and in source order"}
    ENDIF

    VAR chainedComparisonAfterLiteral := ParseSqlExpressionForTest("a = 1 = b")
    IF !(chainedComparisonAfterLiteral IS SqlCompositeExpressionContext)
        THROW Exception{"Parser did not preserve a comparison chain with a literal operand"}
    ENDIF
    VAR literalComparisonContext := (SqlCompositeExpressionContext)chainedComparisonAfterLiteral
    IF literalComparisonContext:Names:Count != 2 .OR. ;
       literalComparisonContext:Names[0]:Name != "a" .OR. ;
       literalComparisonContext:Names[1]:Name != "b" .OR. ;
       chainedComparisonAfterLiteral:ToString() != "a = 1 = b"
        THROW Exception{"Chained comparison metadata should include names after literal operands"}
    ENDIF

    VAR spacedComparisonSql := " a  =  b = c"
    VAR spacedComparison := ParseSqlExpressionForTest(spacedComparisonSql)
    IF spacedComparison:ToString() != spacedComparisonSql
        THROW Exception{"Comparison token rendering should preserve leading whitespace"}
    ENDIF

    VAR functionExpressionSql := "amount + customfunc(tax) + SUM(price)"
    VAR functionExpression := ParseSqlExpressionForTest(functionExpressionSql)
    IF !(functionExpression IS SqlBinaryExpressionContext VAR functionArithmetic) .OR. ;
       functionArithmetic:Op:Type != XTokenType.PLUS .OR. ;
       !(functionArithmetic:Left IS SqlBinaryExpressionContext) .OR. ;
       !(functionArithmetic:Right IS SqlAggregateExpressionContext) .OR. ;
       functionExpression:ToString() != functionExpressionSql
        THROW Exception{"Function and aggregate calls should be structured operands in arithmetic expressions"}
    ENDIF

    VAR arithmeticPrecedence := ParseSqlExpressionForTest("a + b * c")
    IF !(arithmeticPrecedence IS SqlBinaryExpressionContext VAR additiveRoot) .OR. ;
       additiveRoot:Op:Type != XTokenType.PLUS .OR. ;
       !(additiveRoot:Right IS SqlBinaryExpressionContext VAR multiplicativeRight) .OR. ;
       multiplicativeRight:Op:Type != XTokenType.MULT
        THROW Exception{"Multiplication should bind more tightly than addition"}
    ENDIF
    VAR parenthesizedArithmetic := ParseSqlExpressionForTest("(a + b) * c")
    IF !(parenthesizedArithmetic IS SqlBinaryExpressionContext VAR multiplyRoot) .OR. ;
       multiplyRoot:Op:Type != XTokenType.MULT .OR. ;
       !(multiplyRoot:Left IS SqlParenExpressionContext) .OR. ;
       parenthesizedArithmetic:ToString() != "(a + b) * c"
        THROW Exception{"Parentheses should preserve explicit arithmetic grouping"}
    ENDIF

    VAR spacedArithmeticSql := "  ( amount   +  tax ) *  2"
    VAR spacedArithmetic := ParseSqlExpressionForTest(spacedArithmeticSql)
    IF spacedArithmetic:ToString() != spacedArithmeticSql
        THROW Exception{"Expression token rendering should preserve whitespace across terms and operators"}
    ENDIF

    VAR spacedCallSql := "  SUM( price) +  customfunc( tax)"
    VAR spacedCall := ParseSqlExpressionForTest(spacedCallSql)
    IF spacedCall:ToString() != spacedCallSql
        THROW Exception{"Function and aggregate token rendering should preserve leading whitespace"}
    ENDIF
    VAR powerAssociativity := ParseSqlExpressionForTest("2 ^ 3 ^ 2")
    IF !(powerAssociativity IS SqlBinaryExpressionContext VAR powerRoot) .OR. ;
       powerRoot:Op:Type != XTokenType.EXP .OR. ;
       !(powerRoot:Left IS SqlBinaryExpressionContext VAR leftPower) .OR. ;
       leftPower:Op:Type != XTokenType.EXP
        THROW Exception{"VFP exponentiation should be left associative"}
    ENDIF
    VAR unaryPower := ParseSqlExpressionForTest("-2 ^ 2")
    IF !(unaryPower IS SqlBinaryExpressionContext VAR unaryPowerRoot) .OR. ;
       unaryPowerRoot:Op:Type != XTokenType.EXP .OR. ;
       !(unaryPowerRoot:Left IS SqlPrefixExpressionContext VAR unaryPowerLeft) .OR. ;
       unaryPowerLeft:Op:Type != XTokenType.MINUS
        THROW Exception{"Unary signs should bind more tightly than exponentiation in VFP"}
    ENDIF
    VAR moduloPrecedence := ParseSqlExpressionForTest("20 % 6 * 2")
    IF !(moduloPrecedence IS SqlBinaryExpressionContext VAR moduloRoot) .OR. ;
       moduloRoot:Op:Type != XTokenType.MULT .OR. ;
       !(moduloRoot:Left IS SqlBinaryExpressionContext VAR moduloLeft) .OR. ;
       moduloLeft:Op:Type != XTokenType.MOD
        THROW Exception{"Modulo should share multiplication precedence"}
    ENDIF
    VAR aggregateArithmetic := ParseSqlExpressionForTest("COUNT(*) + 1")
    IF !(aggregateArithmetic IS SqlBinaryExpressionContext VAR aggregateArithmeticRoot) .OR. ;
       !(aggregateArithmeticRoot:Left IS SqlAggregateExpressionContext VAR countStarAggregate) .OR. ;
       countStarAggregate:FunctionToken:Type != XTokenType.COUNT .OR. !countStarAggregate:IsStar .OR. ;
       !(aggregateArithmeticRoot:Right IS SqlLiteralExpressionContext) .OR. ;
       aggregateArithmetic:ToString() != "COUNT(*) + 1"
        THROW Exception{"Aggregate calls should compose with arithmetic as structured expression nodes"}
    ENDIF

    FOREACH VAR specialFunctionSql IN <STRING>{ ;
        "ISNULL(tax)", ;
        "INLIST(kind, 'A', 'B')", ;
        "ISNULL(INLIST(kind, 'A', 'B'))" }
        VAR specialFunction := ParseSqlExpressionForTest(specialFunctionSql)
        IF !(specialFunction IS SqlFunctionCallExpressionContext VAR specialFunctionCall) .OR. ;
           specialFunctionCall:FunctionToken == NULL
            THROW Exception{"Special scalar calls should remain whole expression terms: " + specialFunctionSql}
        ENDIF
    NEXT

    VAR parenthesizedSpecialCall := ParseSqlExpressionForTest("((ISNULL(tax)))")
    IF !(parenthesizedSpecialCall IS SqlParenExpressionContext VAR specialCallParen) .OR. ;
       !(specialCallParen:Expr IS SqlParenExpressionContext)
        THROW Exception{"Parentheses around a complete special scalar call should remain valid"}
    ENDIF

    VAR nestedSpecialCall := (SqlFunctionCallExpressionContext)ParseSqlExpressionForTest("ISNULL(INLIST(kind, 'A'))")
    IF nestedSpecialCall:FunctionToken:Type != XTokenType.ISNULL .OR. ;
       !(nestedSpecialCall:Exprs[0] IS SqlFunctionCallExpressionContext VAR nestedInList) .OR. ;
       nestedInList:FunctionToken:Type != XTokenType.INLIST
        THROW Exception{"Nested special scalar calls should retain their function tokens"}
    ENDIF

    VAR specialFunctionPredicate := ParseSqlExpressionForTest("ISNULL(tax) = 0 AND INLIST(kind, 'A') = .T.")
    IF !(specialFunctionPredicate IS SqlLogicExpressionContext VAR specialFunctionLogic) .OR. ;
       !(specialFunctionLogic:Left IS SqlCompareExpressionContext) .OR. ;
       !(specialFunctionLogic:Right IS SqlCompareExpressionContext)
        THROW Exception{"Special scalar calls should remain valid comparison and logical operands"}
    ENDIF

    VAR genericFunction := ParseSqlExpressionForTest("customfunc(tax, 2)")
    IF !(genericFunction IS SqlFunctionCallExpressionContext VAR genericFunctionCall) .OR. ;
       genericFunctionCall:FunctionToken:Text != "customfunc" .OR. genericFunctionCall:Exprs:Count != 2 .OR. ;
       genericFunctionCall:Exprs[0]:ToString() != "tax" .OR. ;
       genericFunctionCall:Exprs[1]:ToString():Trim() != "2"
        THROW Exception{"Generic scalar calls should retain their name and argument order"}
    ENDIF
    VAR genericFunctionText := ParseSqlExpressionForTest("customfunc(tax)")
    IF genericFunctionText:ToString() != "customfunc(tax)"
        THROW Exception{"Generic scalar calls should preserve their source text"}
    ENDIF

    VAR countStar := ParseSqlExpressionForTest("COUNT(*)")
    IF !(countStar IS SqlAggregateExpressionContext VAR countStarOnlyAggregate) .OR. ;
       countStarOnlyAggregate:FunctionToken:Type != XTokenType.COUNT .OR. !countStarOnlyAggregate:IsStar .OR. ;
       countStar:ToString() != "COUNT(*)"
        THROW Exception{"COUNT(*) should retain its aggregate-call structure"}
    ENDIF

    FOREACH VAR invalidFunctionSql IN <STRING>{ ;
            "ISNULL()", "IsNull(a,b)", "INLIST()", "INLIST(value)", ;
            "BETWEEN(a,b)", "BETWEEN(a,b,c,d)", "ROUND(a)", "rOuNd(a,b,c)", ;
            "DTOT()", "DTOT(a,b)", "TTOD()", "ISNULL(TTOD(a,b))"}
        LOCAL rejectedFunctionArity := FALSE AS LOGIC
        TRY
            ParseSqlExpressionForTest(invalidFunctionSql)
        CATCH AS ArgumentException
            rejectedFunctionArity := TRUE
        END TRY
        IF !rejectedFunctionArity
            THROW Exception{"Scalar function with invalid arity should be rejected: " + invalidFunctionSql}
        ENDIF
    NEXT

    FOREACH VAR mixedSpecialFunctionSql IN <STRING>{ ;
        "amount + ISNULL(tax)", ;
        "ISNULL(tax) + amount", ;
        "amount + (ISNULL(tax))", ;
        "amount + ISNULL(tax) * fee", ;
        "ISNULL(tax) + SUM(price)", ;
        "SUM(price) + INLIST(kind, 'A')", ;
        "ISNULL(tax) + (SELECT c.price FROM Child c)", ;
        "(SELECT c.price FROM Child c) + INLIST(kind, 'A')" }
        VAR mixedSpecialFunction := ParseSqlExpressionForTest(mixedSpecialFunctionSql)
        IF !(mixedSpecialFunction IS SqlBinaryExpressionContext)
            THROW Exception{"Special scalar calls should parse as ordinary arithmetic operands: " + mixedSpecialFunctionSql}
        ENDIF
    NEXT

    VAR chainedAnd := ParseSqlExpressionForTest("a = 1 AND b = 2 AND c = 3")
    IF ! (chainedAnd IS SqlLogicExpressionContext)
        THROW Exception{"Parser did not return a logical expression for chained AND"}
    ENDIF
    VAR chainedAndRoot := (SqlLogicExpressionContext)chainedAnd
    IF chainedAndRoot:Op:Type != XTokenType.AND .OR. !(chainedAndRoot:Left IS SqlLogicExpressionContext)
        THROW Exception{"Parser did not consume all chained AND conditions"}
    ENDIF

    VAR chainedOr := ParseSqlExpressionForTest("a = 1 OR b = 2 OR c = 3")
    IF ! (chainedOr IS SqlLogicExpressionContext)
        THROW Exception{"Parser did not return a logical expression for chained OR"}
    ENDIF
    VAR chainedOrRoot := (SqlLogicExpressionContext)chainedOr
    IF chainedOrRoot:Op:Type != XTokenType.OR .OR. !(chainedOrRoot:Left IS SqlLogicExpressionContext)
        THROW Exception{"Parser did not consume all chained OR conditions"}
    ENDIF

    VAR mixedLogic := ParseSqlExpressionForTest("a = 1 OR b = 2 AND c = 3")
    IF ! (mixedLogic IS SqlLogicExpressionContext)
        THROW Exception{"Parser did not return a logical expression for mixed AND/OR"}
    ENDIF
    VAR mixedRoot := (SqlLogicExpressionContext)mixedLogic
    IF mixedRoot:Op:Type != XTokenType.OR .OR. !(mixedRoot:Right IS SqlLogicExpressionContext)
        THROW Exception{"AND must bind more tightly than OR"}
    ENDIF
    VAR mixedRight := (SqlLogicExpressionContext)mixedRoot:Right
    IF mixedRight:Op:Type != XTokenType.AND
        THROW Exception{"Mixed AND/OR expression has incorrect precedence"}
    ENDIF

    VAR groupedLogic := ParseSqlExpressionForTest("a = 1 AND (b = 2 OR c = 3)")
    IF ! (groupedLogic IS SqlLogicExpressionContext)
        THROW Exception{"Parser did not return a logical expression for grouped conditions"}
    ENDIF
    VAR groupedRight := (SqlLogicExpressionContext)groupedLogic
    IF !(groupedRight:Right IS SqlParenExpressionContext)
        THROW Exception{"Parser did not preserve grouped logical conditions"}
    ENDIF
    VAR groupedExpr := (SqlParenExpressionContext)groupedRight:Right
    IF !(groupedExpr:Expr IS SqlLogicExpressionContext)
        THROW Exception{"Parser did not parse the logical expression inside parentheses"}
    ENDIF
    VAR groupedInner := (SqlLogicExpressionContext)groupedExpr:Expr
    IF groupedInner:Op:Type != XTokenType.OR
        THROW Exception{"Parentheses did not preserve the inner OR expression"}
    ENDIF

    LOCAL rejectedDanglingOperator := FALSE AS LOGIC
    TRY
        ParseSqlExpressionForTest("a = 1 AND")
    CATCH AS Exception
        rejectedDanglingOperator := TRUE
    END TRY
    IF !rejectedDanglingOperator
        THROW Exception{"Parser accepted a dangling AND operator"}
    ENDIF

    rejectedDanglingOperator := FALSE
    TRY
        ParseSqlExpressionForTest("a = 1 OR")
    CATCH AS Exception
        rejectedDanglingOperator := TRUE
    END TRY
    IF !rejectedDanglingOperator
        THROW Exception{"Parser accepted a dangling OR operator"}
    ENDIF

RETURN

FUNCTION TestVfp9SqlSyntaxParsing() AS VOID
    // IS [NOT] NULL, [NOT] LIKE, [NOT] BETWEEN, CAST, DISTINCT aggregates,
    // SELECT ALL, TOP expr PERCENT, FROM FORCE, READWRITE NOFILTER, INTO DBF.
    VAR parser := SQLParser.FromCommand( ;
        "SELECT ALL TOP (5 + 5) PERCENT CAST(a.Id AS C(10) NOT NULL) AS IdText, " + ;
        "COUNT(DISTINCT a.Code) AS DistinctCodes, 1.5 AS FixedNum, -5 AS NegNum, 'O''Brien' AS EscStr, .NULL. AS EmptyVal " + ;
        "FROM FORCE Orders a " + ;
        "WHERE a.Code IS NOT NULL AND a.Name NOT LIKE 'Z%' AND a.Amt BETWEEN 10 AND 100 AND !a.Flag AND a.Id # 0 " + ;
        "GROUP BY a.Id ORDER BY 1 DESC INTO CURSOR ParsedVfp9 READWRITE NOFILTER")
    IF !parser:ParseSelectStatement(OUT VAR selectCtx)
        THROW Exception{"Failed to parse VFP 9 SELECT syntax: " + parser:Error}
    ENDIF
    IF !selectCtx:TopPercent .OR. selectCtx:TopExpression == NULL .OR. !selectCtx:IsForce .OR. ;
       !selectCtx:TargetCursorReadWrite .OR. !selectCtx:TargetCursorNoFilter .OR. ;
       selectCtx:SelectList:Count != 6
        THROW Exception{"VFP 9 SELECT parser properties did not match expected values"}
    ENDIF
    IF !(selectCtx:SelectList[0] IS SqlCastExpressionContext VAR castNode) .OR. ;
       castNode:TargetType != "C" .OR. castNode:Width != 10 .OR. ;
       !castNode:Nullable:HasValue .OR. castNode:Nullable:Value
        THROW Exception{"CAST(...) AST node was not parsed accurately"}
    ENDIF
    IF !(selectCtx:SelectList[1] IS SqlAggregateExpressionContext VAR distAgg) .OR. !distAgg:IsDistinct
        THROW Exception{"COUNT(DISTINCT ...) did not set IsDistinct on aggregate node"}
    ENDIF

    // INTO DBF synonym and derived table with UNION + ORDER BY.
    parser := SQLParser.FromCommand( ;
        "SELECT u.Id FROM (SELECT Id FROM t1 UNION ALL SELECT Id FROM t2 ORDER BY Id DESC) AS u INTO DBF out_tbl")
    IF !parser:ParseSelectStatement(OUT VAR derivedSelectCtx) .OR. derivedSelectCtx:TargetTable != "out_tbl" .OR. ;
       !derivedSelectCtx:DerivedTables:ContainsKey("u") .OR. derivedSelectCtx:DerivedTables["u"]:UnionBranches:Count != 1 .OR. ;
       derivedSelectCtx:DerivedTables["u"]:OrderByClause:Count != 1
        THROW Exception{"Derived table with UNION + ORDER BY and INTO DBF should parse cleanly"}
    ENDIF

    // Double NOT and VFP date literal {^2025-06-15}.
    parser := SQLParser.FromCommand("SELECT Id FROM t WHERE NOT NOT (d = {^2025-06-15}) AND 'ab' $ Label")
    IF !parser:ParseSelectStatement(OUT VAR _)
        THROW Exception{"Double NOT, VFP date literal, and $ operator should parse cleanly: " + parser:Error}
    ENDIF

    // Dangling AS without alias must fail.
    parser := SQLParser.FromCommand("SELECT a AS FROM t")
    IF parser:ParseSelectStatement(OUT VAR _)
        THROW Exception{"SELECT with dangling AS and no alias should fail parsing"}
    ENDIF

    // CREATE TABLE table-level constraints must terminate cleanly (no infinite loop).
    parser := SQLParser.FromCommand( ;
        "CREATE TABLE OrdCheck (OrdId I, CustId I, Code C(10), " + ;
        "PRIMARY KEY OrdId TAG OrdId, UNIQUE Code TAG CodeTag, " + ;
        "FOREIGN KEY CustId TAG CustId REFERENCES Customers TAG CustId)")
    IF !parser:ParseCreateTable(OUT VAR createCtx) .OR. createCtx:Columns:Count != 3
        THROW Exception{"CREATE TABLE with table-level constraints should parse cleanly without hanging: " + parser:Error}
    ENDIF

    VAR foreignKey := createCtx:Keys[2]
    Xunit.Assert.Equal("CustId", foreignKey:Expression)
    Xunit.Assert.Equal("CustId", foreignKey:Tag)
    Xunit.Assert.Equal("Customers", foreignKey:ParentTable)
    Xunit.Assert.Equal("CustId", foreignKey:ParentTag)
    Xunit.Assert.False(foreignKey:Candidate)
    FOREACH VAR clause IN <STRING>{"FOREIGN KEY id REFERENCES parent", "FOREIGN KEY id TAG fk", ;
        "FOREIGN KEY id TAG fk REFERENCES parent TAG", "REFERENCES parent"}
        parser := SQLParser.FromCommand("CREATE TABLE child (id I, " + clause + ")")
        Xunit.Assert.False(parser:ParseCreateTable(OUT VAR _), clause)
    NEXT

    // Duplicate short column names must not throw ArgumentOutOfRangeException.
    parser := SQLParser.FromCommand("CREATE TABLE DupShort (Id I, Id I)")
    IF !parser:ParseCreateTable(OUT VAR dupCreateCtx) .OR. dupCreateCtx:Columns:Count != 2 .OR. ;
       dupCreateCtx:Columns[0]:Name == dupCreateCtx:Columns[1]:Name
        THROW Exception{"CREATE TABLE with duplicate short names should deduplicate safely: " + parser:Error}
    ENDIF
    RETURN

FUNCTION TestCreateViewAndAstChildTraversal() AS VOID
    VAR parser := SQLParser.FromCommand("CREATE SQL VIEW LocalView AS SELECT Id, Label AS DispLabel FROM ViewSource WHERE Label = 'AS REMOTE'")
    IF !parser:ParseCreateViewStatement(OUT VAR viewCtx)
        THROW Exception{"Failed to parse CREATE SQL VIEW with quoted keywords: " + parser:Error}
    ENDIF
    IF viewCtx:Name != "LocalView" .OR. viewCtx:HasUnsupportedRemoteOptions
        THROW Exception{"CREATE SQL VIEW misclassified quoted REMOTE/AS literal as view option"}
    ENDIF
    IF viewCtx:SelectSql != "SELECT Id, Label AS DispLabel FROM ViewSource WHERE Label = 'AS REMOTE'"
        THROW Exception{"CREATE SQL VIEW did not preserve SELECT text: " + viewCtx:SelectSql}
    ENDIF
    IF viewCtx:SelectContext == NULL .OR. viewCtx:SelectContext:SelectList:Count != 2
        THROW Exception{"CREATE SQL VIEW did not parse embedded SELECT AST"}
    ENDIF

    parser := SQLParser.FromCommand("CREATE VIEW SimpleView AS SELECT Id FROM ViewSource")
    IF !parser:ParseCreateViewStatement(OUT VAR simpleViewCtx) .OR. simpleViewCtx:Name != "SimpleView" .OR. simpleViewCtx:HasUnsupportedRemoteOptions
        THROW Exception{"CREATE VIEW without optional SQL keyword should parse cleanly"}
    ENDIF

    parser := SQLParser.FromCommand("CREATE SQL VIEW RemoteView REMOTE AS SELECT Id FROM ViewSource")
    IF !parser:ParseCreateViewStatement(OUT VAR remoteViewCtx) .OR. !remoteViewCtx:HasUnsupportedRemoteOptions
        THROW Exception{"CREATE VIEW REMOTE should flag unsupported remote options"}
    ENDIF

    parser := SQLParser.FromCommand("CREATE SQL VIEW ShareView CONNECTION MyConn SHARE AS SELECT Id FROM ViewSource")
    IF !parser:ParseCreateViewStatement(OUT VAR shareViewCtx) .OR. !shareViewCtx:HasUnsupportedRemoteOptions
        THROW Exception{"CREATE VIEW CONNECTION/SHARE should flag unsupported remote options"}
    ENDIF

    parser := SQLParser.FromCommand("CREATE VIEW BrokenView AS")
    IF parser:ParseCreateViewStatement(OUT VAR _)
        THROW Exception{"CREATE VIEW without SELECT should fail parsing"}
    ENDIF

    // Verify ForEachChild visits IN-list value/items and aggregate arguments.
    VAR inListExpr := ParseSqlExpressionForTest("a IN (1, 2, 3)")
    LOCAL inListChildCount := 0 AS INT
    inListExpr:ForEachChild({ child => inListChildCount++ })
    IF inListChildCount != 4
        THROW Exception{"ForEachChild on SqlInListExpressionContext should visit value + 3 items, got: " + inListChildCount:ToString()}
    ENDIF

    VAR aggregateExpr := ParseSqlExpressionForTest("SUM(amount + 1)")
    LOCAL aggChildCount := 0 AS INT
    aggregateExpr:ForEachChild({ child => aggChildCount++ })
    IF aggChildCount != 1
        THROW Exception{"ForEachChild on SqlAggregateExpressionContext should visit argument, got: " + aggChildCount:ToString()}
    ENDIF
    RETURN

FUNCTION ParseSqlExpressionForTest(expression AS STRING) AS SqlExpressionContext
    RETURN SQLParser.FromCommand(expression):ParseExpressionContext()



FUNCTION TestFlexibleSelectIntoSyntax() AS VOID
    FOREACH VAR sql IN <STRING>{ ;
        "SELECT Id INTO CURSOR result FROM src", ;
        "SELECT Id FROM src INTO CURSOR result WHERE Id > 0", ;
        "SELECT Id FROM src WHERE Id > 0 INTO CURSOR result GROUP BY Id", ;
        "SELECT Id FROM src GROUP BY Id INTO CURSOR result HAVING Id > 0", ;
        "SELECT Id FROM src GROUP BY Id HAVING Id > 0 INTO CURSOR result ORDER BY Id", ;
        "SELECT Id FROM src ORDER BY Id INTO CURSOR result" }
        VAR parser := SQLParser{XTokenList{XSqlLexer{sql}:AllTokens()}}
        Xunit.Assert.True(parser:ParseSelectStatement(OUT VAR query), parser:Error)
        Xunit.Assert.Equal("result", query:TargetCursor, StringComparer.OrdinalIgnoreCase)
    NEXT

    FOREACH VAR sql IN <STRING>{ ;
        "SELECT Id INTO CURSOR FROM src", ;
        "SELECT Id, INTO CURSOR result FROM src", ;
        "SELECT Id FROM src WHERE Id = INTO CURSOR result", ;
        "SELECT Id INTO CURSOR result FROM src INTO ARRAY duplicate", ;
        "SELECT Id FROM src UNION ALL SELECT Id INTO CURSOR result FROM src", ;
        "SELECT Id FROM src UNION ALL SELECT Id FROM src INTO CURSOR result UNION ALL SELECT Id FROM src", ;
        "SELECT Id FROM src UNION ALL SELECT Id FROM src INTO CURSOR result WHERE Id > 0", ;
        "SELECT Id FROM (SELECT Id INTO CURSOR result FROM src) d", ;
        "SELECT Id FROM src WHERE EXISTS (SELECT Id FROM src INTO CURSOR result WHERE Id > 0)" }
        LOCAL accepted := FALSE AS LOGIC
        TRY
            VAR parser := SQLParser{XTokenList{XSqlLexer{sql}:AllTokens()}}
            accepted := parser:ParseSelectStatement(OUT VAR _)
        CATCH AS ArgumentException
            accepted := FALSE
        END TRY
        Xunit.Assert.False(accepted, sql)
    NEXT
    RETURN

FUNCTION TestSelectOptionsParsing() AS VOID
    // 1. INTO TABLE / INTO DBF with DATABASE and optional NAME, quoted & name expressions, flexible positions.
    VAR dbTokens := XSqlLexer{"SELECT Id FROM src INTO TABLE out_tbl dAtAbAsE mydb nAmE LongTable"}:AllTokens()
    Xunit.Assert.True(ParserHasTokenType(dbTokens, "dAtAbAsE", XTokenType.ID))
    Xunit.Assert.True(ParserHasTokenType(dbTokens, "nAmE", XTokenType.ID))
    VAR dbParser := SQLParser{XTokenList{dbTokens}}
    Xunit.Assert.True(dbParser:ParseSelectStatement(OUT VAR dbQuery), dbParser:Error)
    Xunit.Assert.Equal("out_tbl", dbQuery:TargetTable)
    Xunit.Assert.Equal("mydb", dbQuery:TargetDatabase)
    Xunit.Assert.Equal("LongTable", dbQuery:TargetTableLongName)
    Xunit.Assert.True(ParserHasTokenType(dbTokens, "dAtAbAsE", XTokenType.DATABASE))
    Xunit.Assert.True(ParserHasTokenType(dbTokens, "nAmE", XTokenType.NAME))

    VAR dbfParser := SQLParser.FromCommand("SELECT Id FROM src INTO DBF 'out_dbf' DATABASE 'my_dbc' NAME 'MyLongDbf'")
    Xunit.Assert.True(dbfParser:ParseSelectStatement(OUT VAR dbfQuery), dbfParser:Error)
    Xunit.Assert.Equal("out_dbf", dbfQuery:TargetTable)
    Xunit.Assert.Equal("my_dbc", dbfQuery:TargetDatabase)
    Xunit.Assert.Equal("MyLongDbf", dbfQuery:TargetTableLongName)

    PRIVATE pcOptTbl := "var_tbl"
    PRIVATE pcOptDbc := "var_dbc"
    PRIVATE pcOptLong := "VarLongTbl"
    VAR exprParser := SQLParser.FromCommand("SELECT Id FROM src INTO TABLE (pcOptTbl) DATABASE (pcOptDbc) NAME (pcOptLong)")
    Xunit.Assert.True(exprParser:ParseSelectStatement(OUT VAR exprQuery), exprParser:Error)
    Xunit.Assert.Equal("var_tbl", exprQuery:TargetTable)
    Xunit.Assert.Equal("var_dbc", exprQuery:TargetDatabase)
    Xunit.Assert.Equal("VarLongTbl", exprQuery:TargetTableLongName)

    FOREACH VAR sql IN <STRING>{ ;
        "SELECT Id INTO TABLE out_tbl DATABASE mydb NAME LongTbl FROM src", ;
        "SELECT Id FROM src INTO TABLE out_tbl DATABASE mydb WHERE Id > 0", ;
        "SELECT Id FROM src WHERE Id > 0 INTO TABLE out_tbl DATABASE mydb NAME LongTbl GROUP BY Id", ;
        "SELECT Id FROM src GROUP BY Id INTO TABLE out_tbl DATABASE mydb HAVING Id > 0", ;
        "SELECT Id FROM src GROUP BY Id HAVING Id > 0 INTO TABLE out_tbl DATABASE mydb NAME LongTbl ORDER BY Id", ;
        "SELECT Id FROM src UNION ALL SELECT Id FROM src2 INTO TABLE out_tbl DATABASE mydb NAME LongTbl ORDER BY Id" }
        VAR p := SQLParser.FromCommand(sql)
        Xunit.Assert.True(p:ParseSelectStatement(OUT VAR q), p:Error)
        Xunit.Assert.Equal("out_tbl", q:TargetTable)
        Xunit.Assert.Equal("mydb", q:TargetDatabase)
    NEXT

    // Negative INTO TABLE DATABASE / NAME cases.
    VAR missingDbParser := SQLParser.FromCommand("SELECT Id FROM src INTO TABLE out_tbl NAME LongOnly")
    Xunit.Assert.False(missingDbParser:ParseSelectStatement(OUT VAR _))
    Xunit.Assert.Contains("DATABASE", missingDbParser:Error, StringComparison.OrdinalIgnoreCase)

    FOREACH VAR badInto IN <STRING>{ ;
        "SELECT Id FROM src INTO TABLE out_tbl DATABASE", ;
        "SELECT Id FROM src INTO TABLE out_tbl DATABASE mydb NAME", ;
        "SELECT Id INTO TABLE a DATABASE db1 FROM src INTO CURSOR b" }
        VAR p := SQLParser.FromCommand(badInto)
        Xunit.Assert.False(p:ParseSelectStatement(OUT VAR _), badInto)
    NEXT

    // 2. Per-table WITH (BUFFERING = lExpr) across FROM, comma joins, explicit joins, join groups, UNION, subqueries.
    VAR bufTokens := XSqlLexer{"SELECT a.Id FROM t1 a WITH (bUfFeRiNg = .F.) LEFT OUTER JOIN t2 b WITH (BUFFERING = lFlag) ON a.Id = b.Id"}:AllTokens()
    Xunit.Assert.True(ParserHasTokenType(bufTokens, "bUfFeRiNg", XTokenType.ID))
    VAR bufParser := SQLParser{XTokenList{bufTokens}}
    Xunit.Assert.True(bufParser:ParseSelectStatement(OUT VAR bufQuery), bufParser:Error)
    Xunit.Assert.Equal(2, bufQuery:TableList:Count)
    Xunit.Assert.Equal(2, bufQuery:SourceBufferingExpressions:Count)
    Xunit.Assert.NotNull(bufQuery:SourceBufferingExpressions[0])
    Xunit.Assert.NotNull(bufQuery:SourceBufferingExpressions[1])
    Xunit.Assert.True(ParserHasTokenType(bufTokens, "bUfFeRiNg", XTokenType.BUFFERING))

    FOREACH VAR validBufSql IN <STRING>{ ;
        "SELECT Id FROM src WITH (BUFFERING = .F.)", ;
        "SELECT s.Id FROM src AS s WITH (BUFFERING = .F.)", ;
        "SELECT a.Id FROM t1 a WITH (BUFFERING = .F.), t2 b WITH (BUFFERING = .T.)", ;
        "SELECT a.Id FROM t1 a, t2 b WITH (BUFFERING = .F.)", ;
        "SELECT a.Id FROM (t1 a WITH (BUFFERING = .F.) JOIN t2 b WITH (BUFFERING = .F.) ON a.Id = b.Id) LEFT JOIN t3 c WITH (BUFFERING = .F.) ON a.Id = c.Id", ;
        "SELECT Id FROM t1 WITH (BUFFERING = .F.) UNION ALL SELECT Id FROM t2 WITH (BUFFERING = .F.)", ;
        "SELECT d.Id FROM (SELECT Id FROM t1 WITH (BUFFERING = .F.)) d WHERE EXISTS (SELECT 1 FROM t2 WITH (BUFFERING = .F.) WHERE t2.Id = d.Id)" }
        VAR p := SQLParser.FromCommand(validBufSql)
        Xunit.Assert.True(p:ParseSelectStatement(OUT VAR q), validBufSql + " => " + p:Error)
        Xunit.Assert.Equal(q:TableList:Count, q:SourceBufferingExpressions:Count)
    NEXT

    // Negative WITH cases (including legacy silent-ignore WITH (NOLOCK) and UPDATE/DELETE).
    FOREACH VAR badWithSql IN <STRING>{ ;
        "SELECT Id FROM src WITH (NOLOCK)", ;
        "SELECT Id FROM src WITH (BUFFERING)", ;
        "SELECT Id FROM src WITH (BUFFERING = )", ;
        "SELECT Id FROM src WITH (BUFFERING = .F.", ;
        "SELECT Id FROM src WITH (BUFFERING = .F.) s", ;
        "SELECT d.Id FROM (SELECT Id FROM src) d WITH (BUFFERING = .F.)", ;
        "SELECT a.Id FROM (t1 a JOIN t2 b ON a.Id = b.Id) WITH (BUFFERING = .F.)" }
        VAR p := SQLParser.FromCommand(badWithSql)
        Xunit.Assert.False(p:ParseSelectStatement(OUT VAR _), badWithSql)
    NEXT

    VAR nolockParser := SQLParser.FromCommand("SELECT Id FROM src WITH (NOLOCK)")
    Xunit.Assert.False(nolockParser:ParseSelectStatement(OUT VAR _))
    Xunit.Assert.Contains("BUFFERING", nolockParser:Error, StringComparison.OrdinalIgnoreCase)

    VAR updWithParser := SQLParser.FromCommand("UPDATE t1 SET Val = 1 FROM t2 WITH (BUFFERING = .F.) WHERE t1.Id = t2.Id")
    Xunit.Assert.False(updWithParser:ParseUpdateStatement(OUT VAR _))
    Xunit.Assert.Contains("SELECT", updWithParser:Error, StringComparison.OrdinalIgnoreCase)

    VAR delWithParser := SQLParser.FromCommand("DELETE t1 FROM t1 WITH (BUFFERING = .F.) WHERE t1.Id = 1")
    Xunit.Assert.False(delWithParser:ParseDeleteStatement(OUT VAR _))
    Xunit.Assert.Contains("SELECT", delWithParser:Error, StringComparison.OrdinalIgnoreCase)

    // 3. Explicit rejection of unsupported SELECT output & display options across clause positions.
    VAR unsupportedCases := List<KeyValuePair<STRING, STRING>>{}
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src TO FILE out.txt", "TO FILE"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src TO FILE out.txt ADDITIVE", "TO FILE"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src TO PRINTER", "TO PRINTER"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src TO PRINTER PROMPT", "TO PRINTER"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src TO SCREEN", "TO SCREEN"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id TO FILE out.txt FROM src", "TO FILE"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src WHERE Id > 0 TO PRINTER", "TO PRINTER"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src ORDER BY Id TO SCREEN", "TO SCREEN"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src INTO CURSOR c TO FILE out.txt", "TO FILE"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src PREFERENCE mypref", "PREFERENCE"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src NOCONSOLE", "NOCONSOLE"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src PLAIN", "PLAIN"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src NOWAIT", "NOWAIT"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src s NOCONSOLE", "NOCONSOLE"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src INTO CURSOR c PLAIN", "PLAIN"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src INTO TABLE t DATABASE db NAME lt NOWAIT", "NOWAIT"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src WHERE Id > 0 PREFERENCE mypref", "PREFERENCE"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src GROUP BY Id PLAIN", "PLAIN"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src ORDER BY Id NOCONSOLE", "NOCONSOLE"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id NOCONSOLE FROM src", "NOCONSOLE"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT * PLAIN FROM src", "PLAIN"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src UNION ALL SELECT Id FROM src2 NOWAIT", "NOWAIT"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT d.Id FROM (SELECT Id FROM src NOCONSOLE) d", "NOCONSOLE"})
    unsupportedCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM src WHERE EXISTS (SELECT 1 FROM src2 TO FILE out.txt)", "TO FILE"})
    FOREACH VAR unsupportedCase IN unsupportedCases
        LOCAL parsed := FALSE AS LOGIC
        LOCAL errorText := "" AS STRING
        TRY
            VAR p := SQLParser.FromCommand(unsupportedCase:Key)
            parsed := p:ParseSelectStatement(OUT VAR _)
            errorText := p:Error ?? ""
        CATCH ex AS ArgumentException
            parsed := FALSE
            errorText := ex:Message
        END TRY
        Xunit.Assert.False(parsed, unsupportedCase:Key)
        Xunit.Assert.Contains(unsupportedCase:Value, errorText, StringComparison.OrdinalIgnoreCase)
    NEXT

    // 4. Contextual keywords must remain usable as column names, table names, and explicit AS aliases.
    FOREACH VAR validIdSql IN <STRING>{ ;
        "SELECT database, buffering, file, printer, screen, preference, noconsole, plain, nowait FROM database AS plain", ;
        "SELECT Id AS database, Id AS buffering, Id AS plain, Id AS noconsole, Id AS preference, Id AS nowait FROM src AS buffering" }
        VAR p := SQLParser.FromCommand(validIdSql)
        Xunit.Assert.True(p:ParseSelectStatement(OUT VAR _), validIdSql + " => " + p:Error)
    NEXT
    RETURN

FUNCTION TestTokenTypePromotion() AS VOID
    // 1. Contextual DDL/View keywords start as ID and promote only in their grammar positions.
    VAR nodupTokens := XSqlLexer{"CREATE TABLE child (id I, FOREIGN KEY id TAG nodup nOdUp REFERENCES parent TAG id)"}:AllTokens()
    Xunit.Assert.Equal(XTokenType.ID, nodupTokens[11]:Type) // TAG name 'nodup'
    Xunit.Assert.Equal(XTokenType.ID, nodupTokens[12]:Type) // option 'nOdUp'
    VAR nodupParser := SQLParser{XTokenList{nodupTokens}}
    Xunit.Assert.True(nodupParser:ParseCreateTable(OUT VAR nodupCtx), nodupParser:Error)
    Xunit.Assert.Equal(1, nodupCtx:Keys:Count)
    Xunit.Assert.True(nodupCtx:Keys[0]:NoDup)
    Xunit.Assert.Equal("nodup", nodupCtx:Keys[0]:Tag)
    Xunit.Assert.Equal(XTokenType.ID, nodupTokens[11]:Type)
    Xunit.Assert.Equal(XTokenType.NODUP, nodupTokens[12]:Type)

    VAR viewTokens := XSqlLexer{"CREATE sQl VIEW rv rEmOtE cOnNeCtIoN myconn sHaRe AS SELECT id FROM src"}:AllTokens()
    Xunit.Assert.True(ParserHasTokenType(viewTokens, "sQl", XTokenType.ID))
    Xunit.Assert.True(ParserHasTokenType(viewTokens, "rEmOtE", XTokenType.ID))
    Xunit.Assert.True(ParserHasTokenType(viewTokens, "cOnNeCtIoN", XTokenType.ID))
    Xunit.Assert.True(ParserHasTokenType(viewTokens, "sHaRe", XTokenType.ID))
    VAR viewParser := SQLParser{XTokenList{viewTokens}}
    Xunit.Assert.True(viewParser:ParseCreateViewStatement(OUT VAR viewCtx), viewParser:Error)
    Xunit.Assert.True(viewCtx:HasUnsupportedRemoteOptions)
    Xunit.Assert.True(ParserHasTokenType(viewTokens, "sQl", XTokenType.SQL))
    Xunit.Assert.True(ParserHasTokenType(viewTokens, "rEmOtE", XTokenType.REMOTE))
    Xunit.Assert.True(ParserHasTokenType(viewTokens, "cOnNeCtIoN", XTokenType.CONNECTION))
    Xunit.Assert.True(ParserHasTokenType(viewTokens, "sHaRe", XTokenType.SHARE))

    // A view named 'remote' stays an identifier and does not set HasUnsupportedRemoteOptions.
    VAR remoteNamedViewTokens := XSqlLexer{"CREATE VIEW remote AS SELECT id FROM src"}:AllTokens()
    VAR remoteNamedViewParser := SQLParser{XTokenList{remoteNamedViewTokens}}
    Xunit.Assert.True(remoteNamedViewParser:ParseCreateViewStatement(OUT VAR remoteNamedViewCtx), remoteNamedViewParser:Error)
    Xunit.Assert.False(remoteNamedViewCtx:HasUnsupportedRemoteOptions)
    Xunit.Assert.Equal("remote", remoteNamedViewCtx:Name)
    Xunit.Assert.True(ParserHasTokenType(remoteNamedViewTokens, "remote", XTokenType.ID))

    // Unsupported SELECT TO targets and display options promote when matched.
    VAR toTargetCases := List<KeyValuePair<STRING, XTokenType>>{}
    toTargetCases:Add(KeyValuePair<STRING, XTokenType>{"fIlE", XTokenType.FILE})
    toTargetCases:Add(KeyValuePair<STRING, XTokenType>{"pRiNtEr", XTokenType.PRINTER})
    toTargetCases:Add(KeyValuePair<STRING, XTokenType>{"sCrEeN", XTokenType.SCREEN})
    FOREACH VAR tc IN toTargetCases
        VAR toks := XSqlLexer{"SELECT id FROM src TO " + tc:Key}:AllTokens()
        Xunit.Assert.True(ParserHasTokenType(toks, tc:Key, XTokenType.ID))
        VAR p := SQLParser{XTokenList{toks}}
        Xunit.Assert.False(p:ParseSelectStatement(OUT VAR _))
        Xunit.Assert.True(ParserHasTokenType(toks, tc:Key, tc:Value))
    NEXT

    VAR displayCases := List<KeyValuePair<STRING, XTokenType>>{}
    displayCases:Add(KeyValuePair<STRING, XTokenType>{"pReFeReNcE", XTokenType.PREFERENCE})
    displayCases:Add(KeyValuePair<STRING, XTokenType>{"nOcOnSoLe", XTokenType.NOCONSOLE})
    displayCases:Add(KeyValuePair<STRING, XTokenType>{"pLaIn", XTokenType.PLAIN})
    displayCases:Add(KeyValuePair<STRING, XTokenType>{"nOwAiT", XTokenType.NOWAIT})
    FOREACH VAR dc IN displayCases
        VAR toks := XSqlLexer{"SELECT id FROM src " + dc:Key}:AllTokens()
        Xunit.Assert.True(ParserHasTokenType(toks, dc:Key, XTokenType.ID))
        VAR p := SQLParser{XTokenList{toks}}
        Xunit.Assert.False(p:ParseSelectStatement(OUT VAR _))
        Xunit.Assert.True(ParserHasTokenType(toks, dc:Key, dc:Value))
    NEXT

    // 2. CAST target data-type token promotion across all 11 types and aliases.
    VAR castCases := List<Tuple<STRING, XTokenType, STRING>>{}
    castCases:Add(Tuple.Create("c", XTokenType.TYPE_CHAR, "C"))
    castCases:Add(Tuple.Create("ChAr", XTokenType.TYPE_CHAR, "C"))
    castCases:Add(Tuple.Create("CHARACTER", XTokenType.TYPE_CHAR, "C"))
    castCases:Add(Tuple.Create("v", XTokenType.TYPE_VARCHAR, "V"))
    castCases:Add(Tuple.Create("VARCHAR", XTokenType.TYPE_VARCHAR, "V"))
    castCases:Add(Tuple.Create("n", XTokenType.TYPE_NUMERIC, "N"))
    castCases:Add(Tuple.Create("NUM", XTokenType.TYPE_NUMERIC, "N"))
    castCases:Add(Tuple.Create("NUMERIC", XTokenType.TYPE_NUMERIC, "N"))
    castCases:Add(Tuple.Create("i", XTokenType.TYPE_INTEGER, "I"))
    castCases:Add(Tuple.Create("INT", XTokenType.TYPE_INTEGER, "I"))
    castCases:Add(Tuple.Create("INTEGER", XTokenType.TYPE_INTEGER, "I"))
    castCases:Add(Tuple.Create("f", XTokenType.TYPE_FLOAT, "F"))
    castCases:Add(Tuple.Create("FLOAT", XTokenType.TYPE_FLOAT, "F"))
    castCases:Add(Tuple.Create("b", XTokenType.TYPE_DOUBLE, "B"))
    castCases:Add(Tuple.Create("DOUBLE", XTokenType.TYPE_DOUBLE, "B"))
    castCases:Add(Tuple.Create("y", XTokenType.TYPE_CURRENCY, "Y"))
    castCases:Add(Tuple.Create("CURRENCY", XTokenType.TYPE_CURRENCY, "Y"))
    castCases:Add(Tuple.Create("d", XTokenType.TYPE_DATE, "D"))
    castCases:Add(Tuple.Create("DATE", XTokenType.TYPE_DATE, "D"))
    castCases:Add(Tuple.Create("t", XTokenType.TYPE_DATETIME, "T"))
    castCases:Add(Tuple.Create("DATETIME", XTokenType.TYPE_DATETIME, "T"))
    castCases:Add(Tuple.Create("l", XTokenType.TYPE_LOGICAL, "L"))
    castCases:Add(Tuple.Create("LOGICAL", XTokenType.TYPE_LOGICAL, "L"))
    castCases:Add(Tuple.Create("m", XTokenType.TYPE_MEMO, "M"))
    castCases:Add(Tuple.Create("MEMO", XTokenType.TYPE_MEMO, "M"))
    FOREACH VAR cc IN castCases
        VAR castToks := XSqlLexer{"CAST(val AS " + cc:Item1 + ")"}:AllTokens()
        Xunit.Assert.Equal(XTokenType.ID, castToks[4]:Type)
        VAR castExpr := SQLParser{XTokenList{castToks}}:ParseExpressionContext()
        Xunit.Assert.IsType<SqlCastExpressionContext>(castExpr)
        VAR castNode := (SqlCastExpressionContext)castExpr
        Xunit.Assert.Equal(cc:Item2, castNode:TargetTypeToken)
        Xunit.Assert.Equal(cc:Item3, castNode:TargetType)
        Xunit.Assert.Equal(cc:Item2, castToks[4]:Type)
    NEXT

    LOCAL badCastRejected := FALSE AS LOGIC
    TRY
        ParseSqlExpressionForTest("CAST(val AS BOGUSTYPE)")
    CATCH AS ArgumentException
        badCastRejected := TRUE
    END TRY
    Xunit.Assert.True(badCastRejected)

    // 3. Built-in VFP pure & volatile scalar functions promote only when called; UDFs stay ID.
    VAR fnCases := List<KeyValuePair<STRING, XTokenType>>{}
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"UPPER(a)", XTokenType.FN_UPPER})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"LEFT(a, 2)", XTokenType.FN_LEFT})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"RIGHT(a, 2)", XTokenType.FN_RIGHT})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"ASC(a)", XTokenType.FN_ASC})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"MOD(a, 2)", XTokenType.FN_MOD})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"rOuNd(a, 2)", XTokenType.FN_ROUND})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"EXP(a)", XTokenType.FN_EXP})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"DTOS(d)", XTokenType.FN_DTOS})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"DTOT(d)", XTokenType.FN_DTOT})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"TTOD(t)", XTokenType.FN_TTOD})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"STOD('20250101')", XTokenType.FN_STOD})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"WEEK(d)", XTokenType.FN_WEEK})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"BINTOC(n)", XTokenType.FN_BINTOC})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"LIKE('A*', a)", XTokenType.FN_LIKE})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"DATE(2025, 1, 1)", XTokenType.FN_DATE})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"DATE()", XTokenType.FN_DATE})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"DATETIME(2025, 1, 1, 0, 0, 0)", XTokenType.FN_DATETIME})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"DATETIME()", XTokenType.FN_DATETIME})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"DELETED()", XTokenType.FN_DELETED})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"RECNO()", XTokenType.FN_RECNO})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"ALIAS()", XTokenType.FN_ALIAS})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"SELECT()", XTokenType.FN_SELECT})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"EVALUATE('1')", XTokenType.FN_EVALUATE})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"EXECSCRIPT('RETURN 1')", XTokenType.FN_EXECSCRIPT})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"MIN(a, b)", XTokenType.MIN})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"MAX(a, b)", XTokenType.MAX})
    fnCases:Add(KeyValuePair<STRING, XTokenType>{"MyCustomUdf(a)", XTokenType.ID})
    FOREACH VAR fc IN fnCases
        VAR parsed := ParseSqlExpressionForTest(fc:Key)
        Xunit.Assert.IsType<SqlFunctionCallExpressionContext>(parsed)
        VAR call := (SqlFunctionCallExpressionContext)parsed
        Xunit.Assert.Equal(fc:Value, call:FunctionToken:Type)
    NEXT
    // Promoted function tokens must never collide with arithmetic or join/alias operators.
    Xunit.Assert.False(XTokenType.FN_MOD:IsArithmeticOperator())
    Xunit.Assert.False(XTokenType.FN_EXP:IsArithmeticOperator())
    Xunit.Assert.NotEqual(XTokenType.ALIAS, XTokenType.FN_ALIAS)
    Xunit.Assert.NotEqual(XTokenType.LEFT, XTokenType.FN_LEFT)
    Xunit.Assert.NotEqual(XTokenType.LIKE, XTokenType.FN_LIKE)
    Xunit.Assert.NotEqual(XTokenType.SELECT, XTokenType.FN_SELECT)

    // 4. Identifier safety: promoted words remain IDs outside their grammar/call positions,
    //    and coexist cleanly with promoted uses in the same SQL statement.
    VAR idOnlyTokens := XSqlLexer{ ;
        "SELECT nodup, sql, remote, connection, share, file, printer, screen, plain, nowait, " + ;
        "noconsole, preference, upper, deleted, date, datetime, mod, exp, alias, char, int, memo " + ;
        "FROM date AS left"}:AllTokens()
    VAR idOnlyParser := SQLParser{XTokenList{idOnlyTokens}}
    Xunit.Assert.True(idOnlyParser:ParseSelectStatement(OUT VAR idOnlyCtx), idOnlyParser:Error)
    Xunit.Assert.Equal(22, idOnlyCtx:SelectList:Count)
    FOREACH VAR word IN <STRING>{"nodup", "sql", "remote", "connection", "share", "file", "printer", ;
        "screen", "plain", "nowait", "noconsole", "preference", "upper", "deleted", "date", ;
        "datetime", "mod", "exp", "alias", "char", "int", "memo", "left"}
        Xunit.Assert.True(ParserHasTokenType(idOnlyTokens, word, XTokenType.ID), "Expected ID for " + word)
    NEXT

    VAR mixedSql := ;
        "SELECT DATE(2025, 6, 15) AS date, UPPER(upper) AS upper, LEFT(left, 2) AS left, " + ;
        "CAST(id AS DATE) AS dt, LIKE('A*', upper) AS pat " + ;
        "FROM date AS left LEFT JOIN right AS right ON left.id = right.id " + ;
        "WHERE upper LIKE 'A%' AND !DELETED() ORDER BY left.id ASC"
    VAR mixedTokens := XSqlLexer{mixedSql}:AllTokens()
    VAR mixedParser := SQLParser{XTokenList{mixedTokens}}
    Xunit.Assert.True(mixedParser:ParseSelectStatement(OUT VAR mixedCtx), mixedParser:Error)
    Xunit.Assert.Equal(5, mixedCtx:SelectList:Count)
    Xunit.Assert.Equal(XTokenType.FN_DATE, ((SqlFunctionCallExpressionContext)mixedCtx:SelectList[0]):FunctionToken:Type)
    Xunit.Assert.Equal("date", mixedCtx:FieldSelectionList[0]:Alias)
    Xunit.Assert.Equal(XTokenType.FN_UPPER, ((SqlFunctionCallExpressionContext)mixedCtx:SelectList[1]):FunctionToken:Type)
    Xunit.Assert.Equal(XTokenType.FN_LEFT, ((SqlFunctionCallExpressionContext)mixedCtx:SelectList[2]):FunctionToken:Type)
    Xunit.Assert.Equal(XTokenType.TYPE_DATE, ((SqlCastExpressionContext)mixedCtx:SelectList[3]):TargetTypeToken)
    Xunit.Assert.Equal(XTokenType.FN_LIKE, ((SqlFunctionCallExpressionContext)mixedCtx:SelectList[4]):FunctionToken:Type)
    Xunit.Assert.Equal(FoxSelectJoinKind.Left, mixedCtx:Joins[0]:Kind)
    Xunit.Assert.IsType<SqlLogicExpressionContext>(mixedCtx:WhereClause)
    VAR whereLogic := (SqlLogicExpressionContext)mixedCtx:WhereClause
    Xunit.Assert.IsType<SqlLikeExpressionContext>(whereLogic:Left)
    VAR delPrefix := (SqlPrefixExpressionContext)whereLogic:Right
    Xunit.Assert.Equal(XTokenType.FN_DELETED, ((SqlFunctionCallExpressionContext)delPrefix:Expr):FunctionToken:Type)

    // CREATE TABLE accepts promoted words as column names without collision.
    VAR ddlIdParser := SQLParser.FromCommand( ;
        "CREATE TABLE cfg (nodup L, sql C(10), remote L, connection C(10), share L, " + ;
        "date D, datetime T, upper C(10), deleted L, char C(5), int I, memo M)")
    Xunit.Assert.True(ddlIdParser:ParseCreateTable(OUT VAR ddlIdCtx), ddlIdParser:Error)
    Xunit.Assert.Equal(12, ddlIdCtx:Columns:Count)

    // 5. SqlFunctionClassification consistency between XTokenType and STRING overloads.
    FOREACH VAR purePair IN <Tuple<XTokenType, STRING, INT>>{ ;
        Tuple.Create(XTokenType.FN_UPPER, "UPPER", 1), ;
        Tuple.Create(XTokenType.FN_LEFT, "LEFT", 2), ;
        Tuple.Create(XTokenType.FN_MOD, "MOD", 2), ;
        Tuple.Create(XTokenType.FN_STOD, "STOD", 1), ;
        Tuple.Create(XTokenType.FN_WEEK, "WEEK", 1), ;
        Tuple.Create(XTokenType.FN_LIKE, "LIKE", 2), ;
        Tuple.Create(XTokenType.FN_BINTOC, "BINTOC", 1), ;
        Tuple.Create(XTokenType.ISNULL, "ISNULL", 1), ;
        Tuple.Create(XTokenType.INLIST, "INLIST", 3), ;
        Tuple.Create(XTokenType.BETWEEN, "BETWEEN", 3), ;
        Tuple.Create(XTokenType.MIN, "MIN", 2), ;
        Tuple.Create(XTokenType.MAX, "MAX", 2), ;
        Tuple.Create(XTokenType.FN_DATE, "DATE", 3), ;
        Tuple.Create(XTokenType.FN_DATETIME, "DATETIME", 6) }
        Xunit.Assert.True(SqlFunctionClassification.IsPureFunction(purePair:Item1, purePair:Item3), purePair:Item2)
        Xunit.Assert.True(SqlFunctionClassification.IsPureFunction(purePair:Item2, purePair:Item3), purePair:Item2)
    NEXT
    FOREACH VAR volatilePair IN <Tuple<XTokenType, STRING, INT>>{ ;
        Tuple.Create(XTokenType.FN_DATE, "DATE", 0), ;
        Tuple.Create(XTokenType.FN_DATETIME, "DATETIME", 0), ;
        Tuple.Create(XTokenType.FN_DELETED, "DELETED", 0), ;
        Tuple.Create(XTokenType.FN_RECNO, "RECNO", 0), ;
        Tuple.Create(XTokenType.FN_SELECT, "SELECT", 0), ;
        Tuple.Create(XTokenType.FN_ALIAS, "ALIAS", 0), ;
        Tuple.Create(XTokenType.FN_EVALUATE, "EVALUATE", 1), ;
        Tuple.Create(XTokenType.FN_TYPE, "TYPE", 1), ;
        Tuple.Create(XTokenType.FN_RAND, "RAND", 0), ;
        Tuple.Create(XTokenType.ID, "MyCustomUdf", 1), ;
        Tuple.Create(XTokenType.UNRECOGNIZED, "", 0) }
        Xunit.Assert.False(SqlFunctionClassification.IsPureFunction(volatilePair:Item1, volatilePair:Item3), volatilePair:Item2)
        Xunit.Assert.False(SqlFunctionClassification.IsPureFunction(volatilePair:Item2, volatilePair:Item3), volatilePair:Item2)
    NEXT
    RETURN
