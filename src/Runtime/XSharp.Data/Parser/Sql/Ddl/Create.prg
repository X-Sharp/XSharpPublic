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
            IF SELF:Expect(XTokenType.EQ) .AND. SELF:ExpectAndGet(XTokenType.NUMERIC_CONST, OUT VAR nCP) .AND. Int32.TryParse(nCP:Text, OUT VAR cp)
                table:HasCodePage := TRUE
                table:CodePage := cp
            ELSE
                SELF:SetError("Expected code page")
                RETURN FALSE
            ENDIF
        ENDIF
        IF SELF:Expect(XTokenType.LPAREN)
            // read fields
            DO WHILE !SELF:Eoi()
                IF SELF:Expect(XTokenType.CHECK)
                    IF table:RuleExpression != NULL
                        SELF:SetError("Only one record CHECK rule is allowed", SELF:Lt1)
                        RETURN FALSE
                    ENDIF
                    table:RuleExpression := SELF:ParseDdlExpression()
                    IF table:RuleExpression == NULL
                        RETURN FALSE
                    ENDIF
                    IF SELF:Expect(XTokenType.ERROR)
                        table:RuleText := SELF:ParseDdlExpression()?:ToString()
                        IF String.IsNullOrEmpty(table:RuleText)
                            RETURN FALSE
                        ENDIF
                    ENDIF
                ELSEIF SELF:Matches(XTokenType.PRIMARY) .OR. SELF:Matches(XTokenType.UNIQUE) .OR. SELF:Matches(XTokenType.FOREIGN)
                    IF !SELF:ParseConstraints(SELF:Lt1, table)
                        RETURN FALSE
                    ENDIF
                ELSEIF !SELF:ParseColumn(table:Columns, TRUE)
                    RETURN FALSE
                ENDIF
                IF !SELF:Expect(XTokenType.COMMA)
                    EXIT
                ENDIF
            ENDDO
            IF !SELF:Expect(XTokenType.RPAREN) .OR. table:Columns:Count == 0
                SELF:SetError("Expected complete column list")
                RETURN FALSE
            ENDIF
        ELSEIF SELF:Expect(XTokenType.FROM) .AND. SELF:TryPromote(OUT VAR _, XTokenType.ARRAY) .AND. ;
               SELF:ExpectAndGet(XTokenType.ID, OUT VAR sourceArray)
            table:ArrayName := sourceArray:Text
        ELSE
            SELF:SetError("Expected field list or FROM ARRAY")
            RETURN FALSE
        ENDIF
        IF !SELF:Eos()
            SELF:SetError("Unexpected token after CREATE", SELF:Lt1)
            RETURN FALSE
        ENDIF
        RETURN SELF:PrepareCreateColumns(table)

    METHOD ParseCreateViewStatement(stmt OUT FoxCreateViewContext) AS LOGIC
        stmt := FoxCreateViewContext{}
        IF !SELF:Expect(XTokenType.CREATE)
            SELF:SetError("Expected CREATE", SELF:Lt1)
            RETURN FALSE
        ENDIF
        SELF:TryPromote(OUT VAR _, XTokenType.SQL)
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
            IF SELF:TryPromote(OUT VAR _, XTokenType.REMOTE, XTokenType.CONNECTION, XTokenType.SHARE)
                stmt:HasUnsupportedRemoteOptions := TRUE
            ELSE
                SELF:Consume()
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
END CLASS
END NAMESPACE
