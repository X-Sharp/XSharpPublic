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
    PRIVATE METHOD ParseDdlExpression() AS SqlExpressionContext
        TRY
            RETURN SELF:ParseExpressionContext()
        CATCH failure AS ArgumentException
            SELF:SetError(failure:Message, SELF:Lt1)
            RETURN NULL
        END TRY

    METHOD ParseConstraints(token AS XToken, table AS FoxCreateTableContext, altering := FALSE AS LOGIC) AS LOGIC
        // Consume table-level PRIMARY KEY / UNIQUE / FOREIGN KEY / REFERENCES
        // constraints cleanly so ParseCreateCursorTable always advances.
        LOCAL primary := SELF:Expect(XTokenType.PRIMARY) AS LOGIC
        IF primary .OR. SELF:Expect(XTokenType.UNIQUE)
            IF primary .AND. !SELF:Expect(XTokenType.KEY)
                SELF:SetError("Expected KEY after PRIMARY", SELF:Lt1)
                RETURN FALSE
            ENDIF
            VAR keyExpr := SELF:ParseDdlExpression()
            IF keyExpr == NULL
                SELF:SetError("Expected key expression after PRIMARY KEY", SELF:Lt1)
                RETURN FALSE
            ENDIF
            VAR key := FoxKeyContext{}
            key:Expression := keyExpr:ToString():Trim()
            key:Primary := primary
            IF altering .AND. !SELF:ParseAlterFilter(key)
                RETURN FALSE
            ENDIF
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
            VAR key := FoxKeyContext{}
            IF !altering .OR. SELF:IdentifierTokenType(1, XTokenType.TAG) != XTokenType.TAG
                VAR fkExpr := SELF:ParseDdlExpression()
                IF fkExpr == NULL
                    SELF:SetError("Expected key expression after FOREIGN KEY", SELF:Lt1)
                    RETURN FALSE
                ENDIF
                key:Expression := fkExpr:ToString():Trim()
                IF altering .AND. !SELF:ParseAlterFilter(key)
                    RETURN FALSE
                ENDIF
            ENDIF
            IF !SELF:TryPromote(OUT VAR _, XTokenType.TAG) .OR. !SELF:ExpectAndGet(XTokenType.ID, OUT VAR childTag)
                SELF:SetError("Expected child TAG in FOREIGN KEY", SELF:Lt1)
                RETURN FALSE
            ENDIF
            key:Tag := childTag:Text
            IF SELF:TryPromote(OUT VAR _, XTokenType.NODUP)
                key:NoDup := TRUE
            ENDIF
            IF !SELF:ParseKeyCollation(OUT VAR collation)
                RETURN FALSE
            ENDIF
            key:Collation := collation
            IF !SELF:Expect(XTokenType.REFERENCES)
                SELF:SetError("Expected REFERENCES in FOREIGN KEY constraint", SELF:Lt1)
                RETURN FALSE
            ENDIF
            IF !SELF:ParseTableName(OUT VAR parent) .OR. String.IsNullOrWhiteSpace(parent)
                SELF:SetError("Expected referenced table name after REFERENCES", SELF:Lt1)
                RETURN FALSE
            ENDIF
            key:ParentTable := parent
            IF SELF:TryPromote(OUT VAR _, XTokenType.TAG)
                IF !SELF:ExpectAndGet(XTokenType.ID, OUT VAR parentTag)
                    SELF:SetError("Expected tag name after REFERENCES TAG", SELF:Lt1)
                    RETURN FALSE
                ENDIF
                key:ParentTag := parentTag:Text
            ENDIF
            IF String.IsNullOrEmpty(key:Expression) .AND. (key:NoDup .OR. key:Collation != NULL)
                SELF:SetError("Cannot redefine an existing foreign key tag without an expression")
                RETURN FALSE
            ENDIF
            table:Keys:Add(key)
            RETURN TRUE
        ENDIF
        SELF:SetError("Unsupported table constraint in CREATE TABLE", token)
        RETURN FALSE

    PRIVATE METHOD ParseAlterFilter(key AS FoxKeyContext) AS LOGIC
        IF SELF:TryPromote(OUT VAR _, XTokenType.FOR)
            key:FilterExpression := SELF:ParseDdlExpression()?:ToString()
            RETURN !String.IsNullOrEmpty(key:FilterExpression)
        ENDIF
        RETURN TRUE

    PRIVATE METHOD ParseKeyCollation(collation OUT STRING) AS LOGIC
        collation := NULL
        IF SELF:Expect(XTokenType.COLLATE)
            IF !SELF:Matches(XTokenType.ID) .AND. !SELF:Matches(XTokenType.STRING_CONST)
                SELF:SetError("Expected collation name after COLLATE", SELF:Lt1)
                RETURN FALSE
            ENDIF
            collation := SELF:ConsumeAndGet():Text:Trim(e"\"'":ToCharArray())
            RETURN !String.IsNullOrWhiteSpace(collation)
        ENDIF
        RETURN TRUE

    PRIVATE _parsingAutoIncrement AS LOGIC

    PRIVATE METHOD ParseAutoIncrementOption(expression OUT SqlExpressionContext, value OUT LONG, isStep AS LOGIC) AS LOGIC
        SELF:_parsingAutoIncrement := TRUE
        TRY
            expression := SELF:ParseDdlExpression()
        FINALLY
            SELF:_parsingAutoIncrement := FALSE
        END TRY
        value := 1
        IF expression == NULL
            RETURN FALSE
        ENDIF

        // Preserve the parsed metadata for ordinary integer literals. All other
        // values are resolved in the caller's work area after parsing the DDL.
        VAR operand := expression
        LOCAL sign := 1 AS INT
        IF operand IS SqlPrefixExpressionContext VAR prefix .AND. ;
           (prefix:Op:Type == XTokenType.MINUS .OR. prefix:Op:Type == XTokenType.PLUS)
            operand := prefix:Expr
            sign := IIF(prefix:Op:Type == XTokenType.MINUS, -1, 1)
        ENDIF
        IF operand IS SqlLiteralExpressionContext VAR literal .AND. literal:Token:Type == XTokenType.NUMERIC_CONST .AND. ;
           Int32.TryParse(literal:Token:Text, OUT VAR number) .AND. ;
           (!isStep .OR. (sign > 0 .AND. number >= 1 .AND. number <= Byte.MaxValue))
            value := sign * number
            expression := NULL
        ENDIF
        RETURN TRUE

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
        VAR column := FoxColumnContext{}
        table:ColumnInfo := column
        IF SELF:TryPromote(OUT VAR _, XTokenType.ADD)
            IF SELF:La1 == XTokenType.PRIMARY .OR. SELF:La1 == XTokenType.UNIQUE .OR. SELF:La1 == XTokenType.FOREIGN
                VAR definition := FoxCreateTableContext{}
                IF !SELF:ParseConstraints(SELF:Lt1, definition, TRUE)
                    RETURN NULL
                ENDIF
                table:Mode := FoxAlterMode.AddKey
                table:Key := definition:Keys[0]
            ELSEIF !SELF:ParseAlterColumn(table, FoxAlterMode.AddColumn)
                RETURN NULL
            ENDIF
        ELSEIF SELF:Expect(XTokenType.ALTER)
            IF !SELF:ParseAlterColumn(table, FoxAlterMode.AlterColumn)
                RETURN NULL
            ENDIF
        ELSEIF SELF:TryPromote(OUT VAR _, XTokenType.RENAME)
            IF !SELF:TryPromote(OUT VAR _, XTokenType.COLUMN) .OR. !SELF:ExpectColumnName(OUT VAR oldId) .OR. ;
               !SELF:Expect(XTokenType.TO) .OR. !SELF:ExpectColumnName(OUT VAR newId)
                RETURN NULL
            ENDIF
            table:Mode := FoxAlterMode.RenameColumn
            column:Name := oldId:Text
            table:NewName := newId:Text
        ELSEIF SELF:La1 == XTokenType.SET .OR. (SELF:La1 == XTokenType.DROP .AND. SELF:La2 == XTokenType.CHECK)
            table:Mode := FoxAlterMode.AlterTable
            IF !SELF:ParseRuleChange(table)
                RETURN NULL
            ENDIF
        ELSEIF SELF:Expect(XTokenType.DROP)
            IF SELF:La1 == XTokenType.PRIMARY .OR. SELF:La1 == XTokenType.UNIQUE .OR. SELF:La1 == XTokenType.FOREIGN
                table:Mode := FoxAlterMode.DropKey
                VAR key := FoxKeyContext{}
                table:Key := key
                key:Primary := SELF:Expect(XTokenType.PRIMARY)
                VAR foreignKey := SELF:Expect(XTokenType.FOREIGN)
                IF key:Primary .OR. foreignKey
                    IF !SELF:Expect(XTokenType.KEY)
                        RETURN NULL
                    ENDIF
                ELSE
                    SELF:Consume()
                ENDIF
                IF !key:Primary
                    IF !SELF:TryPromote(OUT VAR _, XTokenType.TAG) .OR. !SELF:ExpectAndGet(XTokenType.ID, OUT VAR tag)
                        RETURN NULL
                    ENDIF
                    key:Tag := tag:Text
                    IF foreignKey
                        key:ParentTable := String.Empty
                        table:SaveTag := SELF:TryPromote(OUT VAR _, XTokenType.SAVE)
                    ENDIF
                ENDIF
            ELSE
                table:Mode := FoxAlterMode.DropColumn
                SELF:TryPromote(OUT VAR _, XTokenType.COLUMN)
                IF !SELF:ExpectColumnName(OUT VAR dropId)
                    RETURN NULL
                ENDIF
                column:Name := dropId:Text
            ENDIF
        ELSE
            RETURN NULL
        ENDIF
        table:NoValidate := SELF:TryPromote(OUT VAR _, XTokenType.NOVALIDATE)
        IF !SELF:Eos()
            SELF:SetError("Unexpected token after ALTER TABLE", SELF:Lt1)
            RETURN NULL
        ENDIF
        RETURN table

    PRIVATE METHOD ParseRuleChange(table AS FoxAlterTableContext) AS LOGIC
        VAR setting := SELF:Expect(XTokenType.SET)
        IF !setting .AND. !SELF:Expect(XTokenType.DROP)
            RETURN FALSE
        ENDIF
        VAR field := table:ColumnInfo
        IF table:Mode == FoxAlterMode.ModifyColumn .AND. !table:ChangeDefault .AND. SELF:Expect(XTokenType.DEFAULT)
            table:ChangeDefault := TRUE
            IF setting
                field:DefaultValue := SELF:ParseDdlExpression()?:ToString()
                RETURN !String.IsNullOrEmpty(field:DefaultValue)
            ENDIF
        ELSEIF !table:ChangeCheck .AND. SELF:Expect(XTokenType.CHECK)
            table:ChangeCheck := TRUE
            IF setting
                field:RuleExpression := SELF:ParseDdlExpression()?:ToString()
                IF String.IsNullOrEmpty(field:RuleExpression)
                    RETURN FALSE
                ENDIF
                IF SELF:Expect(XTokenType.ERROR)
                    field:RuleText := SELF:ParseDdlExpression()?:ToString()
                    RETURN !String.IsNullOrEmpty(field:RuleText)
                ENDIF
            ENDIF
        ELSE
            RETURN FALSE
        ENDIF
        RETURN TRUE

    PRIVATE METHOD ParseAlterColumn(table AS FoxAlterTableContext, mode AS FoxAlterMode) AS LOGIC
        table:Mode := mode
        SELF:TryPromote(OUT VAR _, XTokenType.COLUMN)
        IF mode == FoxAlterMode.AlterColumn .AND. SELF:TryPromoteIdentifier() .AND. ;
           (SELF:La2 == XTokenType.SET .OR. SELF:La2 == XTokenType.DROP .OR. SELF:La2 == XTokenType.NULL .OR. SELF:La2 == XTokenType.NOT)
            table:Mode := FoxAlterMode.ModifyColumn
            table:ColumnInfo:Name := SELF:ConsumeAndGet():Text
            VAR negative := SELF:Expect(XTokenType.NOT)
            table:ChangeNull := SELF:Expect(XTokenType.NULL)
            IF negative .AND. !table:ChangeNull
                RETURN FALSE
            ENDIF
            IF table:ChangeNull .AND. !negative
                table:ColumnInfo:Flags |= DBFFieldFlags.Nullable
            ENDIF
            DO WHILE SELF:La1 == XTokenType.SET .OR. SELF:La1 == XTokenType.DROP
                IF !SELF:ParseRuleChange(table)
                    RETURN FALSE
                ENDIF
            ENDDO
            RETURN TRUE
        ENDIF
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

    METHOD PrepareCreateColumns(table AS FoxCreateTableContext) AS LOGIC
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
            IF !SELF:ValidColumnAttributes(column)
                RETURN FALSE
            ENDIF
            column:Table := table
        next

        RETURN TRUE

    PRIVATE METHOD ValidColumnAttributes(column AS FoxColumnContext) AS LOGIC
        IF column:IsAutoIncrement .AND. (column:FieldType != DbFieldType.Integer .OR. column:IsNullable .OR. ;
           column:NextValue == Int32.MinValue .OR. column:StepValue < 1 .OR. column:StepValue > Byte.MaxValue)
            SELF:SetError("AUTOINC requires a nonnullable integer column")
            RETURN FALSE
        ENDIF
        RETURN TRUE

    METHOD ParseColumn(oColumns as List<FoxColumnContext>, lTable as LOGIC) AS LOGIC
        local lOk := FALSE as logic
        var sqlField := FoxColumnContext{}
        oColumns:Add(sqlField)
        IF !SELF:ExpectColumnName(OUT VAR name)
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
        sqlField:FieldType := XSharp.RDD.Support.RddFieldInfo.FindType(oType:Text)
        IF sqlField:FieldType == DbFieldType.Unknown
            SELF:SetError("Expected column type", oType)
            RETURN FALSE
        ENDIF
        VAR isDouble := sqlField:FieldType == DbFieldType.Double
        IF SELF:Expect(XTokenType.LPAREN)
            IF SELF:ExpectAndGet(XTokenType.NUMERIC_CONST, OUT VAR len) .AND. Int32.TryParse(len:Text, OUT VAR nLen)
                IF isDouble
                    // B(n) specifies decimal places. Validate supplies the fixed width.
                    IF nLen < 0 .OR. nLen > 18
                        SELF:SetError("Double decimals must be between 0 and 18", len)
                        RETURN FALSE
                    ENDIF
                    sqlField:Decimals := nLen
                ELSE
                    sqlField:Length := nLen
                ENDIF
            else
                SELF:SetError("Expected Length" ,len)
                RETURN FALSE
            endif
            IF !isDouble .AND. SELF:Expect(XTokenType.COMMA)
                IF SELF:ExpectAndGet(XTokenType.NUMERIC_CONST, OUT VAR dec) .AND. Int32.TryParse(dec:Text, OUT VAR nDec)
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
        ELSEIF isDouble
            sqlField:Decimals := (INT)RuntimeState.Decimals
        ENDIF
        VAR declared := HashSet<XTokenType>{}
        LOCAL done := FALSE AS LOGIC
        lOk := TRUE
        DO WHILE !done .and. ! SELF:Eoi() .and. SELF:La1 != XTokenType.RPAREN .and. SELF:La1 != XTokenType.COMMA
            IF SELF:IdentifierTokenType(1, XTokenType.NOVALIDATE) == XTokenType.NOVALIDATE
                EXIT
            ENDIF
            VAR attribute := SELF:La1
            IF attribute == XTokenType.NOT
                attribute := XTokenType.NULL
            ELSEIF attribute == XTokenType.PRIMARY
                attribute := XTokenType.UNIQUE
            ENDIF
            IF !declared:Add(attribute)
                SELF:SetError("Duplicate or conflicting column attribute", SELF:Lt1)
                RETURN FALSE
            ENDIF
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
                sqlField:RuleExpression := SELF:ParseDdlExpression()?:ToString()
                IF String.IsNullOrEmpty(sqlField:RuleExpression)
                    RETURN FALSE
                ENDIF
                IF SELF:Expect(XTokenType.ERROR)
                    sqlField:RuleText := SELF:ParseDdlExpression()?:ToString()
                    IF String.IsNullOrEmpty(sqlField:RuleText)
                        RETURN FALSE
                    ENDIF
                endif
                LOOP
            CASE XTokenType.AUTOINC
                SELF:Consume()
                sqlField:Flags |= DBFFieldFlags.AutoIncrement
                sqlField:NextValue := 1
                sqlField:StepValue := 1
                IF SELF:TryPromote(OUT VAR _, XTokenType.NEXTVALUE)
                    IF !SELF:ParseAutoIncrementOption(OUT sqlField:NextValueExpression, OUT sqlField:NextValue, FALSE)
                        RETURN FALSE
                    ENDIF
                    IF SELF:TryPromote(OUT VAR _, XTokenType.STEP) .AND. ;
                       !SELF:ParseAutoIncrementOption(OUT sqlField:StepExpression, OUT sqlField:StepValue, TRUE)
                        RETURN FALSE
                    ENDIF
                ENDIF
            CASE XTokenType.DEFAULT
                SELF:Consume()
                sqlField:DefaultValue := SELF:ParseDdlExpression()?:ToString()
                IF String.IsNullOrEmpty(sqlField:DefaultValue)
                    RETURN FALSE
                ENDIF
            CASE XTokenType.UNIQUE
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
            IF !SELF:ValidColumnAttributes(sqlField)
                RETURN FALSE
            ENDIF
            sqlField:Validate()
        endif
        return lOk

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
