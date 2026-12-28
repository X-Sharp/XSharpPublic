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
END CLASS
END NAMESPACE
