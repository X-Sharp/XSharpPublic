//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Linq
USING System.Collections.Generic
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Parsers

PARTIAL CLASS SQLParser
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
        IF !SELF:ParseColumnDimensions(sqlField) .OR. !SELF:ParseColumnAttributes(sqlField, lTable)
            RETURN FALSE
        ENDIF
        sqlField:Validate()
        RETURN TRUE

    PRIVATE METHOD ParseColumnDimensions(sqlField AS FoxColumnContext) AS LOGIC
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
        RETURN TRUE

    PRIVATE METHOD ParseColumnAttributes(sqlField AS FoxColumnContext, lTable AS LOGIC) AS LOGIC
        VAR declared := HashSet<XTokenType>{}
        DO WHILE !SELF:Eoi() .AND. SELF:La1 != XTokenType.RPAREN .AND. SELF:La1 != XTokenType.COMMA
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
                IF !SELF:ParseColumnCheck(sqlField)
                    RETURN FALSE
                ENDIF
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
                IF !SELF:ParseColumnReference(sqlField)
                    RETURN FALSE
                ENDIF
            CASE XTokenType.NOCPTRANS
                SELF:Consume()
                sqlField:Flags |= DBFFieldFlags.Binary
            OTHERWISE
                SELF:SetError("Unexpected token ", SELF:Lt1)
                RETURN FALSE
            END SWITCH
        ENDDO
        RETURN SELF:ValidColumnAttributes(sqlField)

    PRIVATE METHOD ParseColumnCheck(sqlField AS FoxColumnContext) AS LOGIC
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
        ENDIF
        RETURN TRUE

    PRIVATE METHOD ParseColumnReference(sqlField AS FoxColumnContext) AS LOGIC
        SELF:Consume()
        IF !SELF:ExpectAndGet(XTokenType.ID, OUT VAR foreignTable)
            SELF:SetError("Expected Foreign TableName")
            RETURN FALSE
        ENDIF
        sqlField:Foreign := foreignTable:Text
        IF SELF:TryPromote(OUT VAR _, XTokenType.TAG)
            IF !SELF:ExpectAndGet(XTokenType.ID, OUT VAR foreignTag)
                SELF:SetError("Expected TagName")
                RETURN FALSE
            ENDIF
            sqlField:ForeignTag := foreignTag:Text
        ENDIF
        RETURN TRUE
END CLASS
END NAMESPACE
