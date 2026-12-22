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
        IF !SELF:ParseDmlTail("DELETE", OUT VAR predicate)
            RETURN FALSE
        ENDIF
        stmt:WhereClause := predicate
        RETURN TRUE

    PRIVATE METHOD ParseDmlTail(command AS STRING, predicate OUT SqlExpressionContext) AS LOGIC
        predicate := NULL
        IF SELF:Expect(XTokenType.WHERE)
            predicate := SELF:ParseExpressionContext()
            IF predicate == NULL
                SELF:SetError("Expected " + command + " WHERE expression")
                RETURN FALSE
            ENDIF
        ENDIF
        IF !SELF:Eos() .AND. !SELF:Eoi()
            SELF:SetError(IIF(command == "DELETE", "Expected Where clause or EOS", "Unexpected token after UPDATE"))
            RETURN FALSE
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
        REPEAT
            VAR qualified := SELF:La1 == XTokenType.ID .AND. (SELF:La2 == XTokenType.DOT .OR. SELF:La2 == XTokenType.ALIAS)
            IF qualified
                VAR qualifier := SELF:ConsumeAndGetText()
                SELF:Consume()
                IF !String.Equals(qualifier, tableName, StringComparison.OrdinalIgnoreCase)
                    THROW Error{"Invalid SET expression in UPDATE, '" + qualifier + "' is not a target table"} { SubCode := 2149u }
                ENDIF
            ENDIF
            IF !IIF(qualified, SELF:TryPromoteIdentifier(), SELF:TryBareColumnName())
                SELF:SetError("Expected UPDATE column")
                RETURN FALSE
            ENDIF
            VAR column := SELF:ConsumeAndGetText()
            IF ! SELF:Expect(XTokenType.EQ)
                SELF:SetError("Expected '='")
                RETURN FALSE
            ENDIF
            var expr := SELF:ParseExpressionContext()
            stmt:ColumnList:Add(column)
            stmt:ValueList:Add(expr)
        UNTIL !SELF:Expect(XTokenType.COMMA)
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
        IF !SELF:ParseDmlTail("UPDATE", OUT VAR predicate)
            RETURN FALSE
        ENDIF
        stmt:WhereClause := predicate
        RETURN TRUE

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
            REPEAT
                IF !SELF:TryPromoteIdentifier()
                    SELF:SetError("Expected INSERT column")
                    RETURN FALSE
                ENDIF
                stmt:ColumnList:Add(SELF:ConsumeAndGetText())
            UNTIL !SELF:Expect(XTokenType.COMMA)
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

END CLASS
END NAMESPACE
