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

    PRIVATE METHOD MatchUnsupportedSelectDisplayOption(nToken AS LONG) AS XTokenType
        RETURN SELF:IdentifierTokenType(nToken, ;
            XTokenType.PREFERENCE, XTokenType.NOCONSOLE, XTokenType.PLAIN, XTokenType.NOWAIT)

    PRIVATE METHOD RejectUnsupportedSelectOutputOption() AS LOGIC
        IF SELF:Matches(XTokenType.TO)
            VAR targetType := SELF:IdentifierTokenType(2, XTokenType.FILE, XTokenType.PRINTER, XTokenType.SCREEN)
            IF targetType != XTokenType.UNRECOGNIZED
                SELF:Promote(2, targetType)
                SELF:SetError("SELECT TO " + targetType:ToString() + " is not supported", SELF:Lt1)
            ELSE
                SELF:SetError("SELECT TO output clauses are not supported", SELF:Lt1)
            ENDIF
            RETURN FALSE
        ENDIF
        VAR displayOption := SELF:MatchUnsupportedSelectDisplayOption(1)
        IF displayOption != XTokenType.UNRECOGNIZED
            SELF:Promote(1, displayOption)
            SELF:SetError("SELECT " + displayOption:ToString() + " option is not supported", SELF:Lt1)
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
        IF SELF:Expect(XTokenType.ORDER)
            IF !SELF:Expect(XTokenType.BY)
                SELF:SetError("Expected BY after ORDER")
                RETURN FALSE
            ENDIF
            DO WHILE TRUE
                LOCAL orderExpression AS SqlExpressionContext
                VAR previousOrderBy := SELF:_parsingOrderBy
                TRY
                    SELF:_parsingOrderBy := TRUE
                    orderExpression := SELF:ParseExpressionContext()
                FINALLY
                    SELF:_parsingOrderBy := previousOrderBy
                END TRY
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

    PRIVATE METHOD IsIntoTarget(offset AS INT) AS LOGIC
        VAR target := SELF:Lt(offset)
        RETURN target != NULL .AND. (target:Type == XTokenType.CURSOR .OR. target:Type == XTokenType.TABLE .OR. ;
            SELF:IdentifierTokenType(offset, XTokenType.ARRAY, XTokenType.DBF) != XTokenType.UNRECOGNIZED)

    PRIVATE METHOD TryPromotePredicateAlias() AS LOGIC
        SWITCH SELF:La1
        CASE XTokenType.IS
        CASE XTokenType.IN
        CASE XTokenType.LIKE
            IF SELF:La2 == XTokenType.COMMA .OR. (SELF:La2 == XTokenType.INTO .AND. SELF:IsIntoTarget(3)) .OR. ;
               (SELF:La2 == XTokenType.FROM .AND. (SELF:La3 == XTokenType.ID .OR. ;
                SELF:La3 == XTokenType.LPAREN .OR. SELF:La3 == XTokenType.STRING_CONST))
                RETURN SELF:TryPromoteIdentifier()
            ENDIF
        END SWITCH
        RETURN FALSE

    PRIVATE METHOD ParseSelectList(stmt AS FoxSelectContext) AS LOGIC
        // After a comma even FROM and UNION can be field names.
        IF SELF:La1 == XTokenType.FROM .OR. SELF:La1 == XTokenType.UNION
            SELF:SetError("Expected SELECT projection")
            RETURN FALSE
        ENDIF
        REPEAT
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
                TRY
                    SELF:_parsingProjection := TRUE
                    expression := SELF:ParseExpressionContext()
                FINALLY
                    SELF:_parsingProjection := FALSE
                END TRY
            ENDIF

            IF SELF:Expect(XTokenType.AS)
                IF !SELF:ParseIdentifierName(OUT aliasName, TRUE)
                    SELF:SetError("Expected column alias after AS", SELF:Lt1)
                    RETURN FALSE
                ENDIF
            ELSEIF !isWildcard .AND. SELF:TryBareColumnName() .AND. ;
                   SELF:MatchUnsupportedSelectDisplayOption(1) == XTokenType.UNRECOGNIZED
                aliasName := SELF:ConsumeAndGetText()
            ENDIF

            stmt:SelectList:Add(expression)
            stmt:FieldSelectionList:Add(SqlFieldSelectionContext{} { Expression := expression, Alias := aliasName })
        UNTIL !SELF:Expect(XTokenType.COMMA)
        RETURN TRUE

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
        IF SELF:Expect(XTokenType.GROUP)
            IF !SELF:Expect(XTokenType.BY)
                SELF:SetError("Expected BY after GROUP")
                RETURN FALSE
            ENDIF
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

END CLASS
END NAMESPACE
