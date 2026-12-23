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
                   (!allowSelectOptions .OR. SELF:MatchUnsupportedSelectDisplayOption(1) == XTokenType.UNRECOGNIZED)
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
               (!allowSelectOptions .OR. SELF:MatchUnsupportedSelectDisplayOption(1) == XTokenType.UNRECOGNIZED)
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

END CLASS
END NAMESPACE
