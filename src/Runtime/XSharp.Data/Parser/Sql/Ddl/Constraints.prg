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
END CLASS
END NAMESPACE
