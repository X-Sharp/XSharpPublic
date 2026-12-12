//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests

    // REPLACE with an alias in the field name: alias.field and alias->field
    CLASS ReplaceAliasTests

        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            RegisterFoxMemVarSupport()
        END CONSTRUCTOR

        // curRa: 5 records, id 1..5. curRb: 3 records, x 1..3. curRa is selected, on record 3
        PRIVATE METHOD CreateCursors() AS VOID
            LOCAL i AS LONG
            CREATE CURSOR curRb (x N(4))
            FOR i := 1 TO 3
                INSERT INTO curRb VALUES (i)
            NEXT
            CREATE CURSOR curRa (id N(4), nombre C(10), notas M)
            FOR i := 1 TO 5
                INSERT INTO curRa VALUES (i, "ORIG", "memo")
            NEXT
            GO 3
        END METHOD

        // The names of the 5 records of curRa, separated by commas
        PRIVATE METHOD Names() AS STRING
            FIELD nombre
            LOCAL cResult := "" AS STRING
            LOCAL nOldRec := RECNO() AS DWORD
            LOCAL i AS LONG
            FOR i := 1 TO 5
                GO i
                cResult += IIF(i > 1, ",", "") + ALLTRIM(nombre)
            NEXT
            IF nOldRec <= RECCOUNT()
                GO nOldRec
            ENDIF
            RETURN cResult
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD ReplaceAliasFieldUpdatesCurrentRecord AS VOID
            SELF:CreateCursors()
            REPLACE curRa.nombre WITH "DOT"
            Assert.Equal("ORIG,ORIG,DOT,ORIG,ORIG", SELF:Names())
            REPLACE curRa->nombre WITH "ARROW"
            Assert.Equal("ORIG,ORIG,ARROW,ORIG,ORIG", SELF:Names())
            Assert.Equal((DWORD)3, RECNO())
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD ReplaceAliasFieldWithForUpdatesMatchingRecords AS VOID
            FIELD id
            SELF:CreateCursors()
            REPLACE curRa->nombre WITH "FOR" FOR id <= 2
            Assert.Equal("FOR,FOR,ORIG,ORIG,ORIG", SELF:Names())
            Assert.Equal(2, (INT) _TALLY)
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD ReplaceAliasAndPlainFieldsTogether AS VOID
            FIELD id
            SELF:CreateCursors()
            REPLACE id WITH 70, curRa.nombre WITH "MIX"
            Assert.Equal(70, (INT) id)
            Assert.Equal("ORIG,ORIG,MIX,ORIG,ORIG", SELF:Names())
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD ReplaceAliasFieldOfOtherAreaWritesItsCurrentRecord AS VOID
            SELF:CreateCursors()
            SELECT curRb
            GO 2
            REPLACE curRa.nombre WITH "OTHER"
            Assert.Equal("curRb", Alias(), StringComparer.OrdinalIgnoreCase)
            Assert.Equal((DWORD)2, RECNO())
            SELECT curRa
            Assert.Equal("ORIG,ORIG,OTHER,ORIG,ORIG", SELF:Names())
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD ReplaceAllAliasFieldOfOtherAreaScansTheSelectedArea AS VOID
            SELF:CreateCursors()
            SELECT curRb
            REPLACE ALL curRa.nombre WITH "ALL"
            // the scope is curRb: its 3 records, and the value goes to the current record of curRa
            Assert.Equal(3, (INT) _TALLY)
            SELECT curRa
            Assert.Equal("ORIG,ORIG,ALL,ORIG,ORIG", SELF:Names())
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD ReplaceAliasFieldWithSelectedAreaAtEofWritesNothing AS VOID
            SELF:CreateCursors()
            SELECT curRb
            GO BOTTOM
            SKIP
            REPLACE curRa.nombre WITH "EOF"
            SELECT curRa
            Assert.Equal("ORIG,ORIG,ORIG,ORIG,ORIG", SELF:Names())
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD ReplaceAliasFieldInOtherArea AS VOID
            FIELD x
            SELF:CreateCursors()
            curRb->(DbGoto(2))
            REPLACE curRb.x WITH 99 IN curRb
            Assert.Equal(99, (INT) curRb->x)
            Assert.Equal("curRa", Alias(), StringComparer.OrdinalIgnoreCase)
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD ReplaceAliasAdditiveAppendsToMemo AS VOID
            FIELD notas
            SELF:CreateCursors()
            REPLACE curRa.notas WITH "+add" ADDITIVE
            Assert.Equal("memo+add", ALLTRIM(notas))
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD ReplaceUnknownAliasThrows AS VOID
            SELF:CreateCursors()
            Assert.Throws(typeof(XSharp.Error), { => SELF:ReplaceUnknownAlias() })
            Assert.Equal("ORIG,ORIG,ORIG,ORIG,ORIG", SELF:Names())
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD ReplaceAdditiveUnknownFieldThrows AS VOID
            SELF:CreateCursors()
            Assert.Throws(typeof(XSharp.Error), { => SELF:ReplaceAdditiveUnknownField() })
        END METHOD

        PRIVATE METHOD ReplaceUnknownAlias() AS VOID
            REPLACE nosuchalias.nombre WITH "X"
        END METHOD

        PRIVATE METHOD ReplaceAdditiveUnknownField() AS VOID
            REPLACE nosuchfield WITH "X" ADDITIVE
        END METHOD

    END CLASS

END NAMESPACE
