//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests

    // REPLACE with ADDITIVE after the value of any field: REPLACE f1 WITH x ADDITIVE, f2 WITH y.
    // The expected values come from VFP 9.
    CLASS ReplaceAdditiveTests

        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            RegisterFoxMemVarSupport()
        END CONSTRUCTOR

        // curAb: 3 records, x 1..3, rmemo "b". curAa: 5 records, id 1..5. curAa is selected, on record 3
        PRIVATE METHOD CreateCursors() AS VOID
            LOCAL i AS LONG
            CREATE CURSOR curAb (x N(4), rmemo M)
            FOR i := 1 TO 3
                INSERT INTO curAb VALUES (i, "b")
            NEXT
            CREATE CURSOR curAa (id N(4), nombre C(10), notas M, notas2 M)
            FOR i := 1 TO 5
                INSERT INTO curAa VALUES (i, "ORIG", "memo", "m2")
            NEXT
            GO 3
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD AdditiveOnEveryField AS VOID
            FIELD notas, notas2
            SELF:CreateCursors()
            REPLACE notas WITH "+a" ADDITIVE, notas2 WITH "+b" ADDITIVE
            Assert.Equal("memo+a", ALLTRIM(notas))
            Assert.Equal("m2+b", ALLTRIM(notas2))
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD AdditiveOnLastField AS VOID
            FIELD id, notas
            SELF:CreateCursors()
            REPLACE id WITH 30, notas WITH "+c" ADDITIVE
            Assert.Equal(30, (INT) id)
            Assert.Equal("memo+c", ALLTRIM(notas))
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD AdditiveOnFirstField AS VOID
            FIELD nombre, notas
            SELF:CreateCursors()
            REPLACE notas WITH "+d" ADDITIVE, nombre WITH "FIRST"
            Assert.Equal("memo+d", ALLTRIM(notas))
            Assert.Equal("FIRST", ALLTRIM(nombre))
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD AdditiveWithAliasAndLocalValue AS VOID
            FIELD nombre, notas
            LOCAL cAdd := "+v" AS STRING
            SELF:CreateCursors()
            REPLACE curAa.notas WITH cAdd ADDITIVE, curAa->nombre WITH "ALIAS"
            Assert.Equal("memo+v", ALLTRIM(notas))
            Assert.Equal("ALIAS", ALLTRIM(nombre))
        END METHOD

        // VFP ignores ADDITIVE for a character field: the value replaces it
        [Fact, Trait("Category", "Replace")];
        METHOD AdditiveOnCharacterFieldReplaces AS VOID
            FIELD nombre, notas2
            SELF:CreateCursors()
            REPLACE nombre WITH "CHAR" ADDITIVE, notas2 WITH "+e" ADDITIVE
            Assert.Equal("CHAR", ALLTRIM(nombre))
            Assert.Equal("m2+e", ALLTRIM(notas2))
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD AdditiveOnFieldOfOtherArea AS VOID
            FIELD notas
            SELF:CreateCursors()
            REPLACE notas WITH "+f" ADDITIVE, curAb.rmemo WITH "+g" ADDITIVE
            Assert.Equal("memo+f", ALLTRIM(notas))
            Assert.Equal("b+g", ALLTRIM(curAb->rmemo))
            Assert.Equal("CURAA", Alias())
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD AdditiveWithForScope AS VOID
            FIELD nombre, notas, id
            SELF:CreateCursors()
            REPLACE notas WITH "+h" ADDITIVE, nombre WITH "SCOPE" FOR id <= 2
            Assert.Equal(2, (INT) _TALLY)
            GO 1
            Assert.Equal("memo+h", ALLTRIM(notas))
            Assert.Equal("SCOPE", ALLTRIM(nombre))
            GO 3
            Assert.Equal("memo", ALLTRIM(notas))
            Assert.Equal("ORIG", ALLTRIM(nombre))
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD AdditiveWithInClause AS VOID
            SELF:CreateCursors()
            SELECT curAb
            REPLACE notas WITH "+i" ADDITIVE, id WITH 40 IN curAa
            Assert.Equal("CURAB", Alias())
            Assert.Equal("memo+i", ALLTRIM(curAa->notas))
            Assert.Equal(40, (INT) curAa->id)
        END METHOD

        [Fact, Trait("Category", "Replace")];
        METHOD AdditiveWithAll AS VOID
            FIELD rmemo, x
            LOCAL i AS LONG
            SELF:CreateCursors()
            SELECT curAb
            REPLACE rmemo WITH "+j" ADDITIVE, x WITH 9 ALL
            Assert.Equal(3, (INT) _TALLY)
            FOR i := 1 TO 3
                GO i
                Assert.Equal("b+j", ALLTRIM(rmemo))
                Assert.Equal(9, (INT) x)
            NEXT
        END METHOD

        // The forms with one field, that had their own rules before
        [Fact, Trait("Category", "Replace")];
        METHOD AdditiveOnSingleField AS VOID
            FIELD notas, id
            SELF:CreateCursors()
            REPLACE notas WITH "+k" ADDITIVE
            Assert.Equal("memo+k", ALLTRIM(notas))
            REPLACE notas WITH "+l" ADDITIVE FOR id = 3
            // after a scope the record pointer is at EOF, like in VFP
            GO 3
            Assert.Equal("memo+k+l", ALLTRIM(notas))
            SELECT curAb
            REPLACE notas WITH "+m" ADDITIVE IN curAa
            Assert.Equal("memo+k+l+m", ALLTRIM(curAa->notas))
            REPLACE notas WITH "+n" ADDITIVE FOR id = 3 IN curAa
            Assert.Equal("CURAB", Alias())
            SELECT curAa
            GO 3
            Assert.Equal("memo+k+l+m+n", ALLTRIM(notas))
        END METHOD

    END CLASS

END NAMESPACE
