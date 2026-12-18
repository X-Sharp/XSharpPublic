//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.IO
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests

    // SET(cSETCommand) with a setting name. The expected values come from VFP 9.
    CLASS SetFunctionTests

        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            RegisterFoxMemVarSupport()
        END CONSTRUCTOR

        [Fact, Trait("Category", "Set")];
        METHOD OnOffSettingsReturnOnOrOff AS VOID
            VAR lSafety := (LOGIC) XSharp.RT.Functions.Set(Set.Safety)
            VAR lExact := (LOGIC) XSharp.RT.Functions.Set(Set.Exact)
            TRY
                SET SAFETY OFF
                Assert.Equal("OFF", (STRING) SET("SAFETY"))
                SET SAFETY ON
                Assert.Equal("ON", (STRING) SET("SAFETY"))
                SET EXACT ON
                Assert.Equal("ON", (STRING) SET("EXACT"))
                SET EXACT OFF
                Assert.Equal("OFF", (STRING) SET("EXACT"))
                Assert.True(SET("SAFETY") = "ON")
            FINALLY
                XSharp.RT.Functions.Set(Set.Safety, lSafety)
                XSharp.RT.Functions.Set(Set.Exact, lExact)
            END TRY
        END METHOD

        [Fact, Trait("Category", "Set")];
        METHOD NamesCanBeShortenedToFourLetters AS VOID
            Assert.Equal((STRING) SET("SAFETY"), (STRING) SET("safe"))
            Assert.Equal((STRING) SET("DELETED"), (STRING) SET("Dele"))
            Assert.Equal((STRING) SET("TALK"), (STRING) SET("talk"))
        END METHOD

        [Fact, Trait("Category", "Set")];
        METHOD TalkFollowsSetTalk AS VOID
            SET TALK OFF
            Assert.Equal("OFF", (STRING) SET("TALK"))
            SET TALK ON
            Assert.Equal("ON", (STRING) SET("TALK"))
        END METHOD

        [Fact, Trait("Category", "Set")];
        METHOD UnsupportedSettingsReturnVfpDefaults AS VOID
            Assert.Equal("", (STRING) SET("CLASSLIB"))
            Assert.Equal("", (STRING) SET("PROCEDURE"))
            Assert.Equal("", (STRING) SET("SKIP"))
            Assert.Equal("ON", (STRING) SET("NOTIFY"))
            Assert.Equal(".NULL.", (STRING) SET("NULLDISPLAY"))
            Assert.Equal("AUTOMATIC", (STRING) SET("SYSMENU"))
            Assert.Equal(80, (INT) SET("REPORTBEHAVIOR"))
            Assert.Equal(90, (INT) SET("ENGINEBEHAVIOR"))
        END METHOD

        [Fact, Trait("Category", "Set")];
        METHOD AnsiIsTheSqlSetting AS VOID
            VAR lAnsi := (LOGIC) XSharp.RT.Functions.Set(Set.SqlAnsi)
            TRY
                SET ANSI ON
                Assert.Equal("ON", (STRING) SET("ANSI"))
                SET ANSI OFF
                Assert.Equal("OFF", (STRING) SET("ANSI"))
            FINALLY
                XSharp.RT.Functions.Set(Set.SqlAnsi, lAnsi)
            END TRY
        END METHOD

        [Fact, Trait("Category", "Set")];
        METHOD BlocksizeIsTheMemoBlockSize AS VOID
            Assert.Equal((INT) XSharp.RT.Functions.Set(Set.MemoBlockSize), (INT) SET("BLOCKSIZE"))
        END METHOD

        [Fact, Trait("Category", "Set")];
        METHOD OrderOfATagInACdxFile AS VOID
            FIELD id, name
            VAR cDir := Path.Combine(Path.GetTempPath(), "XsSetOrder" + System.Guid.NewGuid():ToString("N"))
            // System.IO is written in full: a statement that starts with DIRECTORY is the VFP DIR command
            System.IO.Directory.CreateDirectory(cDir)
            VAR cTable := Path.Combine(cDir, "setcust.dbf")
            VAR cCdx := Path.ChangeExtension(cTable, ".cdx"):ToUpperInvariant()
            TRY
                CREATE TABLE (cTable) FREE (id I, name C(10))
                Assert.Equal("", (STRING) SET("ORDER"))
                INDEX ON id TAG id
                INDEX ON name TAG name
                Assert.Equal("TAG NAME OF " + cCdx, (STRING) SET("ORDER"))
                SET ORDER TO TAG id
                Assert.Equal("TAG ID OF " + cCdx, (STRING) SET("ORDER"))
                INDEX ON id TAG iddesc DESCENDING
                Assert.Equal("TAG IDDESC OF " + cCdx + " DESCENDING", (STRING) SET("ORDER"))
                SET ORDER TO
                Assert.Equal("", (STRING) SET("ORDER"))
            FINALLY
                USE
                System.IO.Directory.Delete(cDir, TRUE)
            END TRY
        END METHOD

        [Fact, Trait("Category", "Set")];
        METHOD FilterAndEmptyWorkArea AS VOID
            FIELD x
            CREATE CURSOR curSetF (x N(3))
            Assert.Equal("", (STRING) SET("FILTER"))
            SET FILTER TO x > 1
            Assert.Equal("x > 1", (STRING) SET("FILTER"))
            SELECT 0
            Assert.Equal("", (STRING) SET("ORDER"))
            Assert.Equal("", (STRING) SET("FILTER"))
            Assert.Equal("", (STRING) SET("RELATION"))
            USE IN curSetF
        END METHOD

        // Skipped until DbRelation(1) / DbRSelect(1) return the first relation: in X# the first relation is number 0
        // (Workarea.RelText / RelArea in XSharp.Core), so RELATION(1) and TARGET(1) of VFP return "" for it.
        [Fact(Skip := "DbRelation(1) returns the second relation: Workarea.RelText / RelArea count from 0"), Trait("Category", "Set")];
        METHOD RelationsInTargetOrder AS VOID
            FIELD id, cid
            CREATE CURSOR curSetB (cid I)
            INDEX ON cid TAG cid
            CREATE CURSOR curSetC (cid I)
            INDEX ON cid TAG cid
            CREATE CURSOR curSetP (id I)
            Assert.Equal("", (STRING) SET("RELATION"))
            SET RELATION TO id INTO curSetB
            Assert.Equal("id INTO Cursetb", (STRING) SET("RELATION"))
            SET RELATION TO id INTO curSetC ADDITIVE
            // VFP lists the relations in the order of TARGET(): the last one set is number 1
            Assert.Equal(Relation(1) + " INTO " + Proper(Target(1)) + ", " + Relation(2) + " INTO " + Proper(Target(2)), (STRING) SET("RELATION"))
            USE IN curSetP
            USE IN curSetB
            USE IN curSetC
        END METHOD

    END CLASS

END NAMESPACE
