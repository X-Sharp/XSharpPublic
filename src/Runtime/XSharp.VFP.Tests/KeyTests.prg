//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests
    CLASS KeyTests

        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
        END CONSTRUCTOR

        // Every test gets its own folder with a KeyTest table and two tags
        PRIVATE cOldDir   AS STRING
        PRIVATE cTempPath AS STRING

        PRIVATE METHOD Setup() AS VOID
            cOldDir := Directory.GetCurrentDirectory()
            cTempPath := Directory.CreateDirectory(Path.Combine(Path.GetTempPath(), ;
                "KeyTest_" + Guid.NewGuid():ToString("N"))):FullName
            SET DEFAULT TO (cTempPath)
            CREATE TABLE KeyTest (Id INT, Name C(10))
            INSERT INTO KeyTest VALUES (1, "Alpha")
            INDEX ON Id TAG IdIdx
            INDEX ON Upper(Name) TAG NameIdx
        END METHOD

        PRIVATE METHOD Teardown() AS VOID
            XSharp.CoreDb.CloseAll()
            SET DEFAULT TO (cOldDir)
            System.IO.Directory.SetCurrentDirectory(cOldDir)
            TRY ; System.IO.Directory.Delete(cTempPath, TRUE) ; CATCH ; NOP; END TRY
        END METHOD

        [Fact, Trait("Category", "Key")];
        METHOD KeyNumberWithoutCdxName AS VOID
            TRY
                SELF:Setup()
                Assert.Equal("ID", Key(1))
                Assert.Equal("UPPER(NAME)", Key(2))
                Assert.Equal("", Key(3))
                Assert.Equal("UPPER(NAME)", Key())
                SET ORDER TO TAG IdIdx
                Assert.Equal("ID", Key())
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

        [Fact, Trait("Category", "Key")];
        METHOD KeyNumberCountsInTheGivenCdx AS VOID
            TRY
                SELF:Setup()
                INDEX ON Id+1 TAG OtherIdx OF other.cdx
                VAR cCdx := Path.Combine(cTempPath, "keytest.cdx")
                Assert.Equal("ID", Key(cCdx, 1))
                Assert.Equal("UPPER(NAME)", Key(cCdx, 2))
                Assert.Equal("", Key(cCdx, 3))
                Assert.Equal("ID+1", Key(3))
                Assert.Equal("ID+1", Key("other.cdx", 1))
                Assert.Equal("ID+1", Key("other", 1))
                Assert.Equal("", Key("other.cdx", 2))
                Assert.Equal("", Key("missing.cdx", 1))
                // An empty name counts over all the open index files
                Assert.Equal("ID", Key("", 1))
                Assert.Equal("ID+1", Key("", 3))
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

        [Fact, Trait("Category", "Key")];
        METHOD WorksFromAnotherAreaByAliasAndByNumber AS VOID
            TRY
                SELF:Setup()
                VAR nArea := Select()
                VAR cCdx := Path.Combine(cTempPath, "keytest.cdx")
                SELECT 0
                VAR nCurrent := Select()
                Assert.Equal("", Key(1))
                Assert.Equal("ID", Key(1, "KeyTest"))
                Assert.Equal("UPPER(NAME)", Key(2, nArea))
                Assert.Equal("UPPER(NAME)", Key(cCdx, 2, "KeyTest"))
                Assert.Equal("ID", Key(cCdx, 1, nArea))
                Assert.Equal(nCurrent, Select())
                Assert.Throws(typeof(XSharp.Error), { => Key(1, "NoSuchAlias") })
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

        [Fact, Trait("Category", "Key")];
        METHOD StringLiteralsKeepTheirCase AS VOID
            TRY
                SELF:Setup()
                INDEX ON name+"aBc" TAG LitIdx
                Assert.Equal('NAME+"aBc"', Key(3))
                LOCAL ARRAY aTags[1]
                ATagInfo(aTags)
                Assert.Equal('NAME+"aBc"', (STRING) aTags[3, 3])
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

        [Fact, Trait("Category", "Key")];
        METHOD InvalidIndexNumbers AS VOID
            TRY
                SELF:Setup()
                Assert.Throws(typeof(XSharp.Error), { => Key(0) })
                Assert.Throws(typeof(XSharp.Error), { => Key(-1) })
                // With a CDX name the number is required
                Assert.Throws(typeof(XSharp.Error), { => Key(Path.Combine(cTempPath, "keytest.cdx")) })
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

    END CLASS
END NAMESPACE
