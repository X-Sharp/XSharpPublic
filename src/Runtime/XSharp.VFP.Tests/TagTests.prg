//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests
    CLASS TagTests

        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
        END CONSTRUCTOR

        // Every test gets its own folder with a TagTest table and two tags
        PRIVATE cOldDir   AS STRING
        PRIVATE cTempPath AS STRING

        PRIVATE METHOD Setup() AS VOID
            cOldDir := Directory.GetCurrentDirectory()
            cTempPath := Directory.CreateDirectory(Path.Combine(Path.GetTempPath(), ;
                "TagTest_" + Guid.NewGuid():ToString("N"))):FullName
            SET DEFAULT TO (cTempPath)
            CREATE TABLE TagTest (Id INT, Name C(10))
            INSERT INTO TagTest VALUES (1, "Alpha")
            INDEX ON Id TAG IdIdx
            INDEX ON Name TAG NameIdx
        END METHOD

        PRIVATE METHOD Teardown() AS VOID
            XSharp.CoreDb.CloseAll()
            SET DEFAULT TO (cOldDir)
            System.IO.Directory.SetCurrentDirectory(cOldDir)
            TRY ; System.IO.Directory.Delete(cTempPath, TRUE) ; CATCH ; NOP; END TRY
        END METHOD

        [Fact, Trait("Category", "Tag")];
        METHOD TagNumberWithoutCdxName AS VOID
            TRY
                SELF:Setup()
                Assert.Equal("IDIDX", Tag(1))
                Assert.Equal("NAMEIDX", Tag(2))
                Assert.Equal("", Tag(3))
                Assert.Equal("NAMEIDX", Tag())
                SET ORDER TO TAG IdIdx
                Assert.Equal("IDIDX", Tag())
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

        [Fact, Trait("Category", "Tag")];
        METHOD SetOrderAcceptsAnUnquotedTagWithoutTagKeyword AS VOID
            TRY
                SELF:Setup()
                SET ORDER TO IdIdx
                Assert.Equal("IDIDX", Tag())
                SET ORDER TO TAG NameIdx
                Assert.Equal("NAMEIDX", Tag())
                LOCAL nOrder := 1 AS INT
                SET ORDER TO (nOrder)
                Assert.Equal("IDIDX", Tag())
                SET ORDER TO 0
                Assert.Equal("", Tag())
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

        [Fact, Trait("Category", "Tag")];
        METHOD TagNumberCountsInTheGivenCdx AS VOID
            TRY
                SELF:Setup()
                INDEX ON Id TAG OtherIdx OF other.cdx
                VAR cCdx := Path.Combine(cTempPath, "tagtest.cdx")
                Assert.Equal("IDIDX", Tag(cCdx, 1))
                Assert.Equal("NAMEIDX", Tag(cCdx, 2))
                Assert.Equal("", Tag(cCdx, 3))
                Assert.Equal("OTHERIDX", Tag(3))
                Assert.Equal("OTHERIDX", Tag("other.cdx", 1))
                Assert.Equal("OTHERIDX", Tag("other", 1))
                Assert.Equal("", Tag("other.cdx", 2))
                Assert.Equal("", Tag("missing.cdx", 1))
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

        [Fact, Trait("Category", "Tag")];
        METHOD WorksFromAnotherAreaByAliasAndByNumber AS VOID
            TRY
                SELF:Setup()
                VAR nArea := Select()
                VAR cCdx := Path.Combine(cTempPath, "tagtest.cdx")
                SELECT 0
                VAR nCurrent := Select()
                Assert.Equal("", Tag(1))
                Assert.Equal("IDIDX", Tag(1, "TagTest"))
                Assert.Equal("NAMEIDX", Tag(2, nArea))
                Assert.Equal("NAMEIDX", Tag(cCdx, 2, "TagTest"))
                Assert.Equal("IDIDX", Tag(cCdx, 1, nArea))
                Assert.Equal(nCurrent, Select())
                Assert.Throws(typeof(XSharp.Error), { => Tag(1, "NoSuchAlias") })
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

        [Fact, Trait("Category", "Tag")];
        METHOD InvalidTagNumbers AS VOID
            TRY
                SELF:Setup()
                Assert.Throws(typeof(XSharp.Error), { => Tag(0) })
                Assert.Throws(typeof(XSharp.Error), { => Tag(-1) })
                // With a CDX name the number is required
                Assert.Throws(typeof(XSharp.Error), { => Tag(Path.Combine(cTempPath, "tagtest.cdx")) })
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

    END CLASS
END NAMESPACE
