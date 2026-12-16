//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO
USING XSharp.RDD.Support
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests
    CLASS CandidatePrimaryTests

        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
        END CONSTRUCTOR

        PRIVATE cOldDir   AS STRING
        PRIVATE cTempPath AS STRING

        PRIVATE METHOD Setup() AS VOID
            cOldDir := Directory.GetCurrentDirectory()
            cTempPath := Directory.CreateDirectory(Path.Combine(Path.GetTempPath(), ;
                "CandidatePrimaryTest_" + Guid.NewGuid():ToString("N"))):FullName
            SET DEFAULT TO (cTempPath)
        END METHOD

        // Tag 1 is regular, tag 2 is candidate and tag 3 is unique
        PRIVATE METHOD CreateFreeTable() AS VOID
            CREATE TABLE FreeTest FREE (Id INT, Code C(5), Name C(10))
            INSERT INTO FreeTest VALUES (1, "A", "Alpha")
            INSERT INTO FreeTest VALUES (2, "B", "Beta")
            INDEX ON Name TAG NameIdx
            VAR info := DbOrderCreateInfo{}
            info:BagName := Path.ChangeExtension((STRING)DbInfo(DBI_FULLPATH), ".cdx")
            info:Order := "IdIdx"
            info:Expression := "Id"
            info:Candidate := TRUE
            Assert.True(XSharp.RuntimeState.Workareas:CurrentWorkarea:OrderCreate(info))
            INDEX ON Code TAG CodeIdx UNIQUE
        END METHOD

        PRIVATE METHOD Teardown() AS VOID
            CLOSE DATABASES ALL
            SET DEFAULT TO (cOldDir)
            System.IO.Directory.SetCurrentDirectory(cOldDir)
            TRY ; System.IO.Directory.Delete(cTempPath, TRUE) ; CATCH ; NOP; END TRY
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD FreeTableTagsByNumber AS VOID
            TRY
                SELF:Setup()
                SELF:CreateFreeTable()
                Assert.False(Candidate(1))
                Assert.True(Candidate(2))
                Assert.False(Candidate(3))
                FOR VAR i := 1 TO 3
                    Assert.False(Primary(i))
                NEXT
                // VFP ignores the decimals
                Assert.True(Candidate(2.6))
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD WithoutNumberTheControllingTagIsUsed AS VOID
            TRY
                SELF:Setup()
                SELF:CreateFreeTable()
                SET ORDER TO
                Assert.False(Candidate())
                Assert.False(Primary())
                SET ORDER TO TAG IdIdx
                Assert.True(Candidate())
                Assert.False(Primary())
                SET ORDER TO TAG NameIdx
                Assert.False(Candidate())
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD PrimaryTagIsNotACandidateTag AS VOID
            TRY
                SELF:Setup()
                CREATE DATABASE TagData
                CREATE TABLE DbcTest (Id INT PRIMARY KEY, Code C(5) UNIQUE, Name C(10))
                INDEX ON Name TAG NameIdx
                Assert.True(Primary(1))
                Assert.False(Candidate(1))
                Assert.False(Primary(2))
                Assert.True(Candidate(2))
                Assert.False(Primary(3))
                Assert.False(Candidate(3))
                SET ORDER TO TAG Id
                Assert.True(Primary())
                Assert.False(Candidate())
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD WorksFromAnotherAreaByAliasAndByNumber AS VOID
            TRY
                SELF:Setup()
                SELF:CreateFreeTable()
                VAR nArea := Select()
                SELECT 0
                VAR nCurrent := Select()
                Assert.True(Candidate(2, "FreeTest"))
                Assert.False(Candidate(1, "FreeTest"))
                Assert.True(Candidate(2, nArea))
                Assert.False(Primary(2, "FreeTest"))
                Assert.False(Candidate(2))
                Assert.Equal(nCurrent, Select())
                Assert.Throws(typeof(XSharp.Error), { => Candidate(2, "NoSuchAlias") })
                Assert.Throws(typeof(XSharp.Error), { => Primary(2, "NoSuchAlias") })
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD NumbersOutsideTheTagRange AS VOID
            TRY
                SELF:Setup()
                SELF:CreateFreeTable()
                Assert.False(Candidate(4))
                Assert.False(Primary(4))
                Assert.Throws(typeof(XSharp.Error), { => Candidate(0) })
                Assert.Throws(typeof(XSharp.Error), { => Candidate(-1) })
                Assert.Throws(typeof(XSharp.Error), { => Primary(0) })
                // A tag name is not allowed here
                Assert.Throws(typeof(XSharp.Error), { => Candidate("IdIdx") })
                Assert.Throws(typeof(XSharp.Error), { => Primary("IdIdx") })
            FINALLY
                SELF:Teardown()
            END TRY
        END METHOD

    END CLASS
END NAMESPACE
