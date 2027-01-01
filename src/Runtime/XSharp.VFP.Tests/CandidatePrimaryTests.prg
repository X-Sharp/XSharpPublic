//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.TestSupport
USING XUnit
#include "FoxProSql.xh"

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
            INDEX ON Id TAG IdIdx CANDIDATE
            INDEX ON Code TAG CodeIdx UNIQUE
        END METHOD

        PRIVATE METHOD Teardown() AS VOID
            CLOSE DATABASES ALL
            SET DEFAULT TO (cOldDir)
            System.IO.Directory.SetCurrentDirectory(cOldDir)
            TRY ; System.IO.Directory.Delete(cTempPath, TRUE) ; CATCH ; NOP; END TRY
        END METHOD

        [Theory, InlineData(TRUE), InlineData(FALSE), Trait("Category", "CandidatePrimary")];
        METHOD CandidateIndexRejectsDuplicates(cursor AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                SET MULTILOCKS ON
                CREATE CURSOR feed (id I, qty I)
                INSERT INTO feed VALUES (2, 33)
                IF cursor
                    CREATE CURSOR edits (id I, qty I)
                ELSE
                    CREATE TABLE edits FREE (id I, qty I)
                ENDIF
                INSERT INTO edits VALUES (1, 11)
                INSERT INTO edits VALUES (2, 22)
                INDEX ON id TAG byid CANDIDATE
                Assert.True(Candidate())
                IF !cursor
                    VAR path := (STRING)DbInfo(DBI_FULLPATH)
                    DbCloseArea()
                    Assert.True(DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE))
                    SET ORDER TO TAG byid
                    Assert.True(Candidate())
                ENDIF
                Assert.Equal(1884u, Assert.ThrowsAny<Error>((Action){ =>
                    INSERT INTO edits VALUES (2, 33)
                }):SubCode)
                Assert.Equal(2, (INT)RecCount())
                GO 1
                Assert.True(CursorSetProp("Buffering", 5))
                Assert.Equal(1884u, Assert.ThrowsAny<Error>((Action){ =>
                    INSERT INTO edits SELECT id, qty FROM feed
                }):SubCode)
                Assert.Equal(0, (INT)_TALLY)
                Assert.Equal(2, (INT)RecCount())
                Assert.Equal(0, TableRevert(TRUE))
            }, FALSE)
        END METHOD

        PRIVATE STATIC METHOD CheckDuplicateUpdate(pending AS INT) AS VOID
            Assert.False(TableUpdate(1))
            LOCAL ARRAY errors[1]
            Assert.Equal(1, (INT)AError(errors))
            Assert.Equal(1884, (INT)errors[1])
            Assert.Equal(pending, TableRevert(TRUE))
        END METHOD

        PRIVATE STATIC METHOD CreateConditionalTable(mode AS INT, linked AS LOGIC) AS VOID
            SET MULTILOCKS ON
            IF linked
                CREATE DATABASE TagData
            ENDIF
            CREATE TABLE edits (id I, qty I)
            INSERT INTO edits VALUES (10, 0)
            INSERT INTO edits VALUES (20, 1)
            INDEX ON id TAG byid FOR qty > 0 CANDIDATE
            Assert.True(CursorSetProp("Buffering", mode))
        END METHOD

        [Theory, InlineData(1, FALSE), InlineData(3, FALSE), InlineData(5, FALSE)];
        [InlineData(1, TRUE), InlineData(3, TRUE), InlineData(5, TRUE), Trait("Category", "CandidatePrimary")];
        METHOD ConditionalCandidateStoredKey(mode AS INT, linked AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateConditionalTable(mode, linked)
                GO 1
                FieldPut(1, 20)
                IF mode != 1
                    Assert.True(TableUpdate(0))
                ENDIF
                Assert.True(DbSeek(20))
                Assert.Equal(2, FoxRecNo())
                GO 1
                Assert.Equal(20, (INT)FieldGet(1))
                // Changing only the filter field would make both rows eligible.
                IF mode == 1
                    Assert.Equal(1884u, Assert.ThrowsAny<Error>((Action){ => FieldPut(2, 1) }):SubCode)
                ELSE
                    FieldPut(2, 1)
                    CheckDuplicateUpdate(1)
                ENDIF
                Assert.Equal(0, (INT)FieldGet(2))
                Assert.True(DbReindex())
                USE
                USE edits EXCLUSIVE
                Assert.True(Seek(20, "edits", "byid"))
                Assert.Equal(2, FoxRecNo())
            }, FALSE)
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD ConditionalCandidateRejectsNullOutsideFilter() AS VOID
            RunInEmbeddedSqlScope({ =>
                SET MULTILOCKS ON
                CREATE TABLE edits FREE (id I NULL, qty I)
                INSERT INTO edits VALUES (10, 0)
                INDEX ON id TAG byid FOR qty > 0 CANDIDATE
                Assert.True(CursorSetProp("Buffering", 5))
                GO 1
                FieldPut(1, DBNull.Value)
                Assert.False(TableUpdate(1))
                LOCAL ARRAY errors[1]
                Assert.Equal(1, (INT)AError(errors))
                Assert.Equal(1886, (INT)errors[1])
                Assert.True(IsNull(errors[3]))
                Assert.Equal(1, TableRevert(TRUE))
                Assert.Equal(10, (INT)FieldGet(1))
            }, FALSE)
        END METHOD

        [Theory, InlineData(1), InlineData(2), Trait("Category", "CandidatePrimary")];
        METHOD ConditionalCandidatePendingKeys(first AS INT) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateConditionalTable(5, FALSE)
                DbGoTo(first)
                FieldPut(1, 50)
                DbGoTo(3 - first)
                FieldPut(1, 50)
                Assert.True(DbSeek(50))
                Assert.Equal(2, FoxRecNo())
                Assert.True(TableUpdate(1))
                Assert.True(DbSeek(50))
                Assert.Equal(2, FoxRecNo())

                GO 1
                FieldPut(1, 60)
                FieldPut(2, 1)
                GO 2
                FieldPut(1, 60)
                CheckDuplicateUpdate(2)
                Assert.False(DbSeek(60))
                Assert.True(DbSeek(50))
                Assert.Equal(2, FoxRecNo())
            }, FALSE)
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD ConditionalCandidateDeletedOwner() AS VOID
            RunInEmbeddedSqlScope({ =>
                SET MULTILOCKS ON
                SET DELETED OFF
                CREATE TABLE edits FREE (id I)
                INSERT INTO edits VALUES (10)
                INSERT INTO edits VALUES (20)
                INDEX ON id TAG byid FOR !DELETED() CANDIDATE
                Assert.True(CursorSetProp("Buffering", 5))
                GO 1
                DbDelete()
                GO 2
                FieldPut(1, 10)
                Assert.True(DbSeek(10))
                Assert.Equal(2, FoxRecNo())
                Assert.True(TableUpdate(1))
                Assert.True(DbSeek(10))
                Assert.Equal(2, FoxRecNo())
                GO 1
                Assert.True(Deleted())
            }, FALSE)
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD BufferedCandidateMemoKeys() AS VOID
            RunInEmbeddedSqlScope({ =>
                SET MULTILOCKS ON
                CREATE TABLE edits FREE (id I, note M)
                INSERT INTO edits VALUES (1, "abc")
                INSERT INTO edits VALUES (2, "def")
                INDEX ON LEFT(note, 3) TAG bymemo CANDIDATE
                Assert.True(CursorSetProp("Buffering", 5))
                GO 1
                FieldPut(2, "xyz")
                GO 2
                FieldPut(2, "xyz")
                CheckDuplicateUpdate(2)
                GO 1
                Assert.Equal("abc", (STRING)FieldGet(2))
                GO 2
                Assert.Equal("def", (STRING)FieldGet(2))

                DbAppend()
                FieldPut(1, 3)
                FieldPut(2, "ghi")
                DbAppend()
                FieldPut(1, 4)
                FieldPut(2, "jkl")
                Assert.True(TableUpdate(1))
                Assert.True(DbSeek("ghi"))
                Assert.Equal(3, (INT)FieldGet(1))
                Assert.True(DbSeek("jkl"))
                Assert.Equal(4, (INT)FieldGet(1))
            }, FALSE)
        END METHOD

        [Theory, InlineData(TRUE), InlineData(FALSE), Trait("Category", "CandidatePrimary")];
        METHOD DatabaseCandidateSurvivesReopen(autoOpen AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE TagData
                CREATE TABLE edits (id I, qty I)
                INSERT INTO edits VALUES (1, 11)
                INDEX ON id TAG byid CANDIDATE
                Assert.True(Candidate())
                CLOSE DATABASES ALL

                OPEN DATABASE TagData SHARED
                Assert.Single(DbcManager.ActiveDatabase:FindTable("edits"):Indexes)
                RuntimeState.AutoOpen := autoOpen
                USE edits EXCLUSIVE
                // With AUTOOPEN OFF, the first write must still load the candidate tag.
                Assert.Equal(1884u, Assert.ThrowsAny<Error>((Action){ =>
                    INSERT INTO edits VALUES (1, 22)
                }):SubCode)
                Assert.True(Candidate(1))
                Assert.Equal(1, (INT)RecCount())
                INSERT INTO edits VALUES (2, 22)
                Assert.Equal(2, (INT)RecCount())
                SET ORDER TO TAG byid
                Assert.True(DbSeek(2))
            }, FALSE)
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD DatabaseCandidateRequiresWritableOwner() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE TagData
                CREATE TABLE edits (id I)
                VAR tablePath := DBF()
                CLOSE DATABASES ALL
                OPEN DATABASE TagData SHARED NOUPDATE
                USE edits EXCLUSIVE
                Assert.Equal(111u, Assert.ThrowsAny<Error>((Action){ =>
                    INDEX ON id TAG byid CANDIDATE
                }):SubCode)
                Assert.Equal(0, (INT)OrdCount())
                Assert.False(System.IO.File.Exists(Path.ChangeExtension(tablePath, ".cdx")))
                Assert.Empty(DbcManager.ActiveDatabase:FindTable("edits"):Indexes)
                CLOSE DATABASES ALL

                // Retry with an implicitly opened owner, a different alias and another active DBC.
                CREATE DATABASE OtherData
                VAR active := DbcManager.ActiveDatabase
                Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "retryrows", TRUE, FALSE))
                Assert.Equal(110u, Assert.ThrowsAny<Error>((Action){ =>
                    INDEX ON id TAG byid CANDIDATE
                }):SubCode)
                DbCloseArea()
                Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "retryrows", FALSE, FALSE))
                INDEX ON id TAG byid CANDIDATE
                Assert.Same(active, DbcManager.ActiveDatabase)
                CLOSE DATABASES ALL
                OPEN DATABASE TagData
                Assert.Single(DbcManager.ActiveDatabase:FindTable("edits"):Indexes)
                USE edits EXCLUSIVE
                Assert.True(Candidate(1))
            }, FALSE)
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD DatabaseCandidateCatalogLock() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE TagData
                CREATE TABLE edits (id I)
                INSERT INTO edits VALUES (1)
                CLOSE DATABASES ALL
                OPEN DATABASE TagData SHARED
                USE edits EXCLUSIVE
                VAR database := DbcManager.ActiveDatabase
                VAR tries := RuntimeState.LockTries
                TRY
                    RuntimeState.LockTries := 1
                    USING VAR probe := FileStream{database:FileName, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                    probe:Lock(Int32.MaxValue - 1, 1)
                    USING VAR timer := System.Threading.Timer{{ state => probe:Dispose() }, NULL, 5000, -1}
                    Assert.ThrowsAny<Error>((Action){ =>
                        INDEX ON id TAG byid CANDIDATE
                    })
                    Assert.Empty(database:FindTable("edits"):Indexes)
                    Assert.False(System.IO.File.Exists(Path.ChangeExtension(DBF(), ".cdx")))
                FINALLY
                    RuntimeState.LockTries := tries
                END TRY
                INDEX ON id TAG byid CANDIDATE
                CheckRegistration(TRUE)
            }, FALSE)
        END METHOD

        [Theory, InlineData(TRUE), InlineData(FALSE), Trait("Category", "CandidatePrimary")];
        METHOD DatabaseCandidateManualOpen(explicitOpen AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE TagData
                CREATE TABLE edits (id I, qty I)
                INSERT INTO edits VALUES (1, 11)
                INSERT INTO edits VALUES (2, 22)
                INDEX ON id TAG byid CANDIDATE
                CLOSE DATABASES ALL
                RuntimeState.AutoOpen := FALSE
                USE edits EXCLUSIVE
                IF explicitOpen
                    Assert.True(OrdListAdd(Path.ChangeExtension(DBF(), ".cdx")))
                    Assert.True(Candidate(1))
                ELSE
                    // A bag with the same filename elsewhere cannot supply the structural key.
                    VAR folder := Directory.CreateDirectory(Path.Combine(SetDefault(), "external"))
                    Assert.True(OrdCreate(Path.Combine(folder:FullName, "edits.cdx"), "byqty", "qty"))
                ENDIF
                GO 2
                Assert.Equal(1884u, Assert.ThrowsAny<Error>((Action){ => FieldPut(1, 1) }):SubCode)
                Assert.Equal(2, FoxRecNo())
                Assert.Equal(2, (INT)FieldGet(1))
                FieldPut(1, 3)
                Assert.True(Seek(3, "edits", "byid"))
                Assert.Equal(22, (INT)FieldGet(2))
            }, FALSE)
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD DatabaseCandidateUsesPhysicalTable() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE TagData
                CREATE TABLE other NAME edits (id I)
                DbCloseArea()
                CREATE TABLE edits NAME actual (id I)
                VAR physical := DBF()
                INDEX ON id TAG byid CANDIDATE
                CLOSE DATABASES ALL
                OPEN DATABASE TagData
                Assert.Empty(DbcManager.ActiveDatabase:FindTable("edits"):Indexes)
                Assert.Single(DbcManager.ActiveDatabase:FindTable("actual"):Indexes)
                Assert.True(DbUseArea(TRUE, "DBFVFP", physical, "rows", FALSE, FALSE))
                Assert.True(Candidate(1))
            }, FALSE)
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD RejectedDatabaseTagKeepsClosedIndex() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE TagData
                CREATE TABLE edits (id I PRIMARY KEY)
                INSERT INTO edits VALUES (1)
                INSERT INTO edits VALUES (2)
                CLOSE DATABASES ALL
                RuntimeState.AutoOpen := FALSE
                USE edits EXCLUSIVE
                GO 2
                Assert.Equal(0, (INT)OrdCount())
                Assert.Equal(1577u, Assert.ThrowsAny<Error>((Action){ =>
                    INDEX ON id TAG id CANDIDATE
                }):SubCode)
                Assert.Equal(2, FoxRecNo())
                Assert.Equal(0, (INT)OrdCount())
            }, FALSE)
        END METHOD

        PRIVATE STATIC METHOD CheckRegistration(candidateKey AS LOGIC) AS VOID
            VAR entry := Assert.Single(DbcManager.ActiveDatabase:FindTable("edits"):Indexes)
            Assert.Equal("BYID", entry:ObjectName:ToUpperInvariant())
            Assert.Equal(candidateKey, entry:Properties:GetValue<LOGIC>(DatabasePropertyType.IsUnique))
            Assert.Equal(1, (INT)OrdCount())
            Assert.Equal(candidateKey, Candidate(1))
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD ReplaceAndDeleteDatabaseTag() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE TagData
                CREATE TABLE edits (id I, qty I)
                INSERT INTO edits VALUES (1, 21)
                INSERT INTO edits VALUES (2, 22)
                INDEX ON qty TAG ById
                CheckRegistration(FALSE)
                INDEX ON id TAG byid CANDIDATE
                CheckRegistration(TRUE)
                CLOSE DATABASES ALL
                OPEN DATABASE TagData SHARED
                USE edits EXCLUSIVE
                CheckRegistration(TRUE)
                SET ORDER TO TAG byid
                Assert.True(DbSeek(2))
                INDEX ON qty TAG BYID CANDIDATE
                CheckRegistration(TRUE)
                Assert.True(DbSeek(22))
                Assert.Equal(1884u, Assert.ThrowsAny<Error>((Action){ =>
                    INSERT INTO edits VALUES (3, 21)
                }):SubCode)

                INDEX ON id TAG byid UNIQUE
                CheckRegistration(FALSE)
                CLOSE DATABASES ALL
                OPEN DATABASE TagData
                USE edits EXCLUSIVE
                CheckRegistration(FALSE)
                INSERT INTO edits VALUES (1, 23)
                Assert.Equal(3, (INT)RecCount())
                SET ORDER TO TAG byid
                DbGoTop()
                DbSkip()
                Assert.Equal(2, (INT)FieldGet(1))
                INDEX ON qty TAG byid CANDIDATE
                DELETE TAG byid
                Assert.Empty(DbcManager.ActiveDatabase:FindTable("edits"):Indexes)
                Assert.False(System.IO.File.Exists(Path.ChangeExtension(DBF(), ".cdx")))
                CLOSE DATABASES ALL
                OPEN DATABASE TagData
                USE edits EXCLUSIVE
                Assert.Equal(0, (INT)OrdCount())
                INSERT INTO edits VALUES (3, 21)
                Assert.Equal(4, (INT)RecCount())
            }, FALSE)
        END METHOD

        [Theory, InlineData(TRUE), InlineData(FALSE), Trait("Category", "CandidatePrimary")];
        METHOD DuplicateBuildKeepsOriginalOrder(linked AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                IF linked
                    CREATE DATABASE TagData
                ENDIF
                CREATE TABLE edits (byid I, qty I)
                INSERT INTO edits VALUES (1, 21)
                INSERT INTO edits VALUES (2, 21)
                Assert.Equal(1884u, Assert.ThrowsAny<Error>((Action){ =>
                    INDEX ON qty TAG byid CANDIDATE
                }):SubCode)
                Assert.Equal(0, (INT)OrdCount())
                IF linked
                    INDEX ON byid TAG byid
                    Assert.Equal(1884u, Assert.ThrowsAny<Error>((Action){ =>
                        INDEX ON qty TAG BYID CANDIDATE
                    }):SubCode)
                    CheckRegistration(FALSE)
                    Assert.True(DbSeek(2))
                    CLOSE DATABASES ALL
                    OPEN DATABASE TagData
                    USE edits EXCLUSIVE
                    CheckRegistration(FALSE)
                    ALTER TABLE edits ALTER COLUMN byid I UNIQUE
                    CheckRegistration(TRUE)
                ENDIF
            }, FALSE)
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD DatabaseTagDependencies() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE TagData
                CREATE TABLE parents (id I PRIMARY KEY, code I)
                INDEX ON code TAG bycode CANDIDATE
                CREATE TABLE edits (id I)
                INDEX ON id TAG byid
                ALTER TABLE edits ADD FOREIGN KEY TAG byid REFERENCES parents TAG bycode
                Assert.Equal(1577u, Assert.ThrowsAny<Error>((Action){ => OrdDestroy("byid") }):SubCode)
                Assert.Equal(1577u, Assert.ThrowsAny<Error>((Action){ =>
                    INDEX ON id TAG byid CANDIDATE
                }):SubCode)
                SELECT parents
                Assert.Equal(1577u, Assert.ThrowsAny<Error>((Action){ => OrdDestroy("id") }):SubCode)
                Assert.Equal(1577u, Assert.ThrowsAny<Error>((Action){ => OrdDestroy("bycode") }):SubCode)
                Assert.Equal(1577u, Assert.ThrowsAny<Error>((Action){ =>
                    INDEX ON id TAG bycode
                }):SubCode)
                Assert.True(Primary(1))
                Assert.True(Candidate(2))
                SELECT edits
                Assert.Single(DbcManager.ActiveDatabase:FindTable("edits"):Relations)
                ALTER TABLE edits DROP FOREIGN KEY TAG byid
                Assert.Empty(DbcManager.ActiveDatabase:FindTable("edits"):Indexes)
                SELECT parents
                DELETE TAG bycode
                Assert.True(Primary(1))
                Assert.Equal(1, (INT)OrdCount())
            }, FALSE)
        END METHOD

        [Fact, Trait("Category", "CandidatePrimary")];
        METHOD CandidateOptionAppliesToOneIndex AS VOID
            RunInEmbeddedSqlScope({ =>
                SET MULTILOCKS ON
                CREATE CURSOR edits (id I, qty I)
                INSERT INTO edits VALUES (1, 11)
                Assert.True(CursorSetProp("Buffering", 5))
                Assert.Equal(1579u, Assert.ThrowsAny<Error>((Action){ =>
                    INDEX ON id TAG byid CANDIDATE
                }):SubCode)
                Assert.True(CursorSetProp("Buffering", 1))
                // Direct OrdCreate does not replace the previous order conditions.
                Assert.True(OrdCreate("", "plain", "qty"))
                Assert.False(Candidate())
                INDEX ON id TAG byid CANDIDATE
                Assert.True(Candidate())
                Assert.True(OrdCreate("", "other", "qty"))
                Assert.False(Candidate())
                INSERT INTO edits VALUES (2, 11)
                Assert.Equal(2, (INT)RecCount())
            }, FALSE)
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
