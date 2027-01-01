USING XSharp.TestSupport
USING System
USING XSharp.RDD
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests
    [Xunit.Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS RiPolicyTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD Diagnostics(disable AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CheckRiDiagnostics()
            }, disable)
            RETURN

        [Theory, InlineData("IIC"), InlineData("IIX"), InlineData("RR"), InlineData("RRRR"), InlineData("IIR")];
        PUBLIC METHOD BlockedInsert(policy AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE rp (id I PRIMARY KEY)
                INSERT INTO rp VALUES (1)
                CREATE TABLE rc (pid I REFERENCES rp, notes M)
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                VAR child := DbcManager.ActiveDatabase:FindTable("rc")
                child:Relations[0]:RIInfo := policy
                child:Properties:Add(DatabasePropertyType.InsertTrigger, IIF(policy == "IIR", "custom()", "__ri_insert_rc()"))
                USE IN rc
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "rc", FALSE, FALSE))
                VAR rdd := RuntimeState.Workareas:CurrentWorkarea
                XunitAssert.False(rdd:Append(TRUE))
                VerifyRiUnsupported((Error)RuntimeState.LastRddError)
                RuntimeState.LastRddError := NULL
                BEGIN TRANSACTION
                VAR failure := XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO rc VALUES (1, "rejected")
                })
                VerifyRiUnsupported(failure)
                XunitAssert.Equal(0, (INT)RecCount())
                END TRANSACTION
                USE IN rc
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "rc", FALSE, FALSE))
                XunitAssert.Equal(0, (INT)RecCount())
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD IndependentOperations(disable AS LOGIC, malformed AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE rp (id I PRIMARY KEY, label C(6))
                INSERT INTO rp VALUES (1, "one")
                INSERT INTO rp VALUES (2, "two")
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                CREATE TABLE rc (pid I REFERENCES rp)
                INSERT INTO rc VALUES (1)
                VAR db := DbcManager.ActiveDatabase
                db:FindTable("rc"):Relations[0]:RIInfo := IIF(malformed, "XRI", "RRI")
                VAR parent := db:FindTable("rp")
                parent:Properties:Add(DatabasePropertyType.UpdateTrigger, IIF(malformed, "__ri_update_rp()", "custom()"))
                parent:Properties:Add(DatabasePropertyType.DeleteTrigger, "__ri_delete_rp()")
                USE IN rp
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "rp", FALSE, FALSE))
                GO 1
                XunitAssert.False(RuntimeState.Workareas:CurrentWorkarea:PutValue(2, "bad"))
                VerifyRiUnsupported((Error)RuntimeState.LastRddError)
                RuntimeState.LastRddError := NULL
                _TALLY := 12
                VerifyRiUnsupported(XunitAssert.ThrowsAny<Error>({ =>
                    UPDATE rp SET id = 3 WHERE id = 1
                }))
                XunitAssert.Equal(12, (INT)_TALLY)
                XunitAssert.True(Seek(1, "rp", "id"))
                XunitAssert.Equal("one", ((STRING)FieldGet(2)):TrimEnd())
                DELETE FROM rp WHERE id = 2
                XunitAssert.True(Deleted())
                XunitAssert.ThrowsAny<Error>({ =>
                    DELETE FROM rp WHERE id = 1
                })
                XunitAssert.False(Deleted())
            }, disable)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CascadeRollback(transactional AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE rp (id I PRIMARY KEY)
                INSERT INTO rp VALUES (1)
                CREATE TABLE rc (pid I REFERENCES rp, note M)
                INSERT INTO rc VALUES (1, "protected")
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                VAR child := DbcManager.ActiveDatabase:FindTable("rc")
                child:Relations[0]:RIInfo := "CCR"
                child:Properties:Add(DatabasePropertyType.UpdateTrigger, "custom()")
                USE IN rc
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "rc", FALSE, FALSE))
                SELECT rp
                EnableRiTable("rp")
                IF transactional
                    BEGIN TRANSACTION
                    INSERT INTO rp VALUES (7)
                    BEGIN TRANSACTION
                ENDIF
                VerifyRiUnsupported(XunitAssert.ThrowsAny<Error>({ =>
                    UPDATE rp SET id = 2 WHERE id = 1
                }))
                IF transactional
                    XunitAssert.Equal(2, TxnLevel())
                    ROLLBACK
                    END TRANSACTION
                    XunitAssert.True(Seek(7, "rp", "id"))
                ENDIF
                XunitAssert.True(Seek(1, "rp", "id"))
                XunitAssert.False(Seek(2, "rp", "id"))
                SELECT rc
                GO 1
                XunitAssert.Equal(1, (INT)FieldGet(1))
                XunitAssert.Equal("protected", (STRING)FieldGet(2))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD RevalidateCommit() AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE rp (id I PRIMARY KEY)
                INSERT INTO rp VALUES (1)
                CREATE TABLE rc (pid I REFERENCES rp, note M)
                VAR relation := DbcManager.ActiveDatabase:FindTable("rc"):Relations[0]
                relation:RIInfo := "IIR"
                EnableRiTable("rc")
                BEGIN TRANSACTION
                INSERT INTO rc VALUES (1, "staged")
                relation:RIInfo := "IIC"
                VAR failure := XunitAssert.ThrowsAny<Exception>({ =>
                    END TRANSACTION
                })
                XunitAssert.Contains("Unsupported", failure:ToString())
                IF TxnLevel() > 0
                    ROLLBACK
                ENDIF
                XunitAssert.Equal(0, (INT)RecCount())
                relation:RIInfo := "IIR"
                INSERT INTO rc VALUES (1, "retry")
                XunitAssert.Equal("retry", (STRING)FieldGet(2))
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BlockDownstreamDelete(disable AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE rp (id I PRIMARY KEY)
                INSERT INTO rp VALUES (1)
                CREATE TABLE rc (id I PRIMARY KEY, pid I REFERENCES rp)
                INSERT INTO rc VALUES (2, 1)
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                CREATE TABLE leaf (pid I REFERENCES rc)
                INSERT INTO leaf VALUES (2)
                VAR db := DbcManager.ActiveDatabase
                VAR child := db:FindTable("rc")
                child:Relations[0]:RIInfo := "ICI"
                child:Properties:Add(DatabasePropertyType.DeleteTrigger, "custom()")
                db:FindTable("leaf"):Relations[0]:RIInfo := "IRI"
                USE IN rc
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "rc", FALSE, FALSE))
                SELECT rp
                EnableRiTable("rp")
                VerifyRiUnsupported(XunitAssert.ThrowsAny<Error>({ =>
                    DELETE FROM rp WHERE id = 1
                }))
                XunitAssert.Equal(0, TxnLevel())
                XunitAssert.True(Seek(1, "rp", "id"))
                XunitAssert.False(Deleted())
                SELECT rc
                XunitAssert.True(Seek(2, "rc", "id"))
                XunitAssert.False(Deleted())
                SELECT leaf
                GO 1
                XunitAssert.False(Deleted())
            }, disable)
            RETURN
    END CLASS
END NAMESPACE

STATIC FUNCTION VerifyRiUnsupported(failure AS Error) AS VOID
    XunitAssert.Equal((DWORD)Gencode.EG_UNSUPPORTED, failure:Gencode)
    XunitAssert.Equal((DWORD)Subcodes.ERDD_UNSUPPORTED, failure:SubCode)
    XunitAssert.Contains("Unsupported", failure:Message)
    RETURN

STATIC FUNCTION CheckRiDiagnostics() AS VOID
    CreateRiCatalog()
    CREATE TABLE rp (id I PRIMARY KEY)
    INSERT INTO rp VALUES (1)
    CREATE TABLE rc (pid I REFERENCES rp)
    VerifyRiDiagnostics()
    RETURN

STATIC FUNCTION VerifyRiDiagnostics() AS VOID
    VAR db := DbcManager.ActiveDatabase
    VAR child := db:FindTable("rc")
    VAR relation := child:Relations[0]
    VAR area := Select()
    VAR pos := RecNo()
    VAR tally := _TALLY
    FOREACH VAR policy IN <STRING>{"", "   ", "iIi"}
        relation:RIInfo := policy
        XunitAssert.Equal(0, DBFVFP.GetRiDiagnostics(db):Length)
    NEXT
    relation:RIInfo := "ccR"
    LOCAL issues := DBFVFP.GetRiDiagnostics(db) AS VfpRiDiagnostic[]
    XunitAssert.Equal(4, issues:Length)
    FOREACH VAR issue IN issues
        XunitAssert.False(issue:BlocksWrite)
        XunitAssert.Equal(VfpRiTrigger.Missing, issue:Trigger)
        XunitAssert.Equal("rp", issue:ParentTable:ToLowerInvariant())
        XunitAssert.Equal("rc", issue:ChildTable:ToLowerInvariant())
    NEXT
    child:Properties:Add(DatabasePropertyType.InsertTrigger, "  __RI_INSERT_RC()  ")
    child:Properties:Add(DatabasePropertyType.UpdateTrigger, "__ri_update_rc()")
    relation:RIInfo := "iiR"
    XunitAssert.Equal(0, DBFVFP.GetRiDiagnostics(db):Length)
    FOREACH VAR trigger IN <STRING>{"__ri_update_rc()", "__ri_insert_other()", "__ri_insert_rc() AND custom()", "custom()"}
        child:Properties:Add(DatabasePropertyType.InsertTrigger, trigger)
        issues := DBFVFP.GetRiDiagnostics(db)
        XunitAssert.Equal(1, issues:Length)
        VAR item := issues[1]
        XunitAssert.True(item:BlocksWrite)
        XunitAssert.Equal("Child Insert", item:Operation)
        XunitAssert.Equal(VfpRiTrigger.Custom, item:Trigger)
    NEXT
    XunitAssert.Equal(area, Select())
    XunitAssert.Equal(pos, RecNo())
    XunitAssert.Equal(tally, _TALLY)
    XunitAssert.Equal(0, TxnLevel())
    RETURN
