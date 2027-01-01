USING XSharp.TestSupport
USING System
USING XSharp.RDD
USING XSharp.RDD.Support
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests
    [Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS CatalogLinkTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ReaderRecordRules(linked AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                IF linked
                    CreateRiCatalog()
                    CREATE TABLE guarded (qty I, CHECK qty > 0 ERROR "positive")
                    VAR fileName := DBF()
                    USE IN guarded
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", fileName, "guarded", FALSE, FALSE))
                ELSE
                    CREATE CURSOR guarded (qty I, CHECK qty > 0 ERROR "positive")
                ENDIF
                VAR tablePath := DBF()
                VAR source := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
                XunitAssert.True(source:HasWriteRules)
                VAR rules := source:RecordRuleProperties
                VAR expression := rules:GetValue<STRING>(DatabasePropertyType.RuleExpression)
                VAR message := rules:GetValue<STRING>(DatabasePropertyType.RuleText)
                XunitAssert.Contains("positive", message)
                USE (tablePath) AGAIN IN 0 ALIAS firstreader NOUPDATE
                DbSelectArea("firstreader")
                VAR first := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
                XunitAssert.True(first:HasWriteRules)
                XunitAssert.NotSame(rules, first:RecordRuleProperties)
                XunitAssert.Equal(expression, first:RecordRuleProperties:GetValue<STRING>(DatabasePropertyType.RuleExpression))
                XunitAssert.Equal(message, first:RecordRuleProperties:GetValue<STRING>(DatabasePropertyType.RuleText))
                first:RecordRuleProperties:Add(DatabasePropertyType.RuleText, "local")
                XunitAssert.Equal(message, rules:GetValue<STRING>(DatabasePropertyType.RuleText))
                XunitAssert.True(DbCloseArea("guarded"))
                USE (tablePath) AGAIN IN 0 ALIAS secondreader NOUPDATE
                DbSelectArea("secondreader")
                VAR second := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
                XunitAssert.True(second:HasWriteRules)
                XunitAssert.NotSame(first:RecordRuleProperties, second:RecordRuleProperties)
                XunitAssert.Equal("local", second:RecordRuleProperties:GetValue<STRING>(DatabasePropertyType.RuleText))
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ReaderWithoutRecordRules(emptyProperties AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR plainrows (id I)
                VAR source := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
                IF emptyProperties
                    source:RecordRuleProperties := DatabasePropertyCollection{}
                ENDIF
                USE (DBF()) AGAIN IN 0 ALIAS plainreader NOUPDATE
                DbSelectArea("plainreader")
                VAR reader := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
                XunitAssert.False(reader:HasWriteRules)
                IF emptyProperties
                    XunitAssert.NotSame(source:RecordRuleProperties, reader:RecordRuleProperties)
                    XunitAssert.Empty(reader:RecordRuleProperties)
                ELSE
                    XunitAssert.Null(reader:RecordRuleProperties)
                ENDIF
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD RenamedTableReaderKeepsCatalogMetadata() AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE stock (id I PRIMARY KEY, code C(5) UNIQUE, CustomerLimit I DEFAULT 5)
                INSERT INTO stock (id, code) VALUES (7, "blue")
                INDEX ON CustomerLimit TAG bylimit
                VAR tablePath := DBF()
                DbCloseArea()
                XunitAssert.True(__VFPRenameTable("stock", "InventoryEntries"))
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "original", FALSE, FALSE))
                VAR source := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
                VAR physicalName := source:GetField(3):Name
                VAR catalog := source:DbcName
                USE (tablePath) AGAIN IN 0 ALIAS stockreader NOUPDATE
                DbSelectArea("stockreader")
                XunitAssert.True(DbCloseArea("original"))
                VAR reader := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
                XunitAssert.True(IsTransactable())
                XunitAssert.True(IsReadOnly())
                XunitAssert.Equal(catalog, reader:DbcName)
                XunitAssert.Equal("CustomerLimit", FieldName(3))
                XunitAssert.Equal("CustomerLimit", reader:GetField(3):ColumnName)
                XunitAssert.Equal("5", reader:GetField(3):DefaultValue:Trim())
                XunitAssert.Equal(3, (INT)FieldPos(physicalName))
                XunitAssert.Equal(3, (INT)FieldPos("customerlimit"))
                SET ORDER TO TAG id
                XunitAssert.True(Primary())
                XunitAssert.False(Candidate())
                SET ORDER TO TAG code
                XunitAssert.True(Candidate())
                XunitAssert.False(Primary())
                SET ORDER TO TAG bylimit
                XunitAssert.True(DbSeek(5))
                XunitAssert.Equal(7, (INT)FieldGet(1))
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CascadeWithAttachedReader(commitChanges AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE parents (id C(1) PRIMARY KEY)
                INSERT INTO parents VALUES ("A")
                CREATE TABLE children (pid C(1) REFERENCES parents)
                INDEX ON UPPER(pid) TAG childkey
                INSERT INTO children VALUES ("A")
                VAR relation := DbcManager.ActiveDatabase:FindTable("children"):Relations[0]
                relation:Properties:Add(DatabasePropertyType.RelatedChild, "childkey")
                relation:RIInfo := "CCR"
                EnableRiTable("children")
                DbSelectArea("parents")
                EnableRiTable("parents")
                DbSelectArea("children")
                VAR tablePath := DBF()
                VAR areas := RuntimeState.Workareas
                VAR writer := areas:CurrentWorkarea
                USE (tablePath) AGAIN IN 0 ALIAS childcopy NOUPDATE
                DbSelectArea("childcopy")
                VAR reader := areas:CurrentWorkarea
                // Alias dictionary order varies. Put the reader first for RI lookups.
                IF Object.ReferenceEquals(writer, DbTableFileSwap.FindOpenTable(tablePath))
                    VAR first := writer:Area
                    VAR second := reader:Area
                    XunitAssert.True(areas:MoveArea(reader, areas:FindEmptyArea(TRUE), "spare"))
                    XunitAssert.True(areas:MoveArea(writer, second, "childcopy"))
                    XunitAssert.True(areas:MoveArea(reader, first, "children"))
                ENDIF
                XunitAssert.Same(reader, DbTableFileSwap.FindOpenTable(tablePath))
                DbSelectArea(writer:Area)
                XunitAssert.False(writer:PutValue(1, "X"))
                RuntimeState.LastRddError := NULL
                DbSelectArea("parents")
                BEGIN TRANSACTION
                    UPDATE parents SET id = "B" WHERE id = "A"
                    XunitAssert.Equal("B", (STRING)reader:GetValue(1))
                    XunitAssert.True(DbCloseArea(writer:Alias))
                    // Reuse the parked owner's area before evaluating the expression key again.
                    CREATE CURSOR unrelated (pid C(1))
                    INSERT INTO unrelated VALUES ("X")
                    UPDATE parents SET id = "C" WHERE id = "B"
                    XunitAssert.Equal("C", (STRING)reader:GetValue(1))
                IF commitChanges
                    END TRANSACTION
                ELSE
                    ROLLBACK
                ENDIF
                XunitAssert.True(IsReadOnly(reader:Alias))
                XunitAssert.Equal(IIF(commitChanges, "C", "A"), (STRING)reader:GetValue(1))
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE)];
        [InlineData(FALSE, TRUE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD RemoveTableFiles(memo AS LOGIC, indexed AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                IF memo
                    CREATE TABLE ownedrows (id I, body M)
                    INSERT INTO ownedrows VALUES (7, "memo")
                ELSE
                    CREATE TABLE ownedrows (id I)
                    INSERT INTO ownedrows VALUES (7)
                ENDIF
                IF indexed
                    INDEX ON id TAG id
                ENDIF
                VAR fileName := (STRING)DbInfo(DBI_FULLPATH)
                VAR memoPath := System.IO.Path.ChangeExtension(fileName, ".fpt")
                VAR indexPath := System.IO.Path.ChangeExtension(fileName, ".cdx")
                XunitAssert.Equal(memo, System.IO.File.Exists(memoPath))
                XunitAssert.Equal(indexed, System.IO.File.Exists(indexPath))
                USE IN ownedrows
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", fileName, "openone", TRUE, FALSE))
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", fileName, "opentwo", TRUE, TRUE))
                CREATE CURSOR keeper (id I)
                IF indexed
                    REMOVE TABLE ownedrows RECYCLE
                ELSE
                    REMOVE TABLE ownedrows DELETE
                ENDIF
                XunitAssert.True(Used("keeper"))
                XunitAssert.False(Used("openone"))
                XunitAssert.False(Used("opentwo"))
                XunitAssert.Null(DbcManager.ActiveDatabase:FindTable("ownedrows"))
                XunitAssert.False(System.IO.File.Exists(fileName))
                XunitAssert.False(System.IO.File.Exists(memoPath))
                XunitAssert.False(System.IO.File.Exists(indexPath))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD MissingRemovalTarget() AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE lostrows (id I)
                VAR fileName := (STRING)DbInfo(DBI_FULLPATH)
                USE IN lostrows
                System.IO.File.Move(fileName, fileName + ".held")
                VAR stray := System.IO.Path.ChangeExtension(fileName, ".fpt")
                System.IO.File.WriteAllText(stray, "unrelated")
                XunitAssert.False(__VFPRemoveTable("lostrows", TRUE, FALSE))
                XunitAssert.Equal("unrelated", System.IO.File.ReadAllText(stray))
                XunitAssert.NotNull(DbcManager.ActiveDatabase:FindTable("lostrows"))
                RuntimeState.LastRddError := NULL
                System.IO.File.Move(stray, stray + ".held")
                XunitAssert.True(__VFPRemoveTable("lostrows", TRUE, FALSE))
                XunitAssert.Null(DbcManager.ActiveDatabase:FindTable("lostrows"))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD AddAndDetach() AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                VAR database := DbcManager.ActiveDatabase
                CREATE TABLE linkrows FREE (id I, qty I NULL, note M)
                INSERT INTO linkrows VALUES (7, NULL, "original")
                INDEX ON id TAG id
                VAR fileName := (STRING)DbInfo(DBI_FULLPATH)
                USE IN linkrows
                VAR original := Convert.ToBase64String(System.IO.File.ReadAllBytes(fileName))
                CREATE CURSOR keeper (id I)
                VAR saved := Select()
                XunitAssert.True(__VFPAddTable(fileName, ""))
                XunitAssert.Equal(saved, Select())
                XunitAssert.Equal(3, database:FindTable("linkrows"):Fields:Count)
                XunitAssert.False(__VFPAddTable(fileName, "duplicate"))
                XunitAssert.Null(database:FindTable("duplicate"))
                RuntimeState.LastRddError := NULL
                BEGIN USING VAR held := System.IO.FileStream{fileName, System.IO.FileMode.Open, System.IO.FileAccess.Read, System.IO.FileShare.None}
                    XunitAssert.False(__VFPRemoveTable("linkrows", FALSE, FALSE))
                    XunitAssert.NotNull(database:FindTable("linkrows"))
                END USING
                RuntimeState.LastRddError := NULL
                XunitAssert.True(__VFPRemoveTable("linkrows", FALSE, FALSE))
                XunitAssert.Equal(saved, Select())
                XunitAssert.Null(database:FindTable("linkrows"))
                XunitAssert.Equal(original, Convert.ToBase64String(System.IO.File.ReadAllBytes(fileName)))
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", fileName, "verifyrows", FALSE, FALSE))
                XunitAssert.Equal(7, (INT)FieldGet(1))
                XunitAssert.True(IsNull(FieldGet(2)))
                XunitAssert.Equal("original", (STRING)FieldGet(3))
                XunitAssert.True(DbSeek(7))
            }, FALSE)
            RETURN
    END CLASS
END NAMESPACE
