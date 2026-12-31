USING System
USING Xunit
USING XSharp
USING XSharp.Data.Sql
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.EmbeddedSql.DialectTests
[CollectionDefinition("Macro compiler", DisableParallelization := TRUE)];
PUBLIC CLASS MacroCompilerCollection
END CLASS

[Collection("Macro compiler")];
PUBLIC CLASS SelectTests
    [Theory, InlineData("DBFCDX"), InlineData("DBFVFP"), InlineData("DBF"), InlineData("DBFNTX")];
    PUBLIC METHOD XBaseCandidates(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path => XSharp.TestSupport.XBasePredicateTests.CheckDriver(path, driver) })
        RETURN

    [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP")];
    [InlineData("DBFDBT"), InlineData("DBFFPT"), InlineData("DBFMEMO"), InlineData("DBFMEMOCDX")];
    PUBLIC METHOD CursorResults(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path =>
            Assert.True(DbCreate(path, {{"id", "N", 8, 0}}, driver, TRUE, "items"))
            FOR VAR n := 1 TO 3
                DbAppend()
                FieldPut(1, n)
            NEXT
            VAR caps := SqlRddDrivers.Capabilities(RuntimeState.Workareas:CurrentWorkarea)
            Assert.True(caps:HasFlag(SqlRddCapabilities.AutoOpen))
            Assert.True(caps:HasFlag(SqlRddCapabilities.IndependentReaders))
            CheckResults(1)
            Assert.True(caps:HasFlag(SqlRddCapabilities.Write))
            Assert.True(caps:HasFlag(SqlRddCapabilities.StableFields))
            SELECT COUNT(1) AS total FROM items INTO CURSOR counts
            Assert.Equal(3, (INT)FieldGet(1))
        })
        RETURN

    [Theory, InlineData("DELIM"), InlineData("CSV"), InlineData("TSV"), InlineData("SDF")];
    PUBLIC METHOD TextSource(driver AS STRING) AS VOID
        SELF:RunWithDriver("DBF", { path =>
            VAR source := System.IO.Path.ChangeExtension(path, ".txt")
            VAR header := IIF(driver == "CSV" .OR. driver == "TSV", e"txt\r\n", "")
            System.IO.File.WriteAllText(source, header + e"one\r\ntwo\r\nend\r\n")
            Assert.True(CoreDb.Create(source, <RddFieldInfo>{RddFieldInfo{"txt", "C", 3, 0}}, ;
                driver, TRUE, "lines", "", TRUE, TRUE))
            VAR reader := RuntimeState.Workareas:CurrentWorkarea
            Assert.Equal(3u, reader:RecCount)
            Assert.Equal("one", (STRING)FieldGet(1))
            DbSkip()
            Assert.Equal("two", (STRING)FieldGet(1))
            FOR VAR pass := 1 TO 2
                SELECT txt FROM lines INTO CURSOR words
                Assert.Equal(3, RuntimeState.Tally)
                Assert.Equal("one", (STRING)FieldGet(1))
                DbGoBottom()
                Assert.Equal("end", (STRING)FieldGet(1))
                Assert.Equal(2u, reader:RecNo)
                Assert.Equal("two", (STRING)reader:GetValue(1))
                DbCloseArea()
            NEXT
        })
        RETURN

    [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX")];
    PUBLIC METHOD TemporaryIndexDefaults(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path =>
            Assert.True(RuntimeState.SqlOptimizeTemporaryIndexes)
            Assert.True(RuntimeState.SqlOptimizeTemporaryDiskIndexes)
            Assert.True(DbCreate(path, {{"id", "N", 8, 0}}, driver, TRUE, "items"))
            FOR VAR n := 1 TO 128
                DbAppend()
                FieldPut(1, n)
            NEXT
            SELECT id FROM items WHERE id <= 64 INTO CURSOR limits READWRITE
            SELECT COUNT(*) AS total FROM limits a JOIN items b ON b.id >= a.id AND b.id <= a.id INTO CURSOR counts
            Assert.Equal(64, (INT)FieldGet(1))
            Assert.Equal(1, RuntimeState.Tally)
            Assert.Single(System.IO.Directory.GetFiles(SetDefault(), "*.dbf"))
        })
        RETURN

    [Fact];
    PUBLIC METHOD CustomStorage() AS VOID
        XSharp.RDD.RegisteredRDD.Add(XSharp.RDD.RegisteredRDD{"STAGEROWS", TYPEOF(StageRows)})
        SqlRddDrivers.RegisterStorage(TYPEOF(StageRows), { name, aliasName, fields => MemoryStage{aliasName, fields} })
        SELF:RunWithDriver("STAGEROWS", { path =>
            CREATE TABLE fresh (id N(8))
            Assert.Equal(0, (INT)RecCount())
            Assert.True(Used("fresh"))
            Assert.True(CoreDb.UseArea(TRUE, TYPEOF(MemoryRows), path, "items", FALSE, FALSE))
            SELECT id FROM items WHERE id>1 INTO TABLE copies
            Assert.Equal(2, RuntimeState.Tally)
            Assert.Equal(2, (INT)FieldGet(1))
            DbGoBottom()
            Assert.Equal(3, (INT)FieldGet(1))
            VAR original := RuntimeState.Workareas:CurrentWorkarea
            Assert.ThrowsAny<Exception>({ => __SqlCreateTableCommon("CREATE TABLE copies (id N(8))") })
            Assert.ThrowsAny<Exception>({ => __SqlCreateTableCommon("CREATE TABLE invalid (id N(8), other N(8))") })
            Assert.False(Used("invalid"))
            Assert.ThrowsAny<Exception>({ => __SqlSelectCommon("SELECT id FROM items INTO TABLE broken") })
            Assert.False(Used("broken"))
            Assert.Same(original, RuntimeState.Workareas:CurrentWorkarea)
            Assert.Empty(System.IO.Directory.GetFiles(SetDefault()))
        })
        RETURN

    [Fact];
    PUBLIC METHOD CustomWrites() AS VOID
        XSharp.RDD.RegisteredRDD.Add(XSharp.RDD.RegisteredRDD{"MEMORYROWS", TYPEOF(WritableRows)})
        SqlRddDrivers.Register(TYPEOF(WritableRows), SqlRddCapabilities.AutoOpen | SqlRddCapabilities.Write)
        SqlRddDrivers.Register(TYPEOF(InsertRows), SqlRddCapabilities.Insert)
        SELF:RunWithDriver("MEMORYROWS", { path =>
            SELECT id FROM remote WHERE id > 1 INTO CURSOR hits
            Assert.Equal(2, RuntimeState.Tally)
            Assert.False(Used("remote"))
            Assert.True(CoreDb.UseArea(TRUE, TYPEOF(WritableRows), path, "items", FALSE, FALSE))
            INSERT INTO items (id) VALUES (4)
            UPDATE items SET id=5 WHERE id=4
            DELETE FROM items WHERE id=2
            DbSelectArea("items")
            Assert.Equal(4, (INT)RecCount())
            DbGoBottom()
            Assert.Equal(5, (INT)FieldGet(1))
            DbGoTo(2)
            Assert.True(Deleted())
            DbCloseArea()
            Assert.True(CoreDb.UseArea(TRUE, TYPEOF(InsertRows), path, "items", FALSE, FALSE))
            INSERT INTO items (id) VALUES (7)
            Assert.ThrowsAny<Exception>({ => __SqlUpdateCommon("UPDATE items SET id=6") })
            Assert.ThrowsAny<Exception>({ => __SqlDeleteCommon("DELETE FROM items") })
            DbGoBottom()
            Assert.Equal(7, (INT)FieldGet(1))
            Assert.False(Deleted())
        })
        RETURN

    [Fact];
    PUBLIC METHOD StableCustomSource() AS VOID
        SqlRddDrivers.Register(TYPEOF(StableRows), SqlRddCapabilities.StableFields)
        SELF:RunWithDriver("DBF", { path =>
            Assert.True(CoreDb.UseArea(TRUE, TYPEOF(StableRows), path, "items", FALSE, FALSE))
            CheckResults(1)
            SELECT COUNT(1) AS total FROM items INTO CURSOR counts
            Assert.Equal(3, (INT)FieldGet(1))
            SELECT COUNT(1) AS total FROM items WHERE id>1 INTO CURSOR filtered
            Assert.Equal(2, (INT)FieldGet(1))
        })
        RETURN

    [Fact];
    PUBLIC METHOD IndependentSource() AS VOID
        SELF:RunWithDriver("DBF", { path =>
            Assert.True(CoreDb.UseArea(TRUE, TYPEOF(MemoryRows), path, "items", FALSE, FALSE))
            CheckResults(1)
            SELECT a.id FROM items a JOIN items b ON a.id=b.id ORDER BY a.id INTO CURSOR twins
            Assert.Equal(3, RuntimeState.Tally)
            Assert.Equal(1, (INT)FieldGet(1))
            Assert.ThrowsAny<Exception>({ => __SqlUpdateCommon("UPDATE items SET id=5 WHERE id=2") })
            SELECT id FROM items ORDER BY id INTO CURSOR unchanged
            Assert.Equal(3, RuntimeState.Tally)
            DbGoTo(2)
            Assert.Equal(2, (INT)FieldGet(1))
        })
        RETURN

    [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP")];
    [InlineData("DBFDBT"), InlineData("DBFFPT")];
    PUBLIC METHOD ClosedSources(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path =>
            VAR source := System.IO.Path.Combine(SetDefault(), "closed.dbf")
            Assert.True(DbCreate(source, {{"id", "N", 8, 0}}, driver, TRUE, "original"))
            DbAppend()
            FieldPut(1, 7)
            DbCloseArea()
            CREATE CURSOR caller (id I)
            VAR callerArea := RuntimeState.Workareas:CurrentWorkarea
            SELECT a.id FROM closed a JOIN closed b ON a.id=b.id INTO CURSOR pairs
            Assert.Equal(7, (INT)FieldGet(1))
            Assert.False(Used("closed"))
            DbCloseArea()
            DbSelectArea("caller")
            Assert.ThrowsAny<Exception>({ => __SqlSelectCommon("SELECT missingcol FROM closed INTO CURSOR failed") })
            Assert.Same(callerArea, RuntimeState.Workareas:CurrentWorkarea)
            Assert.False(Used("closed"))
            Assert.False(Used("failed"))
            Assert.ThrowsAny<Exception>({ => __SqlDeleteCommon("DELETE FROM closed") })
            Assert.False(Used("closed"))
            VAR optionName := "XSharp.EmbeddedSql.OpenWriteTargets"
            AppContext.TryGetSwitch(optionName, OUT VAR old)
            TRY
                AppContext.SetSwitch(optionName, TRUE)
                UPDATE closed SET id=8 WHERE id=7
                Assert.True(Used("closed"))
                DbSelectArea("closed")
                Assert.Equal(driver, RuntimeState.Workareas:CurrentWorkarea:Driver)
                DbGoTop()
                Assert.Equal(8, (INT)FieldGet(1))
            FINALLY
                AppContext.SetSwitch(optionName, old)
            END TRY
        })
        RETURN

    [Fact];
    PUBLIC METHOD SelectFailureRestoresState() AS VOID
        SELF:RunWithDriver("DBFVFP", { path =>
            CREATE TABLE items FREE (id I)
            INSERT INTO items VALUES (1)
            INSERT INTO items VALUES (2)
            CREATE CURSOR caller (id I)
            VAR original := RuntimeState.Workareas:CurrentWorkarea
            VAR areas := RuntimeState.Workareas:OpenAliases:Count
            RuntimeState.Tally := 37

            // The derived cursor has already changed the selected area and tally.
            VAR failure := Assert.ThrowsAny<Exception>({ =>
                SELECT d.id FROM (SELECT id FROM items) d WHERE d.id = (SELECT id FROM items) INTO CURSOR recovered
            })
            Assert.Contains("more than one record", failure:Message)
            Assert.Same(original, RuntimeState.Workareas:CurrentWorkarea)
            Assert.Equal(areas, RuntimeState.Workareas:OpenAliases:Count)
            Assert.Equal(37, RuntimeState.Tally)
            Assert.False(Used("recovered"))

            SELECT d.id FROM (SELECT id FROM items) d WHERE d.id = (SELECT id FROM items WHERE id = 2) INTO CURSOR recovered
            Assert.Equal("RECOVERED", Alias():ToUpperInvariant())
            Assert.Equal(2, (INT)FieldGet(1))
            Assert.Equal(1, RuntimeState.Tally)
            DbSelectArea("items")
            DbCloseArea()
            DbSelectArea("caller")
            VAR strict := "XSharp.EmbeddedSql.RequireOpenAliases"
            AppContext.TryGetSwitch(strict, OUT VAR prior)
            TRY
                AppContext.SetSwitch(strict, TRUE)
                VAR closed := Assert.ThrowsAny<Exception>({ =>
                    SELECT id FROM items INTO CURSOR unwanted
                })
                Assert.Contains("not open", closed:Message)
            FINALLY
                AppContext.SetSwitch(strict, prior)
            END TRY
            Assert.False(Used("items"))
            Assert.False(Used("unwanted"))
            Assert.Same(original, RuntimeState.Workareas:CurrentWorkarea)
            Assert.Equal(areas, RuntimeState.Workareas:OpenAliases:Count)
            Assert.Equal(1, RuntimeState.Tally)
        })
        RETURN

    [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP")];
    PUBLIC METHOD ImplicitResultOverTable(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path =>
            Assert.True(DbCreate(path, {{"id", "N", 8, 0}}, driver, TRUE, "Query"))
            DbAppend()
            FieldPut(1, 7)
            VAR area := RuntimeState.CurrentWorkarea
            SELECT id + 1 AS nextid FROM Query
            Assert.Equal("QUERY", Alias():ToUpperInvariant())
            Assert.Equal(area, RuntimeState.CurrentWorkarea)
            Assert.True((LOGIC)DbInfo(DBI_ISREADONLY))
            Assert.Equal(8, (INT)FieldGet(1))
            DbCloseArea()
            Assert.True(DbUseArea(TRUE, driver, path, "original", FALSE, FALSE))
            Assert.Equal(7, (INT)FieldGet(1))
        })
        RETURN

    [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP")];
    [InlineData("DBFDBT"), InlineData("DBFFPT"), InlineData("DBFMEMO"), InlineData("DBFMEMOCDX")];
    PUBLIC METHOD WriteResults(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path => CheckWrites(path, driver, 2) })
        RETURN

    [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP")];
    PUBLIC METHOD WorkAreaFilters(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path => CheckWorkAreaFilters(path, driver) })
        RETURN

    [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP")];
    [InlineData("DBFDBT"), InlineData("DBFFPT"), InlineData("DBFMEMO"), InlineData("DBFMEMOCDX")];
    PUBLIC METHOD WriteFailures(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path => CheckWriteFailures(path, driver) })
        RETURN

    [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP")];
    [InlineData("DBFDBT"), InlineData("DBFFPT"), InlineData("DBFMEMO"), InlineData("DBFMEMOCDX")];
    PUBLIC METHOD LockConflict(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path => CheckLockedWrite(path, driver) })
        RETURN

    [Theory, InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP")];
    PUBLIC METHOD IndexMaintenance(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path => CheckIndexedWrite(path, driver) })
        RETURN

    [Fact];
    PUBLIC METHOD NullAndAutoIncrement() AS VOID
        SELF:RunWithDriver("DBFVFP", { path => CheckNullWrites(path) })
        RETURN

    [Fact];
    PUBLIC METHOD CommandPrecedence() AS VOID
        SELF:RunWithDriver("DBFCDX", { path => CheckCommands(path) })
        RETURN

    [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP")];
    PUBLIC METHOD ArrayAndNamedRows(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path => CheckArrayAndNamedRows(path, driver) })
        RETURN

    [Theory, InlineData("DBF"), InlineData("CAVODBF"), InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP")];
    [InlineData("DBFDBT"), InlineData("DBFFPT"), InlineData("DBFMEMO"), InlineData("DBFMEMOCDX")];
    PUBLIC METHOD PersistentOutputs(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path => CheckPersistentOutputs(IIF(driver == "CAVODBF", "DBF", driver)) })
        RETURN

    [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX")];
    [InlineData("DBFDBT"), InlineData("DBFFPT"), InlineData("DBFMEMO"), InlineData("DBFMEMOCDX")];
    PUBLIC METHOD ClassicRestrictions(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path => CheckClassicRestrictions(driver) })
        RETURN

    [Theory, InlineData("DBFNTX"), InlineData("DBFCDX")];
    [InlineData("DBFDBT"), InlineData("DBFFPT"), InlineData("DBFMEMO"), InlineData("DBFMEMOCDX")];
    PUBLIC METHOD ClassicMemos(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path => CheckClassicMemos(driver) })
        RETURN

    [Theory, InlineData("DBFNTX"), InlineData("DBFCDX")];
    [InlineData("DBFDBT"), InlineData("DBFFPT"), InlineData("DBFMEMO"), InlineData("DBFMEMOCDX")];
    PUBLIC METHOD ClassicRecovery(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path => CheckClassicRecovery(driver) })
        RETURN

    [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP"), InlineData("DBFBLOB")];
    [InlineData("DBFMEMO"), InlineData("DBFMEMOCDX")];
    PUBLIC METHOD CursorDriver(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path => CheckCursorDriver(driver) })
        RETURN

    [Theory, InlineData("DBFMEMO"), InlineData("DBFMEMOCDX")];
    PUBLIC METHOD DbvOutput(driver AS STRING) AS VOID
        SELF:RunWithDriver(driver, { path => CheckDbvOutput(driver) })
        RETURN

    [Fact];
    PUBLIC METHOD CursorDefinitions() AS VOID
        SELF:RunWithDriver("DBF", { path => CheckCursorDefinitions() })
        RETURN

    [Fact];
    PUBLIC METHOD ArrayDefinitions() AS VOID
        SELF:RunWithDriver("DBFVFP", { path => CheckArrayDefinitions() })
        RETURN

    [Fact];
    PUBLIC METHOD TableDestinations() AS VOID
        SELF:RunWithDriver("DBFVFP", { path => CheckTableDestinations() })
        RETURN

    [Fact];
    PUBLIC METHOD ProtectedTables() AS VOID
        SELF:RunWithDriver("DBFVFP", { path => CheckProtectedTables(path) })
        RETURN

    [Fact];
    PUBLIC METHOD FoxExpressionNamesRemainAvailable() AS VOID
        SELF:RunWithDriver("DBFVFP", { path =>
            Assert.Equal(12, VarType(Cast(5)))
            Assert.Throws<XSharp.MacroCompiler.CompilationError>({ => MCompile("CAST(5 AS I)") })
        })
        RETURN

    PRIVATE STATIC METHOD Cast(value AS INT) AS INT
        RETURN value + 1

    PRIVATE STATIC METHOD VarType(value AS INT) AS INT
        RETURN value * 2

    [Fact];
    PUBLIC METHOD LogicalConstants() AS VOID
        SELF:RunWithDriver("DBFVFP", { path =>
            CREATE CURSOR litrows (flag L)
            INSERT INTO litrows VALUES (.T.)
            UPDATE litrows SET flag = FALSE WHERE flag = TRUE
            SELECT TrUe AS val, EMPTY(fAlSe) AS nested FROM litrows WHERE flag = FALSE INTO CURSOR litout
            Assert.Equal(1, (INT)RecCount())
            Assert.True((LOGIC)FieldGet(1))
            Assert.True((LOGIC)FieldGet(2))
            DbCloseArea()
            VAR sql := "SELECT FaLs AS val, EMPTY(FALS) AS nested FROM litrows INTO CURSOR litout"
            IF RuntimeState.Dialect == XSharpDialect.VO .OR. RuntimeState.Dialect == XSharpDialect.Harbour
                __SqlSelectCommon(sql)
                Assert.False((LOGIC)FieldGet(1))
                Assert.True((LOGIC)FieldGet(2))
            ELSE
                VAR failure := Assert.ThrowsAny<Error>({ => __SqlSelectCommon(sql) })
                Assert.Equal(1806u, failure:SubCode)
            ENDIF
        })
        RETURN

    [Fact];
    PUBLIC METHOD ScalarProjections() AS VOID
        SELF:RunWithDriver("DBFVFP", { path => CheckScalarProjections() })
        RETURN

    [Fact];
    PUBLIC METHOD ScalarPredicates() AS VOID
        SELF:RunWithDriver("DBFVFP", { path => CheckScalarPredicates() })
        RETURN

    [Fact];
    PUBLIC METHOD ScalarWrites() AS VOID
        SELF:RunWithDriver("DBFVFP", { path => CheckScalarWrites() })
        RETURN

    [Fact];
    PUBLIC METHOD ScalarFailures() AS VOID
        SELF:RunWithDriver("DBFVFP", { path => CheckScalarFailures() })
        RETURN

    PRIVATE METHOD RunWithDriver(driver AS STRING, runTest AS Action<STRING>) AS VOID
        VAR switchName := "XSharp.VFP.EmbeddedSql.DisableOptimizations"
        AppContext.TryGetSwitch(switchName, OUT VAR disabled)
        VAR previous := RuntimeState.Dialect
        VAR original := RddSetDefault()
        VAR deletedSetting := SetDeleted(FALSE)
        VAR folder := System.IO.Path.Combine(System.IO.Path.GetTempPath(), Guid.NewGuid():ToString("N"))
        VAR previousFolder := SetDefault()
        VAR safety := SetSafety()
        VAR compileRule := XSharp.RDD.DbRuleEvaluation.CompilePredicate
        System.IO.Directory.CreateDirectory(folder)
        TRY
            RddSetDefault(driver)
            VAR parts := SELF:GetType():Assembly:GetName():Name:Split(c'.')
            RuntimeState.Dialect := (XSharpDialect)Enum.Parse(TYPEOF(XSharpDialect), parts[parts:Length], TRUE)
            VAR host := RuntimeState.Dialect
            VAR autoLock := RuntimeState.AutoLock
            VAR autoUnlock := RuntimeState.AutoUnLock
            FOR VAR pass := 1 TO 2
                AppContext.SetSwitch(switchName, pass == 2)
                VAR work := System.IO.Path.Combine(folder, pass:ToString())
                System.IO.Directory.CreateDirectory(work)
                SetDefault(work)
                runTest(System.IO.Path.Combine(work, driver + ".dbf"))
                Assert.Equal(host, RuntimeState.Dialect)
                Assert.Same(autoLock, RuntimeState.AutoLock)
                Assert.Same(autoUnlock, RuntimeState.AutoUnLock)
                Assert.Equal(driver, RddSetDefault())
                DbCloseAll()
            NEXT
        FINALLY
            AppContext.SetSwitch(switchName, disabled)
            DbCloseAll()
            RddSetDefault(original)
            RuntimeState.Dialect := previous
            SetDeleted(deletedSetting)
            SetDefault(previousFolder)
            SetSafety(safety)
            XSharp.RDD.DbRuleEvaluation.CompilePredicate := compileRule
            System.IO.Directory.Delete(folder, TRUE)
        END TRY
        RETURN
END CLASS

FUNCTION CheckResults(minimum AS INT) AS VOID
    LOCAL target := "hits" AS STRING
    #xtranslate id > localMinimum => id > minimum
    SELECT id FROM items WHERE id > localMinimum ORDER BY id DESC INTO CURSOR (target)
    Assert.True(Used(target))
    Assert.Equal(2, RuntimeState.Tally)
    Assert.Equal(3, (INT)FieldGet(1))
    SELECT items
    Assert.Equal("ITEMS", Alias():ToUpperInvariant())
    SELECT a.id, b.id AS matched FROM items a LEFT JOIN hits b ON a.id = b.id ORDER BY a.id INTO CURSOR joined
    Assert.Equal(3, RuntimeState.Tally)
    Assert.True(RuntimeState.Workareas:CurrentWorkarea:GetValue(2) == DBNull.Value)
    SELECT id FROM items WHERE id IN (SELECT id FROM hits) INTO CURSOR subset READWRITE
    Assert.Equal(2, RuntimeState.Tally)
    SELECT a.id FROM joined a JOIN joined b ON a.matched = b.matched INTO CURSOR pairs
    Assert.Equal(2, RuntimeState.Tally)
    SELECT id FROM joined WHERE matched IS NULL AND .NULL. IS NULL INTO CURSOR unmatched
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(1, (INT)FieldGet(1))
    SELECT COUNT(matched) AS n FROM joined
    Assert.Equal("QUERY", Alias():ToUpperInvariant())
    Assert.True((LOGIC)DbInfo(DBI_ISREADONLY))
    Assert.False(Used("QUERYRESULT"))
    Assert.Equal(2, (INT)FieldGet(1))
    SELECT id, COUNT(*) AS n FROM items GROUP BY id ORDER BY id INTO CURSOR grouped
    Assert.Equal(3, RuntimeState.Tally)
    Assert.Equal(1, (INT)FieldGet(2))
    Assert.ThrowsAny<Exception>({ => __SqlSelectCommon("SELECT id FROM missing_source INTO CURSOR grouped") })
    Assert.Equal("GROUPED", Alias():ToUpperInvariant())
    Assert.Equal(3, RuntimeState.Tally)
    SELECT id FROM items WHERE id > 50 INTO CURSOR emptyset
    Assert.Equal(0, RuntimeState.Tally)
    Assert.ThrowsAny<Exception>({ => __SqlSelectCommon("SELECT * FROM missing_source") })
    Assert.Equal("EMPTYSET", Alias():ToUpperInvariant())
    Assert.Equal(0, RuntimeState.Tally)
    SELECT Query
    Assert.Equal(2, (INT)FieldGet(1))
    SELECT id FROM items WHERE id > 50
    Assert.Equal("QUERY", Alias():ToUpperInvariant())
    Assert.True((LOGIC)DbInfo(DBI_ISREADONLY))
    Assert.True(Eof())
    Assert.Equal(0, RuntimeState.Tally)
    RETURN
END NAMESPACE
