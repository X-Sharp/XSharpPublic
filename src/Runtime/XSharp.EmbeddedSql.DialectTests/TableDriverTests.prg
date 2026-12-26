USING System
USING System.Collections.Concurrent
USING System.IO
USING System.Reflection
USING Xunit
USING XSharp
USING XSharp.Data.Sql
USING XSharp.RDD

BEGIN NAMESPACE XSharp.EmbeddedSql.DialectTests

FUNCTION ReopenOutput(driver AS STRING, name AS STRING) AS VOID
    Assert.Equal(name:ToUpperInvariant(), Alias():ToUpperInvariant())
    Assert.Equal(driver, RuntimeState.Workareas:CurrentWorkarea:Driver)
    VAR tablePath := System.IO.Path.Combine(SetDefault(), name + ".dbf")
    DbCloseArea()
    VAR version := (INT)File.ReadAllBytes(tablePath)[1]
    IF driver == "DBFVFP"
        Assert.InRange(version, 0x30, 0x32)
    ELSE
        Assert.True(version == 0x03 .OR. version == 0x07 .OR. version == 0x83 .OR. version == 0x87 .OR. version == 0xF5)
    ENDIF
    Assert.True(DbUseArea(TRUE, driver, tablePath, name, FALSE, FALSE))
    RETURN

FUNCTION CheckPersistentOutputs(driver AS STRING) AS VOID
    CREATE TABLE sales (id N(8), label C(12), qty N(10,2), paid L, due D)
    INSERT INTO sales VALUES (1, "one", 12.25, TRUE, SToD("20260228"))
    INSERT INTO sales VALUES (2, "two", 7.25, FALSE, SToD("20260301"))
    ReopenOutput(driver, "sales")
    Assert.Equal(2, (INT)RecCount())
    Assert.Equal(12.25, (REAL8)FieldGet(3))
    Assert.True((LOGIC)FieldGet(4))
    Assert.Equal("20260228", DToS((DATE)FieldGet(5)))
    LOCAL layout := DbStruct() AS ARRAY
    CREATE TABLE replica FREE FROM ARRAY layout
    Assert.Equal((INT)ALen(layout), (INT)FCount())
    INSERT INTO replica SELECT * FROM sales
    ReopenOutput(driver, "replica")
    Assert.Equal(2, (INT)RecCount())
    Assert.Equal(10, RuntimeState.Workareas:CurrentWorkarea:GetField(3):Length)
    Assert.Equal(2, RuntimeState.Workareas:CurrentWorkarea:GetField(3):Decimals)
    LOCAL limits := {{"tenletters", "C", 254, 0}, {"amount", "N", 20, 18, "amount"}, {"active", "L", 1, 0, "active", 0}} AS ARRAY
    CREATE TABLE limits_out FROM ARRAY limits
    ReopenOutput(driver, "limits_out")
    Assert.Equal((INT)ALen(limits), (INT)FCount())
    Assert.Equal("TENLETTERS", FieldName(1):ToUpperInvariant())
    Assert.Equal(254, RuntimeState.Workareas:CurrentWorkarea:GetField(1):Length)
    Assert.Equal(18, RuntimeState.Workareas:CurrentWorkarea:GetField(2):Decimals)
    CREATE CURSOR extras (id N(8), extra N(4))
    INSERT INTO extras VALUES (2, 1)
    SELECT s.id, s.label, s.qty + e.extra AS total, s.paid, s.due FROM sales s JOIN extras e ON e.id = s.id INTO TABLE matched
    Assert.Equal(1, RuntimeState.Tally)
    ReopenOutput(driver, "matched")
    Assert.Equal(2, (INT)FieldGet(1))
    Assert.Equal("two", AllTrim((STRING)FieldGet(2)))
    Assert.Equal(8.25, (REAL8)FieldGet(3))
    Assert.False((LOGIC)FieldGet(4))
    Assert.Equal("20260301", DToS((DATE)FieldGet(5)))
    SELECT id FROM sales WHERE id < 0 INTO DBF empty_rows
    Assert.Equal(0, RuntimeState.Tally)
    ReopenOutput(driver, "empty_rows")
    Assert.Equal(0, (INT)RecCount())
    SELECT id FROM sales WHERE id = 1 UNION ALL SELECT id FROM extras INTO TABLE joinedids
    ReopenOutput(driver, "joinedids")
    Assert.Equal(2, (INT)RecCount())
    SELECT COUNT(*) AS hits, CAST(SUM(qty) AS N(16,2) NOT NULL) AS total FROM sales INTO TABLE totals
    ReopenOutput(driver, "totals")
    Assert.Equal(2, (INT)FieldGet(1))
    Assert.Equal(19.5, (REAL8)FieldGet(2))
    IF driver != "DBFVFP"
        Assert.ThrowsAny<Exception>({ =>
            ALTER TABLE totals ADD COLUMN other N(8)
        })
        Assert.ThrowsAny<Exception>({ =>
            DROP TABLE totals
        })
        Assert.True(Used("totals"))
    ENDIF
    RETURN

FUNCTION CheckCursorDriver(driver AS STRING) AS VOID
    LOCAL schema := {{"id", "I", 4, 0}} AS ARRAY
    CREATE CURSOR firstcur FROM ARRAY schema
    Assert.Equal((INT)ALen(schema), (INT)FCount())
    Assert.Equal("DBFVFP", RuntimeState.Workareas:CurrentWorkarea:Driver)
    CREATE CURSOR secondcur (id I, qty N(8) NULL)
    Assert.Equal("DBFVFP", RuntimeState.Workareas:CurrentWorkarea:Driver)
    INSERT INTO secondcur VALUES (1, NIL)
    SELECT * FROM secondcur INTO CURSOR fixedcur
    Assert.Equal("DBFVFP", RuntimeState.Workareas:CurrentWorkarea:Driver)
    Assert.True((LOGIC)DbInfo(DBI_ISREADONLY))
    VAR cursorPath := (STRING)DbInfo(DBI_FULLPATH)
    DbCloseArea()
    Assert.False(File.Exists(cursorPath))
    SELECT * FROM secondcur INTO CURSOR QUERYRESULT READWRITE
    Assert.Equal("DBFVFP", RuntimeState.Workareas:CurrentWorkarea:Driver)
    Assert.False((LOGIC)DbInfo(DBI_ISREADONLY))
    FieldPut(1, 42)
    SELECT id, qty FROM secondcur
    Assert.Equal("QUERY", Alias():ToUpperInvariant())
    Assert.Equal("DBFVFP", RuntimeState.Workareas:CurrentWorkarea:Driver)
    Assert.True((LOGIC)DbInfo(DBI_ISREADONLY))
    Assert.Equal(1, (INT)FieldGet(1))
    cursorPath := (STRING)DbInfo(DBI_FULLPATH)
    LOCAL result := {} AS ARRAY
    SELECT id FROM secondcur INTO ARRAY result
    Assert.Equal(1, (INT)result[1])
    Assert.Equal("QUERY", Alias():ToUpperInvariant())
    INSERT INTO firstcur SELECT id FROM secondcur
    SELECT Query
    Assert.Equal(cursorPath, (STRING)DbInfo(DBI_FULLPATH))
    DbCloseArea()
    Assert.False(File.Exists(cursorPath))
    SELECT QueryResult
    Assert.Equal(42, (INT)FieldGet(1))
    IF driver == "DBFBLOB"
        Assert.ThrowsAny<Exception>({ =>
            CREATE TABLE invalid (id N(8))
        })
        Assert.ThrowsAny<Exception>({ =>
            SELECT 1 AS id FROM secondcur INTO TABLE invalid
        })
        Assert.False(Used("invalid"))
        Assert.Empty(Directory.GetFiles(SetDefault()))
    ENDIF
    RETURN

FUNCTION CheckInvalidTableSchema(layout AS ARRAY, message AS STRING) AS VOID
    TRY
        CREATE TABLE invalid FROM ARRAY layout
        Assert.Fail("Unexpectedly accepted a classic table schema")
    CATCH failure AS Error
        Assert.Contains(message, failure:Message)
    END TRY
    RETURN

FUNCTION CheckClassicRestrictions(driver AS STRING) AS VOID
    CREATE CURSOR inputs (id N(8), qty N(10,2) NULL, more I)
    INSERT INTO inputs VALUES (1, 2.5, 1)
    VAR original := RuntimeState.Workareas:CurrentWorkarea
    RuntimeState.Tally := 23
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE invalid (id I)
    })
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE invalid (id N(8) UNIQUE)
    })
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE invalid CODEPAGE = 850 (id N(8))
    })
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE invalid (id N(8) NULL)
    })
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE invalid (label C(8) NOCPTRANS)
    })
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE invalid (long_field_name C(8))
    })
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE invalid (id N(8), id C(2))
    })
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE invalid (too_wide C(255))
    })
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE invalid (qty N(3,2))
    })
    CheckInvalidTableSchema({{"qty", "N", 8, 2, "qty", 2}}, "flags")
    CheckInvalidTableSchema({{"qty", "N:0", 8, 2}}, "flags")
    CheckInvalidTableSchema({{"id", "N", 8, 0, "different"}}, "field name")
    CheckInvalidTableSchema({{"long_field_name", "N", 8, 0}}, "field name")
    IF driver == "DBF"
        Assert.ThrowsAny<Exception>({ =>
            CREATE TABLE invalid (note M)
        })
    ENDIF
    Assert.ThrowsAny<Exception>({ =>
        SELECT more FROM inputs INTO TABLE invalid
    })
    Assert.ThrowsAny<Exception>({ =>
        SELECT id FROM inputs INTO TABLE inputs
    })
    Assert.ThrowsAny<Exception>({ =>
        SELECT qty FROM inputs WHERE id = 0 INTO DBF invalid
    })
    Assert.ThrowsAny<Exception>({ =>
        SELECT SUM(id) AS total FROM inputs INTO TABLE invalid
    })
    Assert.ThrowsAny<Exception>({ =>
        SELECT id AS long_field_name FROM inputs INTO TABLE invalid
    })
    Assert.ThrowsAny<Exception>({ =>
        SELECT b.id FROM inputs a LEFT JOIN inputs b ON a.id = b.id INTO TABLE invalid
    })
    VAR durable := DbTransactionManager.TransactionDurability
    TRY
        DbTransactionManager.TransactionDurability := TRUE
        Assert.ThrowsAny<Exception>({ =>
            CREATE TABLE invalid (id N(8))
        })
        Assert.ThrowsAny<Exception>({ =>
            SELECT id FROM inputs INTO TABLE invalid
        })
    FINALLY
        DbTransactionManager.TransactionDurability := durable
    END TRY
    Assert.False(Used("invalid"))
    Assert.Equal(23, RuntimeState.Tally)
    Assert.Same(original, RuntimeState.Workareas:CurrentWorkarea)
    Assert.Empty(Directory.GetFiles(SetDefault()))
    SetSafety(FALSE)
    FOREACH VAR ext IN <STRING>{"dbt", "ntx", "cdx", "fpt", "dbf"}
        LOCAL target := "keep_" + ext AS STRING
        VAR companion := System.IO.Path.Combine(SetDefault(), target + "." + ext)
        File.WriteAllText(companion, "keep")
        Assert.ThrowsAny<Exception>({ =>
            __SqlCreateTableCommon("CREATE TABLE " + target + " (id N(8))")
        })
        Assert.ThrowsAny<Exception>({ =>
            __SqlSelectCommon("SELECT id FROM inputs INTO TABLE " + target)
        })
        Assert.Equal("keep", File.ReadAllText(companion))
        Assert.False(Used(target))
    NEXT
    Assert.Equal(5, Directory.GetFiles(SetDefault()):Length)
    VAR blob := System.IO.Path.Combine(SetDefault(), "standalone.dbv")
    Assert.True(DbCreate(blob, {{"id", "N", 8, 0}}, "DBFBLOB", TRUE, "blobfile"))
    DbCloseArea()
    DbSelectArea("inputs")
    VAR contents := Convert.ToBase64String(File.ReadAllBytes(blob))
    IF driver:StartsWith("DBFMEMO")
        RuntimeState.Tally := 23
        Assert.ThrowsAny<Exception>({ =>
            CREATE TABLE standalone (id N(8))
        })
        Assert.ThrowsAny<Exception>({ =>
            SELECT id FROM inputs INTO TABLE standalone
        })
        Assert.False(Used("standalone"))
        Assert.Equal(23, RuntimeState.Tally)
        Assert.Same(original, RuntimeState.Workareas:CurrentWorkarea)
        Assert.Equal(6, Directory.GetFiles(SetDefault()):Length)
    ELSE
        CREATE TABLE standalone (id N(8))
        ReopenOutput(driver, "standalone")
    ENDIF
    Assert.Equal(contents, Convert.ToBase64String(File.ReadAllBytes(blob)))
    RETURN

FUNCTION CheckDbvOutput(driver AS STRING) AS VOID
    VAR nativePath := System.IO.Path.Combine(SetDefault(), "reference.dbf")
    VAR memo := System.IO.Path.ChangeExtension(nativePath, ".dbv")
    VAR sample := "café" + Chr(26) + "after"
    VAR original := RuntimeState.GetValue<STRING>(Set.MemoExt)
    TRY
        RuntimeState.SetValue(Set.MemoExt, ".custom")
        Assert.True(DbCreate(nativePath, {{"id", "N", 8, 0}, {"note", "M", 10, 0}, {"extra", "M", 10, 0}}, driver, TRUE, "reference"))
        DbAppend()
        FieldPut(1, 1)
        FieldPut(2, sample)
        FieldPut(3, Replicate("z", 8192))
        Assert.Equal(".custom", RuntimeState.GetValue<STRING>(Set.MemoExt))
        Assert.Equal(memo:ToUpperInvariant(), ((FileStream)RuntimeState.Workareas:CurrentWorkarea:Info(DBI_MEMOSTREAM, NULL)):Name:ToUpperInvariant())
    FINALLY
        RuntimeState.SetValue(Set.MemoExt, original)
    END TRY
    ReopenOutput(driver, "reference")
    Assert.Equal(10, RuntimeState.Workareas:CurrentWorkarea:GetField(2):Length)
    Assert.Equal(sample, (STRING)FieldGet(2))
    Assert.Equal(Replicate("z", 8192), (STRING)FieldGet(3))
    LOCAL layout := DbStruct() AS ARRAY
    CREATE TABLE replicated FREE FROM ARRAY layout
    Assert.Equal((INT)ALen(layout), (INT)FCount())
    INSERT INTO replicated SELECT * FROM reference
    ReopenOutput(driver, "replicated")
    Assert.Equal(sample, (STRING)FieldGet(2))
    UPDATE replicated SET note="first", extra="" WHERE id=1
    UPDATE replicated SET note=note+" update" WHERE id=1
    ReopenOutput(driver, "replicated")
    Assert.Equal("first update", (STRING)FieldGet(2))
    Assert.Equal("", (STRING)FieldGet(3))
    SELECT * FROM reference INTO DBF copied
    ReopenOutput(driver, "copied")
    Assert.Equal(sample, (STRING)FieldGet(2))
    Assert.Equal(Replicate("z", 8192), (STRING)FieldGet(3))
    SELECT * FROM reference WHERE id<0 INTO TABLE emptycopy
    ReopenOutput(driver, "emptycopy")
    Assert.Equal(0, (INT)RecCount())
    Assert.Equal(10, RuntimeState.Workareas:CurrentWorkarea:GetField(3):Length)
    TRY
        RddSetDefault("DBFFPT")
        SELECT * FROM reference INTO TABLE fptcopy
        ReopenOutput("DBFFPT", "fptcopy")
        Assert.Equal(sample, (STRING)FieldGet(2))
    FINALLY
        RddSetDefault(driver)
    END TRY
    SELECT * FROM fptcopy INTO TABLE dbvcopy
    ReopenOutput(driver, "dbvcopy")
    Assert.Equal(sample, (STRING)FieldGet(2))
    DbCloseAll()
    CheckDbvHeaders(nativePath)

    // Existing applications can already supply their own storage for either driver.
    VAR registration := RegisteredRDD.Find(driver):RddType
    VAR field := TYPEOF(SqlRddDrivers):GetField("factories", BindingFlags.Static | BindingFlags.NonPublic)
    VAR factories := (ConcurrentDictionary<Type, SqlTableFactory>)field:GetValue(NULL)
    SqlRddDrivers.RegisterStorage(registration, { name, aliasName, fields =>
        THROW InvalidOperationException{"Custom DBV storage"}
    })
    TRY
        VAR failure := Assert.ThrowsAny<Exception>({ =>
            CREATE TABLE customout (id N(8))
        })
        Assert.Contains("Custom DBV storage", failure:ToString())
        failure := Assert.ThrowsAny<Exception>({ =>
            SELECT id FROM reference INTO TABLE customout
        })
        Assert.Contains("Custom DBV storage", failure:ToString())
    FINALLY
        factories:TryRemove(registration, OUT VAR _)
    END TRY
    RETURN

FUNCTION CheckDbvHeaders(nativePath AS STRING) AS VOID
    VAR header := File.ReadAllBytes(nativePath)
    FOREACH VAR name IN <STRING>{"replicated", "copied", "emptycopy", "dbvcopy"}
        VAR output := File.ReadAllBytes(System.IO.Path.Combine(SetDefault(), name + ".dbf"))
        Assert.Equal(header[1], output[1])
        Assert.Equal(Convert.ToBase64String(header, 32, 96), Convert.ToBase64String(output, 32, 96))
        Assert.True(File.Exists(System.IO.Path.Combine(SetDefault(), name + ".dbv")))
    NEXT
    RETURN

FUNCTION CheckClassicMemos(driver AS STRING) AS VOID
    VAR ext := IIF(driver == "DBFNTX" .OR. driver == "DBFDBT", ".dbt", IIF(driver:StartsWith("DBFMEMO"), ".dbv", ".fpt"))
    VAR memoSetting := RuntimeState.GetValue<STRING>(Set.MemoExt)
    TRY
        RuntimeState.SetValue(Set.MemoExt, ".custom")
        Assert.ThrowsAny<Exception>({ =>
            CREATE TABLE invalid (id N(8), note M)
        })
        Assert.Empty(Directory.GetFiles(SetDefault()))
        RuntimeState.SetValue(Set.MemoExt, ext:Substring(1))
        VAR memoPath := System.IO.Path.Combine(SetDefault(), ".", "memos.dbf")
        __SqlCreateTableCommon("CREATE TABLE '" + memoPath + "' FREE (id N(8), note M)")
    FINALLY
        RuntimeState.SetValue(Set.MemoExt, memoSetting)
    END TRY
    Assert.True(File.Exists(System.IO.Path.Combine(SetDefault(), "memos" + ext)))
    ReopenOutput(driver, "memos")
    Assert.Equal(10, RuntimeState.Workareas:CurrentWorkarea:GetField(2):Length)
    IF driver == "DBFNTX" .OR. driver == "DBFDBT"
        VAR dbt := RuntimeState.Workareas:CurrentWorkarea
        VAR previous := dbt:Info(DBI_MEMOEXT, ".custom")
        TRY
            VAR failure := Assert.ThrowsAny<Exception>({ =>
                CREATE TABLE invalid (note M)
            })
            Assert.Contains("memo extension", failure:Message)
            Assert.Equal(2, Directory.GetFiles(SetDefault()):Length)
            Assert.Same(dbt, RuntimeState.Workareas:CurrentWorkarea)
        FINALLY
            dbt:Info(DBI_MEMOEXT, previous)
        END TRY
    ENDIF
    INSERT INTO memos VALUES (1, "test memo")
    ReopenOutput(driver, "memos")
    Assert.Equal("test memo", (STRING)FieldGet(2))
    CREATE CURSOR notes (id N(8), note M)
    INSERT INTO notes VALUES (1, "copy me")
    INSERT INTO notes VALUES (2, "")
    INSERT INTO notes VALUES (3, Replicate("m", 4096))
    SELECT * FROM notes INTO TABLE copies
    ReopenOutput(driver, "copies")
    Assert.Equal(10, RuntimeState.Workareas:CurrentWorkarea:GetField(2):Length)
    Assert.Equal("copy me", (STRING)FieldGet(2))
    DbSkip()
    Assert.Equal("", (STRING)FieldGet(2))
    DbSkip()
    Assert.Equal(Replicate("m", 4096), (STRING)FieldGet(2))
    IF driver == "DBFNTX" .OR. driver == "DBFDBT"
        Assert.ThrowsAny<Exception>({ =>
            UPDATE copies SET note = "before" + CHR(26) + "after" WHERE id = 1
        })
        Assert.ThrowsAny<Exception>({ =>
            INSERT INTO copies VALUES (4, CHR(26))
        })
        ReopenOutput(driver, "copies")
        Assert.Equal(3, (INT)RecCount())
        Assert.Equal("copy me", (STRING)FieldGet(2))
        INSERT INTO notes VALUES (4, "truncated" + CHR(26))
        Assert.ThrowsAny<Exception>({ =>
            SELECT * FROM notes INTO TABLE invalid
        })
        Assert.False(Used("invalid"))
        Assert.Equal(4, Directory.GetFiles(SetDefault()):Length)
    ENDIF
    RETURN

FUNCTION CheckClassicRecovery(driver AS STRING) AS VOID
    CREATE CURSOR recovery (id N(8), note M)
    INSERT INTO recovery VALUES (1, "original")
    VAR original := RuntimeState.Workareas:CurrentWorkarea
    VAR swap := Type.GetType("XSharp.Data.Sql.SqlTableFileSwap, XSharp.Data", TRUE)
    VAR fault := swap:GetField("Fault", BindingFlags.Static | BindingFlags.NonPublic)
    FOREACH VAR point IN <STRING>{"create.stage", "install.done", "create.open", "copy"}
        LOCAL callback := { op, filename =>
            IF op == point .OR. (point == "copy" .AND. op == "install.done" .AND. ;
                System.IO.Path.GetExtension(filename):Equals(".dbf", StringComparison.OrdinalIgnoreCase))
                THROW IOException{"Failed " + point}
            ENDIF
        } AS Action<STRING, STRING>
        RuntimeState.Tally := 42
        TRY
            fault:SetValue(NULL, callback)
            VAR failure := Assert.ThrowsAny<Exception>({ =>
                IF point != "copy"
                    CREATE TABLE broken (id N(8), note M)
                ELSEIF driver == "DBFCDX" .OR. driver:StartsWith("DBFMEMO")
                    SELECT * FROM recovery INTO TABLE broken
                ELSE
                    SELECT id FROM recovery INTO TABLE broken
                ENDIF
            })
            Assert.Contains("Failed " + point, failure:ToString())
        FINALLY
            fault:SetValue(NULL, NULL)
        END TRY
        Assert.Same(original, RuntimeState.Workareas:CurrentWorkarea)
        Assert.False(Used("broken"))
        Assert.Equal(42, RuntimeState.Tally)
        Assert.Empty(Directory.GetFiles(SetDefault()))
    NEXT
    IF driver:StartsWith("DBFMEMO")
        VAR late := System.IO.Path.Combine(SetDefault(), "broken.dbv")
        LOCAL collision := { op, filename =>
            IF op == "create.stage"
                File.WriteAllText(late, "keep")
            ENDIF
        } AS Action<STRING, STRING>
        TRY
            fault:SetValue(NULL, collision)
            VAR error := Assert.ThrowsAny<Exception>({ =>
                CREATE TABLE broken (id N(8), note M)
            })
            Assert.Contains("companion already exists", error:Message)
        FINALLY
            fault:SetValue(NULL, NULL)
        END TRY
        Assert.Equal("keep", File.ReadAllText(late))
        Assert.Single(Directory.GetFiles(SetDefault()))
        Assert.False(Used("broken"))
        Assert.Same(original, RuntimeState.Workareas:CurrentWorkarea)
        Assert.Equal(42, RuntimeState.Tally)
    ENDIF
    RETURN

END NAMESPACE
