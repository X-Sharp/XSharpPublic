USING System
USING System.IO
USING Xunit
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.RDD.Enums
USING XSharp.TestSupport

FUNCTION WithRddDirectory(work AS Action<STRING>) AS VOID
    VAR dir := Directory.CreateDirectory(Path.Combine(Path.GetTempPath(), Guid.NewGuid():ToString("N")))
    // Direct driver calls bypass the work-area API that clears the last error.
    VAR previousError := XSharp.RuntimeState.LastRddError
    TRY
        XSharp.RuntimeState.LastRddError := NULL
        work(dir:FullName)
    FINALLY
        XSharp.RuntimeState.LastRddError := previousError
        dir:Delete(TRUE)
    END TRY
    RETURN

BEGIN NAMESPACE XSharp.RDD.Tests
    [Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS StorageTests
        PRIVATE STATIC METHOD NewTable(driver AS STRING) AS DBF
            SWITCH driver
            CASE "DBF"
                RETURN DBF{}
            CASE "DBFDBT"
                RETURN DBFDBT{}
            CASE "DBFNTX"
                RETURN DBFNTX{}
            CASE "DBFFPT"
                RETURN DBFFPT{}
            CASE "DBFMEMO"
                RETURN DBFMEMO{}
            CASE "DBFCDX"
                RETURN DBFCDX{}
            CASE "DBFVFP"
                RETURN DBFVFP{}
            END SWITCH
            THROW ArgumentException{driver}

        PRIVATE STATIC METHOD AssertFailedFlush(table AS DBF, commitAll := FALSE AS LOGIC) AS VOID
            USING VAR fault := DbfWriteFault{table}
            Assert.False(IIF(commitAll, CoreDb.CommitAll(), table:Flush()))
            AssertWriteFailure(table, fault)
            RETURN

        PRIVATE STATIC METHOD AssertWriteFailure(table AS DBF, fault AS DbfWriteFault) AS VOID
            VAR failure := Assert.IsType<RddError>(RuntimeState.LastRddError)
            Assert.Equal((DWORD)Gencode.EG_WRITE, failure:GenCode)
            Assert.Equal((DWORD)Subcodes.ERDD_WRITE, failure:SubCode)
            Assert.Equal(table:Driver, failure:SubSystem)
            Assert.Equal(table:FileName, failure:FileName)
            Assert.Same(fault:Failure, failure:InnerException)
            Assert.True(table:IsHot)
            RuntimeState.LastRddError := NULL
            RETURN

        PRIVATE STATIC METHOD AssertFailedMove(table AS DBF, move AS Func<LOGIC>) AS VOID
            VAR record := table:RecNo
            VAR found := table:Found
            USING VAR fault := DbfWriteFault{table}
            Assert.False(move())
            AssertWriteFailure(table, fault)
            Assert.Equal(record, table:RecNo)
            Assert.Equal(found, table:Found)
            Assert.False(table:BoF)
            Assert.False(table:EoF)
            Assert.Equal("Paris", ((STRING)table:GetValue(1)):Trim())
            RETURN

        PRIVATE STATIC METHOD CheckFailedMoves(table AS DBF, indexed AS LOGIC) AS VOID
            AssertFailedMove(table, { => table:GoTo(2) })
            AssertFailedMove(table, { => table:GoTop() })
            AssertFailedMove(table, { => table:GoBottom() })
            AssertFailedMove(table, { => table:Skip(1) })
            AssertFailedMove(table, { => table:Skip(-1) })
            AssertFailedMove(table, { => table:Skip(0) })
            AssertFailedMove(table, { => table:Append(TRUE) })
            IF indexed
                AssertFailedMove(table, { => table:Seek(DbSeekInfo{}{Value := "Rome"}) })
            ENDIF
            Assert.True(table:GoTop())
            Assert.False(table:IsHot)
            Assert.Equal("Paris", ((STRING)table:GetValue(1)):Trim())
            RETURN

        [Theory, InlineData("DBFCDX"), InlineData("DBFVFP"), InlineData("DBFNTX")];
        PUBLIC METHOD FailedIndexedNavigation(driver AS STRING) AS VOID
            WithRddDirectory({dir =>
                VAR session := DataSession{"indexed navigation"}
                VAR previous := RuntimeState.SetDataSession(session)
                VAR compiler := SetMacroCompiler(TYPEOF(XSharp.Runtime.MacroCompiler))
                TRY
                    VAR name := Path.Combine(dir, "places.dbf")
                    VAR fields := <RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}}
                    VAR driverType := IIF(driver == "DBFNTX", TYPEOF(DBFNTX), IIF(driver == "DBFCDX", TYPEOF(DBFCDX), TYPEOF(DBFVFP)))
                    Assert.True(CoreDb.Create(name, fields, driverType, TRUE, "places", "", TRUE, FALSE, 1252))
                    VAR table := (DBF)session:CurrentWorkarea
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, "Rome"))
                    Assert.True(table:OrderCreate(DbOrderCreateInfo{}{BagName := Path.Combine(dir, "places"), ;
                        Order := "bycity", Expression := "CITY"}))
                    Assert.True(table:GoTop())
                    Assert.True(table:PutValue(1, "Paris"))
                    CheckFailedMoves(table, TRUE)
                    AssertCdxSeek(table, "Paris", 1)
                    AssertCdxSeek(table, "Rome", 0)
                    Assert.Equal(1u, table:RecCount)
                FINALLY
                    DataSession.Close(session)
                    SetMacroCompiler(compiler)
                    RuntimeState.SetDataSession(previous)
                END TRY
            })
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD CheckedFoxSaveRecovery(shared AS LOGIC, retry AS LOGIC) AS VOID
            WithRddDirectory({dir =>
                VAR session := DataSession{"checked FoxPro save"}
                VAR previous := RuntimeState.SetDataSession(session)
                VAR compiler := SetMacroCompiler(TYPEOF(XSharp.Runtime.MacroCompiler))
                VAR name := Path.Combine(dir, "places.dbf")
                LOCAL table := NULL AS DBFVFP
                TRY
                    Assert.True(CoreDb.Create(name, <RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}}, ;
                        TYPEOF(DBFVFP), TRUE, "places", "", TRUE, FALSE, 1252))
                    table := (DBFVFP)session:CurrentWorkarea
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, "Rome"))
                    Assert.True(table:OrderCreate(DbOrderCreateInfo{}{BagName := Path.Combine(dir, "places"), ;
                        Order := "bycity", Expression := "CITY"}))
                    Assert.True(table:Close())
                    Assert.True(table:Open(DbOpenInfo{name, "places", 1, shared, FALSE}))
                    IF shared
                        VAR info := DbLockInfo{}{RecId := 1u, @@Method := DbLockInfo.LockMethod.Multiple}
                        Assert.True(table:Lock(REF info))
                    ENDIF
                    BEGIN USING VAR fault := DbfWriteFault{table, 20}
                        Assert.False(table:EditRecord({ => table:PutValue(1, "Paris") }))
                        Assert.Equal(1, fault:Attempts)
                        Assert.False(table:IsHot)
                    END USING
                    IF retry
                        Assert.True(table:EditRecord({ => table:PutValue(1, "Paris") }))
                    ENDIF
                    Assert.True(table:Close())
                    Assert.True(table:Open(DbOpenInfo{name, "places", 1, FALSE, TRUE}))
                    AssertCdxSeek(table, IIF(retry, "Paris", "Rome"), 1)
                    AssertCdxSeek(table, IIF(retry, "Rome", "Paris"), 0)
                    Assert.True(table:GoTop())
                    Assert.True(table:Skip(1))
                    Assert.True(table:Eof)
                FINALLY
                    IF table != NULL .AND. !table:Closed
                        table:Refresh()
                        table:Close()
                    ENDIF
                    DataSession.Close(session)
                    SetMacroCompiler(compiler)
                    RuntimeState.SetDataSession(previous)
                END TRY
            })

        PRIVATE STATIC METHOD CheckFailedNtxQueries(table AS DBF, bag AS STRING) AS VOID
            VAR record := table:RecNo
            VAR found := table:Found
            VAR deleted := RuntimeState.Deleted
            TRY
                FOR VAR mode := 0 TO 3
                    SWITCH mode
                    CASE 1
                        RuntimeState.Deleted := TRUE
                    CASE 2
                        RuntimeState.Deleted := FALSE
                        Assert.True(table:SetFilter(DbFilterInfo{}{FilterText := "City != 'AA'"}))
                    CASE 3
                        Assert.True(table:ClearFilter())
                        table:OrderInfo(DBOI_SCOPETOP, DbOrderInfo{}{Result := "BB"})
                    END SWITCH
                    FOREACH VAR operation IN <DWORD>{DBOI_KEYCOUNT, DBOI_POSITION}
                        VAR request := DbOrderInfo{}
                        IF mode == 1
                            request:Order := 2
                        ENDIF
                        USING VAR fault := DbfWriteFault{table, IIF(mode == 0, 1, 3)}
                        table:OrderInfo(operation, request)
                        AssertWriteFailure(table, fault)
                        Assert.Equal(record, table:RecNo)
                        Assert.Equal(found, table:Found)
                        Assert.Equal("ZZ", ((STRING)table:GetValue(1)):Trim())
                    NEXT
                NEXT
                USING VAR failure := DbfWriteFault{table}
                Assert.False(table:OrderListAdd(DbOrderInfo{}{BagName := bag}))
                AssertWriteFailure(table, failure)
                Assert.Equal(1, Convert.ToInt32(table:OrderInfo(DBOI_NUMBER, DbOrderInfo{})))
            FINALLY
                RuntimeState.Deleted := deleted
                table:ClearFilter()
                table:OrderInfo(DBOI_SCOPETOPCLEAR, DbOrderInfo{})
            END TRY
            RETURN

        [Theory, InlineData("DBFNTX", FALSE), InlineData("DBFNTX", TRUE), ;
            InlineData("DBFCDX", FALSE), InlineData("DBFCDX", TRUE)];
        PUBLIC METHOD IndexedSaveRecovery(driver AS STRING, shared AS LOGIC) AS VOID
            WithRddDirectory({dir =>
                VAR session := DataSession{"indexed recovery"}
                VAR previous := RuntimeState.SetDataSession(session)
                VAR compiler := SetMacroCompiler(TYPEOF(XSharp.Runtime.MacroCompiler))
                TRY
                    VAR name := Path.Combine(dir, "places.dbf")
                    VAR bag := Path.Combine(dir, "city" + IIF(driver == "DBFNTX", ".ntx", ".cdx"))
                    VAR second := IIF(driver == "DBFNTX", Path.Combine(dir, "live.ntx"), bag)
                    VAR fields := <RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}}
                    VAR driverType := IIF(driver == "DBFNTX", TYPEOF(DBFNTX), TYPEOF(DBFCDX))
                    Assert.True(CoreDb.Create(name, fields, driverType, TRUE, "places", "", TRUE, FALSE, 1252))
                    VAR table := (DBF)session:CurrentWorkarea
                    FOREACH VAR city IN <STRING>{"AA", "BB", "CC", "DD"}
                        Assert.True(table:Append(TRUE))
                        Assert.True(table:PutValue(1, city))
                    NEXT
                    Assert.True(table:OrderCreate(DbOrderCreateInfo{}{BagName := bag, Order := "bycity", Expression := "CITY"}))
                    Assert.True(table:OrderCondition(DbOrderCondInfo{}{ForExpression := "!DELETED()"}))
                    Assert.True(table:OrderCreate(DbOrderCreateInfo{}{BagName := second, Order := "live", Expression := "CITY", Unique := TRUE}))
                    Assert.True(CoreDb.CloseArea())
                    FOREACH VAR operation IN <STRING>{"commit", "skip", "close", "all", "replace", "duplicate", "delete", "append", "retry"}
                        Assert.True(CoreDb.UseArea(TRUE, driverType, name, "places", shared, FALSE))
                        table := (DBF)session:CurrentWorkarea
                        Assert.True(table:OrderListAdd(DbOrderInfo{}{BagName := bag}))
                        IF second != bag
                            Assert.True(table:OrderListAdd(DbOrderInfo{}{BagName := second}))
                        ENDIF
                        FOR VAR pos := 2 DOWNTO 1
                            Assert.True(table:OrderListFocus(DbOrderInfo{}{Order := pos}))
                            Assert.True(table:Seek(DbSeekInfo{}{Value := "BB"}))
                            Assert.True(table:Found .AND. table:RecNo == 2, operation + " order " + pos:ToString())
                            AssertCdxSeek(table, "ZZ", 0)
                            AssertCdxSeek(table, "AA", 1)
                        NEXT
                        Assert.True(table:GoTo(2))
                        IF shared
                            VAR recordLock := DbLockInfo{}
                            recordLock:@@Method := DbLockInfo.LockMethod.Exclusive
                            Assert.True(table:Lock(REF recordLock))
                        ENDIF
                        IF operation == "append"
                            Assert.True(table:Append(TRUE))
                        ENDIF
                        IF operation == "delete"
                            Assert.True(table:Delete())
                        ELSE
                            Assert.True(table:PutValue(1, IIF(operation == "duplicate", "AA", "ZZ")))
                        ENDIF
                        IF driver == "DBFNTX" .AND. (operation == "commit" .OR. operation == "append" .OR. operation == "retry")
                            CheckFailedNtxQueries(table, second)
                        ENDIF
                        BEGIN USING VAR fault := DbfWriteFault{table, IIF(operation == "retry", 1, 10)}
                            DO CASE
                            CASE operation == "retry"
                                Assert.True(CoreDb.CloseArea())
                                LOOP
                            CASE operation == "commit"
                                Assert.False(CoreDb.CommitAll())
                            CASE operation == "duplicate" .OR. operation == "delete" .OR. operation == "append"
                                Assert.False(table:Flush())
                            CASE operation == "skip"
                                Assert.False(table:Skip(1))
                            CASE operation == "close"
                                Assert.False(CoreDb.CloseArea())
                            CASE operation == "replace"
                                VAR replacement := Path.Combine(dir, "replacement.dbf")
                                Assert.False(CoreDb.Create(replacement, fields, driverType, FALSE, "other", "", TRUE, FALSE, 1252))
                                Assert.False(File.Exists(replacement))
                            OTHERWISE
                                Assert.False(session:CloseAll())
                            ENDCASE
                            Assert.Same(table, session:CurrentWorkarea)
                            AssertWriteFailure(table, fault)
                        END USING
                        IF operation == "append"
                            Assert.True(table:Refresh())
                        ELSE
                            table:Info(DbInfo.DBI_ROLLBACK, NULL)
                        ENDIF
                        Assert.True(CoreDb.CloseArea())
                    NEXT
                    Assert.True(CoreDb.UseArea(TRUE, driverType, name, "places", FALSE, TRUE))
                    table := (DBF)session:CurrentWorkarea
                    Assert.True(table:OrderListAdd(DbOrderInfo{}{BagName := bag}))
                    AssertCdxSeek(table, "BB", 0)
                    AssertCdxSeek(table, "ZZ", 2)
                    Assert.Equal("ZZ", ((STRING)table:GetValue(1)):Trim())
                    Assert.True(table:GoTop())
                    // Shared append publishes a blank record under the header lock before editing.
                    VAR expected := IIF(shared, <STRING>{"", "AA", "CC", "DD", "ZZ"}, <STRING>{"AA", "CC", "DD", "ZZ"})
                    Assert.Equal((DWORD)expected:Length, table:RecCount)
                    FOREACH VAR city IN expected
                        Assert.Equal(city, ((STRING)table:GetValue(1)):Trim())
                        Assert.True(table:Skip(1))
                    NEXT
                    Assert.True(table:Eof)
                    Array.Reverse(expected)
                    FOREACH VAR city IN expected
                        Assert.True(table:Skip(-1))
                        Assert.Equal(city, ((STRING)table:GetValue(1)):Trim())
                    NEXT
                FINALLY
                    DataSession.Close(session)
                    SetMacroCompiler(compiler)
                    RuntimeState.SetDataSession(previous)
                END TRY
            })
            RETURN

        [Theory, InlineData("DBFNTX", FALSE), InlineData("DBFNTX", TRUE), ;
            InlineData("DBFCDX", FALSE), InlineData("DBFCDX", TRUE)];
        PUBLIC METHOD RejectedSeekKeepsEdit(driver AS STRING, openOrder AS LOGIC) AS VOID
            WithRddDirectory({dir =>
                VAR session := DataSession{"rejected seek"}
                VAR previous := RuntimeState.SetDataSession(session)
                VAR compiler := SetMacroCompiler(TYPEOF(XSharp.Runtime.MacroCompiler))
                TRY
                    VAR name := Path.Combine(dir, "places.dbf")
                    VAR fields := <RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}, RddFieldInfo{"Note", "C", 12, 0}}
                    VAR driverType := IIF(driver == "DBFNTX", TYPEOF(DBFNTX), TYPEOF(DBFCDX))
                    Assert.True(CoreDb.Create(name, fields, driverType, TRUE, "places", "", TRUE, FALSE, 1252))
                    VAR table := (DBF)session:CurrentWorkarea
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, "Rome"))
                    Assert.True(table:Flush())
                    IF openOrder
                        Assert.True(table:OrderCreate(DbOrderCreateInfo{}{BagName := Path.Combine(dir, "places"), ;
                            Order := "bycity", Expression := "CITY"}))
                        Assert.True(table:OrderListFocus(DbOrderInfo{}{Order := 0}))
                    ENDIF
                    Assert.True(table:GoTop())
                    FOR VAR column := 1 TO 2
                        Assert.True(table:PutValue(column, "Paris"))
                        VAR found := table:Found
                        Assert.False(CoreDb.Seek("Paris", FALSE, FALSE))
                        Assert.Equal((DWORD)Gencode.EG_NOORDER, Assert.IsType<RddError>(RuntimeState.LastRddError):GenCode)
                        RuntimeState.LastRddError := NULL
                        Assert.True(table:IsHot)
                        Assert.Equal(1u, table:RecNo)
                        Assert.Equal(found, table:Found)
                        Assert.False(table:BoF .OR. table:EoF)
                        Assert.Equal("Paris", ((STRING)table:GetValue(column)):Trim())
                        table:Info(DbInfo.DBI_ROLLBACK, NULL)
                        Assert.Equal("Rome", ((STRING)table:GetValue(1)):Trim())
                        Assert.Equal("", ((STRING)table:GetValue(2)):Trim())
                    NEXT
                    IF openOrder
                        Assert.True(table:OrderListFocus(DbOrderInfo{}{Order := 1}))
                        Assert.True(table:PutValue(1, "Paris"))
                        AssertCdxSeek(table, "Rome", 0)
                        Assert.False(table:IsHot)
                        AssertCdxSeek(table, "Paris", 1)
                    ENDIF
                    Assert.True(CoreDb.CloseArea())
                    Assert.True(CoreDb.UseArea(TRUE, driverType, name, "places", FALSE, TRUE))
                    table := (DBF)session:CurrentWorkarea
                    Assert.True(table:GoTop())
                    Assert.Equal(IIF(openOrder, "Paris", "Rome"), ((STRING)table:GetValue(1)):Trim())
                    Assert.Equal("", ((STRING)table:GetValue(2)):Trim())
                FINALLY
                    DataSession.Close(session)
                    SetMacroCompiler(compiler)
                    RuntimeState.SetDataSession(previous)
                END TRY
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD InputBufferWrite(writable AS LOGIC) AS VOID
            USING VAR stream := MemoryStream{<BYTE>{1, 2, 3}, writable}
            VAR buffer := InputBuffer{stream, 0, 1, FALSE}
            VAR bytes := BYTE[]{3}
            Assert.True(buffer:Read(0, bytes, 3))
            Assert.Equal(writable, buffer:Write(1, <BYTE>{4}, 1))
            Assert.True(buffer:Read(0, bytes, 3))
            Assert.Equal(IIF(writable, 4, 2), (INT)bytes[2])
            Assert.Equal(stream:ToArray(), bytes)
            RETURN

        [Theory, InlineData("DBF"), InlineData("DBFDBT"), InlineData("DBFNTX"), InlineData("DBFFPT"), InlineData("DBFCDX"), InlineData("DBFVFP")];
        PUBLIC METHOD FailedRecordFlush(driver AS STRING) AS VOID
            WithRddDirectory({dir =>
                VAR name := Path.Combine(dir, "records.dbf")
                VAR table := NewTable(driver)
                VAR city := RddFieldInfo{"City", "C", 12, 0}
                VAR fields := IIF(driver == "DBF", <RddFieldInfo>{city}, ;
                    <RddFieldInfo>{city, RddFieldInfo{"Notes", "M", IIF(driver == "DBFVFP", 4, 10), 0}})
                TRY
                    table:SetFieldExtent(fields:Length)
                    table:CreateFields(fields)
                    Assert.True(table:Create(DbOpenInfo{name, "records", 1, FALSE, FALSE}))
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, "Rome"))
                    Assert.True(table:Flush())
                    Assert.True(table:PutValue(1, "Paris"))
                    AssertFailedFlush(table)
                    CheckFailedMoves(table, FALSE)
                    Assert.True(table:Flush())
                    Assert.False(table:IsHot)
                    Assert.True(table:Refresh())
                    Assert.Equal("Paris", ((STRING)table:GetValue(1)):Trim())
                FINALLY
                    table:Close()
                END TRY
            })
            RETURN

        PRIVATE CLASS FlushTable INHERIT DBF
            INTERNAL Fault AS STRING
            INTERNAL Locked AS LOGIC

            INTERNAL METHOD DirtyHeader() AS VOID
                SELF:Header:Day := 0
                SELF:_wasChanged := TRUE
                RETURN

            PROTECTED OVERRIDE METHOD _putEndOfFileMarker() AS LOGIC
                RETURN SELF:Fault != "end" .AND. SUPER:_putEndOfFileMarker()

            PUBLIC OVERRIDE METHOD HeaderLock(mode AS DbLockMode) AS LOGIC
                IF mode == DbLockMode.Lock .AND. SELF:Fault == "lock"
                    RETURN FALSE
                ENDIF
                // The read-only memory stream used to fail header writes has no OS locks.
                VAR ok := SELF:Fault == "header" .OR. SUPER:HeaderLock(mode)
                IF ok
                    SELF:Locked := mode == DbLockMode.Lock
                ENDIF
                RETURN ok

            INTERNAL METHOD FailHeaderWrite() AS VOID
                VAR stream := SELF:_oStream
                VAR backing := TYPEOF(XSharp.IO.DbStream):GetField("_stream", ;
                    System.Reflection.BindingFlags.Instance | System.Reflection.BindingFlags.NonPublic)
                VAR saved := backing:GetValue(stream)
                USING VAR readOnlyStream := MemoryStream{BYTE[]{(INT)stream:Length}, FALSE}
                TRY
                    SELF:Fault := "header"
                    backing:SetValue(stream, readOnlyStream)
                    Assert.False(SELF:Flush())
                FINALLY
                    backing:SetValue(stream, saved)
                END TRY
                RETURN
        END CLASS

        [Theory, InlineData("end"), InlineData("lock"), InlineData("header"), InlineData("close")];
        PUBLIC METHOD FailedTableFlush(fault AS STRING) AS VOID
            WithRddDirectory({dir =>
                VAR name := Path.Combine(dir, "places.dbf")
                VAR table := FlushTable{}
                TRY
                    table:SetFieldExtent(1)
                    table:CreateFields(<RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}})
                    Assert.True(table:Create(DbOpenInfo{name, "places", 1, FALSE, FALSE}))
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, "Rome"))
                    Assert.True(table:Flush())
                    IF fault == "header" .OR. fault == "lock"
                        Assert.True(table:Close())
                        table := FlushTable{}
                        Assert.True(table:Open(DbOpenInfo{name, "places", 1, TRUE, FALSE}))
                        table:DirtyHeader()
                    ENDIF
                    IF fault == "close"
                        table:Fault := "end"
                        Assert.False(table:Close())
                        Assert.True(table:Closed)
                    ELSEIF fault == "header"
                        table:FailHeaderWrite()
                    ELSE
                        table:Fault := fault
                        Assert.False(table:Flush())
                    ENDIF
                    VAR failure := Assert.IsType<RddError>(RuntimeState.LastRddError)
                    Assert.Equal((DWORD)IIF(fault == "lock", Gencode.EG_LOCK_ERROR, Gencode.EG_WRITE), failure:GenCode)
                    Assert.False(table:Locked)
                    RuntimeState.LastRddError := NULL
                    IF !table:Closed
                        table:Fault := ""
                        Assert.True(table:Flush())
                        Assert.True(table:Close())
                    ENDIF
                    VAR data := File.ReadAllBytes(name)
                    Assert.Equal(1, BitConverter.ToInt32(data, 4))
                    Assert.Equal((BYTE)26, data[data:Length])
                FINALLY
                    IF !table:Closed
                        table:Close()
                    ENDIF
                END TRY
            })
            RETURN

        PRIVATE CLASS FailingMemo INHERIT BaseMemo
            INTERNAL Calls AS INT

            CONSTRUCTOR(area AS Workarea)
                SUPER(area)

            OVERRIDE METHOD Flush() AS LOGIC
                SELF:Calls++
                RETURN FALSE
        END CLASS

        [Fact];
        PUBLIC METHOD CommitAllFlushOrder() AS VOID
            WithCdxTable({table, name, indexName =>
                VAR area := (Workarea)table
                VAR memo := area:Memo
                VAR failing := FailingMemo{area}
                TRY
                    area:Memo := failing
                    AssertFailedFlush(table, TRUE)
                    Assert.Equal(0, failing:Calls)
                    Assert.False(CoreDb.CommitAll())
                    Assert.Equal(1, failing:Calls)
                    Assert.False(table:IsHot)
                FINALLY
                    area:Memo := memo
                END TRY
                Assert.True(CoreDb.CommitAll())
                Assert.False(File.Exists(name))
            }, "temporary", TRUE)
            RETURN

        [Theory, InlineData("DBF"), InlineData("DBFDBT"), InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP")];
        PUBLIC METHOD DbfStreamLifetime(driver AS STRING) AS VOID
            WithRddDirectory({dir =>
                VAR fileName := Path.Combine(dir, "records.dbf")
                FOREACH VAR mode IN <STRING>{"create", "update", "read"}
                    VAR table := NewTable(driver)
                    Assert.False(table:Exclusive)
                    VAR info := DbOpenInfo{fileName, "records", 1, mode == "update", mode == "read"}
                    LOCAL handle AS IntPtr
                    LOCAL backing AS FileStream
                    TRY
                        IF mode == "create"
                            table:SetFieldExtent(1)
                            table:CreateFields(<RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}})
                            Assert.True(table:Create(info))
                            Assert.True(File.Exists(fileName))
                        ELSE
                            Assert.True(table:Open(info))
                        ENDIF
                        Assert.Same(info, table:OpenInfo)
                        Assert.Equal(mode == "update", table:Shared)
                        Assert.Equal(mode != "update", table:Exclusive)
                        Assert.Equal(mode == "read", table:ReadOnly)
                        IF table:Shared .OR. driver == "DBFNTX" .OR. driver == "DBFDBT"
                            Assert.Null(table:Info(DbInfo.DBI_CURSORSTORAGE, NULL))
                        ENDIF
                        Assert.False((LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, NULL))
                        handle := (IntPtr)table:Info(DbInfo.DBI_FILEHANDLE, NULL)
                        backing := (FileStream)table:Info(DbInfo.DBI_FILESTREAM, NULL)
                        Assert.NotNull(backing)
                        Assert.Same(FGetStream(handle), backing)
                        Assert.Equal(fileName, backing:Name)
                        Assert.Equal(mode != "read", backing:CanWrite)
                        IF mode == "create"
                            Assert.True(table:Append(TRUE))
                            Assert.True(table:PutValue(1, "Paris"))
                        ELSE
                            Assert.Equal(1u, table:RecCount)
                            Assert.True(table:GoTop())
                            Assert.Equal(IIF(mode == "read", "Rome", "Paris"), ((STRING)table:GetValue(1)):Trim())
                            IF mode == "update"
                                VAR recordLock := DbLockInfo{}
                                recordLock:@@Method := DbLockInfo.LockMethod.Exclusive
                                Assert.True(table:Lock(REF recordLock))
                                Assert.True(table:PutValue(1, "Rome"))
                                Assert.True(table:UnLock(1))
                            ENDIF
                        ENDIF
                        Assert.True(table:Flush())
                        Assert.Same(backing, FGetStream(handle))
                        IF table IS ISchemaStorage VAR storage
                            Assert.Same(backing, Assert.Single(storage:SchemaStreams()))
                        ENDIF
                    FINALLY
                        table:Close()
                    END TRY
                    Assert.True(table:Closed)
                    Assert.False(table:Exclusive)
                    Assert.False(backing:CanRead)
                    Assert.Null(FGetStream(handle))
                    Assert.Null(table:Info(DbInfo.DBI_FILESTREAM, NULL))
                    Assert.Equal(F_ERROR, (IntPtr)table:Info(DbInfo.DBI_FILEHANDLE, NULL))
                NEXT
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryFlagOnlyAppliesToCreation() AS VOID
            WithRddDirectory({dir =>
                VAR session := DataSession{"temporary creation"}
                VAR previous := RuntimeState.SetDataSession(session)
                TRY
                    VAR fields := <RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}}
                    VAR name := Path.Combine(dir, "cities.dbf")
                    Assert.True(CoreDb.Create(name, fields, TYPEOF(DBFVFP), TRUE, "cities", "", FALSE, FALSE, 1252))
                    Assert.True(File.Exists(name))

                    // Just opening an existing file must ignore the temporary creation request.
                    Assert.True(CoreDb.Create(name, fields, TYPEOF(DBFVFP), TRUE, "cities", "", TRUE, TRUE, -1, TRUE))
                    VAR table := (DBFVFP)session:CurrentWorkarea
                    Assert.False(table:OpenInfo:CreateTemporary)
                    Assert.False((LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, NULL))
                    Assert.True(CoreDb.CloseArea())
                    Assert.True(File.Exists(name))

                    VAR temp := Path.Combine(dir, "temp.dbf")
                    VAR indexName := Path.ChangeExtension(temp, ".cdx")
                    File.WriteAllText(indexName, "unrelated")
                    Assert.True(CoreDb.Create(temp, fields, TYPEOF(DBFVFP), TRUE, "temp", "", FALSE, FALSE, 1252, TRUE))
                    Assert.False(File.Exists(temp))
                    Assert.Equal("unrelated", File.ReadAllText(indexName))

                    // DBFVFPSQL owns its temporary file even through the original overload.
                    Assert.True(CoreDb.Create(temp, fields, TYPEOF(DBFVFPSQL), TRUE, "temp", "", TRUE, FALSE))
                    table := (DBFVFPSQL)session:CurrentWorkarea
                    Assert.True(File.Exists(temp))
                    Assert.False(CoreDb.UseCursorAgain(TRUE, table, "derivedview"))
                    Assert.True(CoreDb.CloseArea())
                    Assert.False(File.Exists(temp))
                    Assert.True((LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, NULL))
                FINALLY
                    DataSession.Close(session)
                    RuntimeState.SetDataSession(previous)
                END TRY
            })
            RETURN

        [Theory, InlineData("delete"), InlineData("retain"), InlineData("restore")];
        PUBLIC METHOD TemporaryCursorLifetime(mode AS STRING) AS VOID
            WithRddDirectory({dir =>
                VAR fileName := Path.Combine(dir, "cursor.dbf")
                VAR memoName := Path.ChangeExtension(fileName, ".fpt")
                VAR info := DbOpenInfo{fileName, "cursor", 1, TRUE, FALSE}
                info:CreateTemporary := TRUE
                VAR table := DBFVFP{}
                LOCAL handle, memoHandle AS IntPtr
                Assert.False(table:Exclusive)
                TRY
                    table:SetFieldExtent(1)
                    table:CreateFields(<RddFieldInfo>{RddFieldInfo{"Notes", "M", 4, 0}})
                    Assert.True(table:Create(info))
                    Assert.True(info:Shared)
                    Assert.True(info:CreateTemporary)
                    Assert.NotSame(info, table:OpenInfo)
                    Assert.Same(table:OpenInfo, table:Info(DbInfo.DBI_OPENINFO, NULL))
                    Assert.True(table:OpenInfo:CreateTemporary)
                    Assert.False(table:OpenInfo:Shared)
                    Assert.False((LOGIC)table:Info(DbInfo.DBI_SHARED, NULL))
                    Assert.True(table:Exclusive)
                    Assert.True((LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, NULL))
                    Assert.False(File.Exists(fileName))
                    Assert.False(File.Exists(memoName))
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, "saved memo"))
                    IF mode == "restore"
                        VAR streams := ((ISchemaStorage)table):SchemaStreams()
                        Assert.Equal(2, streams:Count)
                        Assert.True(File.Exists(memoName))
                        Assert.Same(streams[1], table:Info(DbInfo.DBI_MEMOSTREAM, NULL))
                    ENDIF
                    IF mode != "delete"
                        Assert.True((LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, FALSE))
                        IF mode == "restore"
                            Assert.False((LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, TRUE))
                        ENDIF
                    ENDIF
                    Assert.Equal(mode != "retain", (LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, NULL))
                    Assert.True(table:Exclusive)
                    Assert.False(table:Shared)
                    handle := (IntPtr)table:Info(DbInfo.DBI_FILEHANDLE, NULL)
                    Assert.True(File.Exists(fileName))
                    Assert.Equal(mode != "delete", File.Exists(memoName))
                    memoHandle := (IntPtr)table:Info(DbInfo.DBI_MEMOHANDLE, NULL)
                    Assert.True(File.Exists(memoName))
                    Assert.NotNull(FGetStream(handle))
                    Assert.NotNull(FGetStream(memoHandle))
                FINALLY
                    table:Close()
                END TRY
                Assert.Null(FGetStream(handle))
                Assert.Null(FGetStream(memoHandle))
                Assert.Equal(mode == "retain", File.Exists(fileName))
                Assert.Equal(mode == "retain", File.Exists(memoName))
                IF mode == "retain"
                    // Reuse the driver for another temporary cursor, then open the retained file.
                    VAR nextInfo := DbOpenInfo{Path.Combine(dir, "other.dbf"), "other", 1, FALSE, FALSE}
                    nextInfo:CreateTemporary := TRUE
                    TRY
                        table:SetFieldExtent(1)
                        table:CreateFields(<RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}})
                        Assert.True(table:Create(nextInfo))
                        Assert.Same(nextInfo, table:OpenInfo)
                        Assert.True(table:Exclusive)
                    FINALLY
                        table:Close()
                    END TRY
                    Assert.False(File.Exists(nextInfo:FullName))
                    TRY
                        Assert.True(table:Open(info))
                        Assert.Same(info, table:OpenInfo)
                        Assert.True(table:Shared)
                        Assert.False(table:Exclusive)
                        Assert.False((LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, TRUE))
                        Assert.True((LOGIC)table:Info(DbInfo.DBI_SHARED, NULL))
                        Assert.False(table:Exclusive)
                        Assert.True((LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, FALSE))
                        USING VAR dbfProbe := FileStream{fileName, FileMode.Open, FileAccess.Read, FileShare.ReadWrite}
                        USING VAR memoProbe := FileStream{memoName, FileMode.Open, FileAccess.Read, FileShare.ReadWrite}
                        Assert.Equal("saved memo", (STRING)table:GetValue(1))
                    FINALLY
                        table:Close()
                    END TRY
                    Assert.True(File.Exists(fileName))
                    Assert.True(File.Exists(memoName))
                ENDIF
            })
            RETURN

        PRIVATE STATIC METHOD WithMemoryCursor(work AS Action<DBFVFP, STRING>, width := 12 AS INT, ;
                fields := NULL AS RddFieldInfo[]) AS VOID
            fields ??= <RddFieldInfo>{RddFieldInfo{"Id", "I:+", 4, 0}, RddFieldInfo{"City", "C", width, 0}}
            WithTemporaryCursor(work, fields)
            RETURN

        PRIVATE STATIC METHOD WithTemporaryCursor(work AS Action<DBFVFP, STRING>, fields := NULL AS RddFieldInfo[]) AS VOID
            WithRddDirectory({dir =>
                VAR session := DataSession{"temporary DBFVFP"}
                VAR previous := RuntimeState.SetDataSession(session)
                TRY
                    fields ??= <RddFieldInfo>{RddFieldInfo{"Notes", "M", 4, 0}}
                    VAR name := Path.Combine(dir, "cities.dbf")
                    Assert.True(CoreDb.Create(name, fields, TYPEOF(DBFVFP), TRUE, "cities", "", TRUE, FALSE, 1252, TRUE))
                    VAR table := (DBFVFP)session:CurrentWorkarea
                    Assert.True(table:Exclusive)
                    Assert.True((LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, NULL))
                    Assert.Equal(name, (STRING)table:Info(DbInfo.DBI_FULLPATH, NULL))
                    Assert.Empty(Directory.GetFiles(dir))
                    work(table, name)
                FINALLY
                    DataSession.Close(session)
                    RuntimeState.SetDataSession(previous)
                END TRY
            })
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD CursorReaderLifetime(persistent AS LOGIC, readOnlySource AS LOGIC) AS VOID
            WithMemoryCursor({table, name =>
                VAR areas := RuntimeState.Workareas
                Assert.True(table:Append(TRUE))
                Assert.True(table:Append(TRUE))
                Assert.True(table:Flush())
                table:SetReadOnly(readOnlySource)
                table:OpenInfo:ReadOnly := readOnlySource
                LOCAL handle := IntPtr.Zero AS IntPtr
                IF persistent
                    handle := (IntPtr)table:Info(DbInfo.DBI_FILEHANDLE, NULL)
                ENDIF
                table:GetField(2):Caption := "Location"
                Assert.True(CoreDb.UseCursorAgain(TRUE, table, "firstview"))
                VAR first := (DBFVFP)areas:CurrentWorkarea
                Assert.Equal("Location", first:GetField(2):Caption)
                first:GetField(2):Caption := "Destination"
                Assert.Equal("Location", table:GetField(2):Caption)
                VAR storage := table:Info(DbInfo.DBI_CURSORSTORAGE, NULL)
                Assert.NotNull(storage)
                Assert.Same(storage, first:Info(DbInfo.DBI_CURSORSTORAGE, NULL))
                Assert.Equal(name, first:FullPath)
                first:SetReadOnly(FALSE)
                Assert.True(first:ReadOnly)
                Assert.True(first:Exclusive)
                Assert.Equal(readOnlySource, table:ReadOnly)
                Assert.True(CoreDb.UseCursorAgain(TRUE, first, "nextview"))
                VAR second := (DBFVFP)areas:CurrentWorkarea
                Assert.Same(storage, second:Info(DbInfo.DBI_CURSORSTORAGE, NULL))
                Assert.Equal(2u, table:RecNo)
                Assert.True(first:GoBottom())
                Assert.Equal(2, (INT)first:GetValue(1))
                Assert.Equal(1, (INT)second:GetValue(1))
                Assert.Throws<RddError>({ => second:PutValue(2, "Paris") })
                RuntimeState.LastRddError := NULL
                Assert.True(areas:CloseArea(table))
                Assert.True(first:GoTop())
                Assert.Equal(1, (INT)first:GetValue(1))
                Assert.True(areas:CloseArea(first))
                Assert.Equal(persistent, File.Exists(name))
                Assert.True(second:GoBottom())
                Assert.Equal(2, (INT)second:GetValue(1))
                IF persistent
                    Assert.Same(FGetStream(handle), second:Info(DbInfo.DBI_FILESTREAM, NULL))
                ENDIF
                Assert.True(areas:CloseArea(second))
                Assert.False(File.Exists(name))
                IF persistent
                    Assert.Null(FGetStream(handle))
                ENDIF
            })
            RETURN

        [Fact];
        PUBLIC METHOD CursorReaderPendingChanges() AS VOID
            WithMemoryCursor({table, name =>
                Assert.True(CoreDb.UseCursorAgain(TRUE, table, "viewrows"))
                VAR reader := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
                Assert.True(reader:EoF)
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, 7))
                Assert.True(table:PutValue(2, "Rome"))
                Assert.Equal(2u, reader:RecNo)
                Assert.True(reader:EoF)
                Assert.Equal(1u, reader:RecCount)
                Assert.True(reader:GoTop())
                Assert.Equal(7, (INT)reader:GetValue(1))
                Assert.Equal("Rome", (STRING)reader:GetValue(2))
                Assert.True(CoreDb.UseCursorAgain(TRUE, reader, "anotherreader"))
                VAR another := RuntimeState.Workareas:CurrentWorkarea
                Assert.Equal(1u, another:RecCount)
                Assert.True(another:GoBottom())
                Assert.Equal("Rome", (STRING)another:GetValue(2))
                Assert.True(table:IsHot)
                Assert.True(table:PutValue(1, DBNull.Value))
                Assert.True(table:PutValue(2, "ABCDEFGHIJKL"))
                Assert.Same(DBNull.Value, reader:GetValue(1))
                Assert.Same(DBNull.Value, another:GetValue(1))
                Assert.Equal("ABCDEFGHIJKL", (STRING)reader:GetValue(2))
                Assert.True(table:IsHot)
                Assert.True(table:Delete())
                Assert.True(reader:Deleted)
                Assert.True(table:Recall())
                Assert.False(reader:Deleted)
                Assert.True(table:GoCold())
                Assert.Same(DBNull.Value, reader:GetValue(1))
                Assert.True(table:PutValue(1, 8))
                Assert.True(table:PutValue(2, "Paris"))
                Assert.Equal(8, (INT)reader:GetValue(1))
                Assert.Equal("Paris", (STRING)reader:GetValue(2))
                table:Info(DbInfo.DBI_ROLLBACK, NULL)
                Assert.Same(DBNull.Value, reader:GetValue(1))
                Assert.Equal("ABCDEFGHIJKL", (STRING)reader:GetValue(2))
                Assert.True(table:Append(TRUE))
                Assert.True(reader:GoBottom())
                Assert.Equal(2u, reader:RecNo)
                Assert.True(table:Refresh())
                Assert.Equal(1u, reader:RecCount)
                Assert.True(reader:EoF)
                Assert.False(File.Exists(name))
            }, 12, <RddFieldInfo>{RddFieldInfo{"Id", "I:N", 4, 0}, RddFieldInfo{"City", "V:N", 12, 0}, ;
                RddFieldInfo{"_NullFlags", "0", 1, 0}})
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CursorReaderFilterAndReadAhead(wide AS LOGIC) AS VOID
            // A record larger than 16 KiB bypasses the read-ahead buffer.
            VAR fields := RddFieldInfo[]{IIF(wide, 68, 2)}
            fields[__ARRAYBASE__] := RddFieldInfo{"Id", "I", 4, 0}
            fields[__ARRAYBASE__ + 1] := RddFieldInfo{"City", "C", 12, 0}
            FOR VAR i := 2 TO fields:Length - 1
                fields[__ARRAYBASE__ + i] := RddFieldInfo{"Pad" + i:ToString(), "C", 250, 0}
            NEXT
            WithMemoryCursor({table, name =>
                FOREACH VAR city IN <STRING>{"Rome", "Paris"}
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(2, city))
                NEXT
                Assert.True(CoreDb.UseCursorAgain(TRUE, table, "filtered"))
                VAR reader := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
                VAR previous := SetMacroCompiler(TYPEOF(XSharp.Runtime.MacroCompiler))
                TRY
                    Assert.True(reader:SetFilter(DbFilterInfo{}{FilterText := "City = 'Paris'"}))
                    Assert.True(reader:GoTop())
                    Assert.Equal(2u, reader:RecNo)
                    Assert.True(table:GoTop())
                    Assert.True(table:PutValue(2, "Paris"))
                    Assert.True(reader:GoTop())
                    Assert.Equal(1u, reader:RecNo)
                    Assert.True(table:PutValue(2, "London"))
                    Assert.True(reader:GoTop())
                    Assert.Equal(2u, reader:RecNo)
                    Assert.True(table:PutValue(2, "Paris"))
                    Assert.True(table:GoCold())
                    Assert.True(reader:GoTop())
                    Assert.Equal(1u, reader:RecNo)
                    Assert.True(table:Delete())
                    Assert.True(table:GoCold())
                    Assert.True(reader:Deleted)
                    Assert.True(table:Recall())
                    Assert.True(table:GoCold())
                    Assert.False(reader:Deleted)
                    Assert.False(table:HasActiveFilter)
                FINALLY
                    SetMacroCompiler(previous)
                END TRY
            }, 12, fields)
            RETURN

        [Fact];
        PUBLIC METHOD CursorReaderSurvivesSpill() AS VOID
            WithMemoryCursor({table, name =>
                Assert.True(table:Append(TRUE))
                Assert.True(CoreDb.UseCursorAgain(TRUE, table, "spillreader"))
                VAR reader := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
                Assert.Equal(1, (INT)reader:GetValue(1))
                FOR LOCAL n := 2 AS INT TO 5215
                    Assert.True(table:Append(TRUE))
                NEXT
                Assert.False(File.Exists(name))
                File.WriteAllText(name, "unrelated")
                Assert.Throws<RddError>({ => table:Append(TRUE) })
                RuntimeState.LastRddError := NULL
                Assert.Equal(5215u, reader:RecCount)
                Assert.Equal("unrelated", File.ReadAllText(name))
                File.Delete(name)
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(2, "last"))
                Assert.True(File.Exists(name))
                Assert.Equal(5216u, reader:RecCount)
                Assert.Equal(1u, reader:RecNo)
                Assert.True(reader:GoBottom())
                Assert.Equal("last", ((STRING)reader:GetValue(2)):Trim())
                Assert.True(RuntimeState.Workareas:CloseArea(table))
                Assert.True(reader:GoTop())
                Assert.Equal(1, (INT)reader:GetValue(1))
                Assert.True(reader:GoBottom())
                Assert.Equal(5216, (INT)reader:GetValue(1))
                Assert.True(CoreDb.CloseArea())
                Assert.False(File.Exists(name))
            }, 196)
            RETURN

        PRIVATE STATIC METHOD AssertCursorInUse() AS VOID
            Assert.Equal(1708u, ((Error)RuntimeState.LastRddError):SubCode)
            RuntimeState.LastRddError := NULL
            RETURN

        [Fact];
        PUBLIC METHOD CursorReaderConflicts() AS VOID
            WithMemoryCursor({table, name =>
                VAR areas := RuntimeState.Workareas
                Assert.False(CoreDb.UseCursorAgain(TRUE, table, "CITIES"))
                Assert.False(CoreDb.UseCursorAgain(FALSE, table, "occupied"))
                Assert.False(CoreDb.UseCursorAgain(TRUE, table, ""))
                Assert.Same(table, areas:CurrentWorkarea)
                Assert.True(CoreDb.UseCursorAgain(TRUE, table, "protectedview"))
                VAR reader := (DBFVFP)areas:CurrentWorkarea
                Assert.False(table:Pack())
                AssertCursorInUse()
                Assert.False(table:Zap())
                AssertCursorInUse()
                Assert.False(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                AssertCursorInUse()
                FOREACH VAR area IN <DBFVFP>{table, reader}
                    Assert.True((LOGIC)area:Info(DbInfo.DBI_ISTEMPORARY, FALSE))
                    AssertCursorInUse()
                    Assert.True((LOGIC)area:Info(DbInfo.DBI_ISTEMPORARY, NULL))
                NEXT
                Assert.True(DbTransactionManager.MakeRddTransactable(reader))
                Assert.True(table:IsTransactable)
                Assert.True(reader:IsTransactable)
                Assert.False(File.Exists(name))
                Assert.True(areas:CloseArea(reader))
                Assert.True(table:Zap())
                Assert.Same(table, table:Info(DbInfo.DBI_CURSORSTORAGE, NULL))
                Assert.True(CoreDb.UseCursorAgain(TRUE, table, "transactionview"))
                Assert.True(CoreDb.CloseArea())
                Assert.False(CoreDb.UseCursorAgain(TRUE, reader, "closedview"))
                Assert.Same(table, areas:GetRDD(table:Area))
                Assert.Single(areas:OpenAliases)
            })
            RETURN

        [Theory, InlineData(4, FALSE), InlineData(10, TRUE)];
        PUBLIC METHOD CursorReaderMemoLifetime(width AS INT, readOnlySource AS LOGIC) AS VOID
            WithTemporaryCursor({table, name =>
                VAR areas := RuntimeState.Workareas
                VAR memoName := (STRING)table:Info(DbInfo.DBI_MEMOPATH, NULL)
                FOREACH VAR value IN <STRING>{"café", "second"}
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, value))
                NEXT
                Assert.True(table:Flush())
                table:SetReadOnly(readOnlySource)
                VAR extension := RuntimeState.GetValue<STRING>(Set.MemoExt)
                TRY
                    RuntimeState.SetValue(Set.MemoExt, ".other")
                    Assert.True(CoreDb.UseCursorAgain(TRUE, table, "firstview"))
                FINALLY
                    RuntimeState.SetValue(Set.MemoExt, extension)
                END TRY
                VAR first := (DBFVFP)areas:CurrentWorkarea
                Assert.True(first:ReadOnly)
                Assert.Equal(width, first:GetField(1):Length)
                Assert.Equal(memoName, (STRING)first:Info(DbInfo.DBI_MEMOPATH, NULL))
                Assert.False(File.Exists(memoName))
                VAR request := IIF(readOnlySource, DbInfo.DBI_MEMOHANDLE, DbInfo.DBI_MEMOSTREAM)
                File.WriteAllText(memoName, "occupied")
                Assert.Throws<RddError>({ => first:Info((INT)request, NULL) })
                RuntimeState.LastRddError := NULL
                Assert.Equal("occupied", File.ReadAllText(memoName))
                Assert.Equal("café", (STRING)first:GetValue(1))
                File.Delete(memoName)
                VAR result := first:Info((INT)request, NULL)
                Assert.True(File.Exists(memoName))
                Assert.False(File.Exists(name))
                Assert.Equal(result, table:Info((INT)request, NULL))
                VAR memo := (FileStream)table:Info(DbInfo.DBI_MEMOSTREAM, NULL)
                VAR handle := (IntPtr)table:Info(DbInfo.DBI_MEMOHANDLE, NULL)
                Assert.Same(memo, first:Info(DbInfo.DBI_MEMOSTREAM, NULL))
                Assert.Equal(handle, (IntPtr)first:Info(DbInfo.DBI_MEMOHANDLE, NULL))
                Assert.Equal(memo:Name, (STRING)first:Info(DbInfo.DBI_MEMOPATH, NULL))
                Assert.Equal("café", (STRING)first:GetValue(1))
                Assert.Equal("second", (STRING)table:GetValue(1))
                Assert.True(areas:CloseArea(table))
                Assert.Null(table:Info(DbInfo.DBI_MEMOSTREAM, NULL))
                Assert.False(first:CloseMemFile())
                AssertCursorInUse()
                Assert.True(CoreDb.UseCursorAgain(TRUE, first, "nextview"))
                VAR second := areas:CurrentWorkarea
                Assert.True(first:GoBottom())
                Assert.Equal("second", (STRING)first:GetValue(1))
                Assert.Equal("café", (STRING)second:GetValue(1))
                Assert.True(areas:CloseArea(first))
                Assert.Same(memo, FGetStream(handle))
                Assert.True(second:GoBottom())
                Assert.Equal("second", (STRING)second:GetValue(1))
                Assert.True(areas:CloseArea(second))
                Assert.Null(FGetStream(handle))
                Assert.False(memo:CanRead)
                Assert.False(File.Exists(name))
                Assert.False(File.Exists(memo:Name))
            }, <RddFieldInfo>{RddFieldInfo{"Notes", "M", width, 0}})
            RETURN

        [Theory, InlineData("temporary", FALSE), InlineData("temporary", TRUE), InlineData("transaction", FALSE), ;
            InlineData("DBFCDX", FALSE), InlineData("DBFCDX", TRUE), InlineData("DBFVFP", FALSE), InlineData("DBFVFP", TRUE)];
        PUBLIC METHOD CursorReaderMemoOpenFailure(driver AS STRING, indexed AS LOGIC) AS VOID
            VAR staged := driver == "transaction"
            WithCdxTable({table, name, indexName =>
                IF indexed
                    Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                    CreateIndependentCdx(table, name)
                ENDIF
                Assert.True(table:Flush())
                IF staged
                    Assert.True(DbTransactionManager.MakeRddTransactable(table))
                ENDIF
                USING VAR scope := IIF(staged, DbTransactionManager.BeginScope(), NULL)
                IF staged
                    Assert.True(table:PutValue(2, "Paris"))
                    Assert.True(table:GoCold())
                ENDIF
                // Fail the FPT or second CDX header read after attaching the earlier streams.
                VAR stream := (FileStream)IIF(indexed, table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{}), ;
                    table:Info(DbInfo.DBI_MEMOSTREAM, NULL))
                VAR saved := BYTE[]{(INT)stream:Length}
                Assert.True(stream:SafeReadAt(0, saved, saved:Length))
                stream:SetLength(0)
                Assert.Equal(0L, stream:Length)
                Assert.False(CoreDb.UseCursorAgain(TRUE, table, "failed"))
                RuntimeState.LastRddError := NULL
                Assert.Same(table, RuntimeState.Workareas:CurrentWorkarea)
                Assert.Single(RuntimeState.Workareas:OpenAliases)
                Assert.Same(table, table:Info(DbInfo.DBI_CURSORSTORAGE, NULL))
                Assert.True(stream:SafeWriteAt(0, saved, saved:Length))
                Assert.True(CoreDb.UseCursorAgain(TRUE, table, "retryview"))
                VAR reader := RuntimeState.Workareas:CurrentWorkarea
                IF indexed
                    Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := "byid"}))
                    AssertCdxSeek(reader, 7, 1)
                    Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := "doubleid"}))
                    AssertCdxSeek(reader, 14, 1)
                ENDIF
                IF staged
                    // A failed reader must not count as a parked writer.
                    Assert.True(RuntimeState.Workareas:CloseArea(table))
                    Assert.Equal("Paris", (STRING)reader:GetValue(2))
                    scope:Rollback()
                ENDIF
                Assert.Equal("Rome", (STRING)reader:GetValue(2))
            }, IIF(staged, "temporary", driver), TRUE)
            RETURN

        [Theory, InlineData("G:B"), InlineData("P"), InlineData("M:B")];
        PUBLIC METHOD CursorReaderBinaryMemo(fieldType AS STRING) AS VOID
            WithTemporaryCursor({table, name =>
                // G and P have always accepted raw blocks. M requires explicit raw access.
                table:ReturnRawData := fieldType == "M:B"
                VAR block := <BYTE>{0, 0, 0, 0, 0, 0, 0, 4, 0, 128, 255, 0}
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, block))
                Assert.True(CoreDb.UseCursorAgain(TRUE, table, "binaryview"))
                VAR reader := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
                Assert.Equal<BYTE>(<BYTE>{0, 128, 255, 0}, (BYTE[])reader:GetValue(1))
                reader:ReturnRawData := TRUE
                Assert.Equal<BYTE>(block, (BYTE[])reader:GetValue(1))
                Assert.True(table:PutValue(1, <BYTE>{0, 0, 0, 0, 0, 0, 0, 1, 42}))
                table:ReturnRawData := FALSE
                Assert.Equal<BYTE>(<BYTE>{42}, (BYTE[])table:GetValue(1))
                Assert.Equal(1, reader:GetValueLength(1))
                table:Info(DbInfo.DBI_ROLLBACK, NULL)
                Assert.Equal<BYTE>(block, (BYTE[])reader:GetValue(1))
                Assert.False(File.Exists((STRING)reader:Info(DbInfo.DBI_MEMOPATH, NULL)))
            }, <RddFieldInfo>{RddFieldInfo{"Content", fieldType, 4, 0}})
            RETURN

        [Theory, InlineData(4), InlineData(10)];
        PUBLIC METHOD CursorReaderMemoEdits(width AS INT) AS VOID
            WithTemporaryCursor({table, name =>
                VAR large := String{c'x', 70000}
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, "initial"))
                Assert.True(table:PutValue(2, large))
                Assert.True(CoreDb.UseCursorAgain(TRUE, table, "viewrows"))
                VAR reader := RuntimeState.Workareas:CurrentWorkarea
                VAR original := table:_getMemoBlockNumber(1)
                Assert.True(table:PutValue(1, "short"))
                Assert.NotEqual(original, table:_getMemoBlockNumber(1))
                Assert.Equal("short", (STRING)reader:GetValue(1))
                Assert.True(table:PutValue(1, large))
                Assert.Equal(large, (STRING)reader:GetValue(1))
                Assert.True(table:PutValue(1, DBNull.Value))
                Assert.True(table:PutValue(2, ""))
                Assert.Same(DBNull.Value, reader:GetValue(1))
                Assert.Equal("", (STRING)reader:GetValue(2))
                Assert.True(table:IsHot)
                table:Info(DbInfo.DBI_ROLLBACK, NULL)
                Assert.Equal(original, table:_getMemoBlockNumber(1))
                Assert.Equal("initial", (STRING)reader:GetValue(1))
                Assert.Equal(large, (STRING)reader:GetValue(2))
                Assert.True(table:PutValue(1, DBNull.Value))
                Assert.True(table:PutValue(2, "committed"))
                Assert.True(table:GoCold())
                Assert.Same(DBNull.Value, reader:GetValue(1))
                Assert.Equal("committed", (STRING)reader:GetValue(2))
                Assert.True(table:PutValue(2, DBNull.Value))
                Assert.Equal("", (STRING)reader:GetValue(2))
                Assert.True(table:Refresh())
                Assert.Equal("committed", (STRING)reader:GetValue(2))
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, "cancel"))
                Assert.True(reader:GoBottom())
                Assert.Equal("cancel", (STRING)reader:GetValue(1))
                Assert.True(table:Refresh())
                Assert.True(reader:EoF)
                Assert.Equal(1u, reader:RecCount)
                Assert.True(table:PutValue(2, "edit"))
                Assert.False(DbTransactionManager.MakeRddTransactable(reader))
                AssertCursorInUse()
                Assert.True(RuntimeState.Workareas:CloseArea(reader))
                Assert.True(table:IsHot)
                Assert.False(DbTransactionManager.MakeRddTransactable(table))
                AssertCursorInUse()
                Assert.False(table:Zap())
                AssertCursorInUse()
                Assert.True(table:Refresh())
                Assert.Equal("committed", (STRING)table:GetValue(2))
                Assert.Same(table, table:Info(DbInfo.DBI_CURSORSTORAGE, NULL))
                // Subsequent unshared edits can reuse the original block.
                VAR block := table:_getMemoBlockNumber(2)
                Assert.True(table:PutValue(2, "short"))
                Assert.Equal(block, table:_getMemoBlockNumber(2))
                Assert.False(File.Exists((STRING)table:Info(DbInfo.DBI_MEMOPATH, NULL)))
            }, <RddFieldInfo>{RddFieldInfo{"Notes", "M:N", width, 0}, RddFieldInfo{"Other", "M", width, 0}, ;
                RddFieldInfo{"_NullFlags", "0", 1, 0}})
            RETURN

        [Fact];
        PUBLIC METHOD CursorReaderMemoImport() AS VOID
            WithTemporaryCursor({table, name =>
                VAR input := Path.ChangeExtension(name, ".txt")
                VAR output := Path.ChangeExtension(name, ".out")
                VAR contents := String{c'y', 70000}
                File.WriteAllText(input, contents)
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, "original"))
                Assert.True(CoreDb.UseCursorAgain(TRUE, table, "importview"))
                VAR reader := RuntimeState.Workareas:CurrentWorkarea
                Assert.True(table:PutValueFile(1, input))
                Assert.False(table:PutValueFile(1, output))
                Assert.Equal(contents, (STRING)reader:GetValue(1))
                Assert.True(reader:GetValueFile(1, output))
                Assert.Equal(contents, File.ReadAllText(output))
                Assert.True(table:Refresh())
                Assert.Equal("original", (STRING)reader:GetValue(1))
                VAR previous := SetMacroCompiler(TYPEOF(XSharp.Runtime.MacroCompiler))
                TRY
                    table:GetField(1):RuleExpression := ".F."
                    Assert.False(table:EditRecord({ => table:PutValue(1, "rejected") }))
                    Assert.Equal(1582u, ((Error)RuntimeState.LastRddError):SubCode)
                    Assert.False(table:EditRecord({ => table:PutValueFile(1, input) }))
                    Assert.Equal(1582u, ((Error)RuntimeState.LastRddError):SubCode)
                    RuntimeState.LastRddError := NULL
                    Assert.Equal("original", (STRING)reader:GetValue(1))
                FINALLY
                    table:GetField(1):RuleExpression := ""
                    SetMacroCompiler(previous)
                END TRY
                Assert.True(table:EditRecord({ => table:PutValueFile(1, input) }))
                Assert.Equal(contents, (STRING)reader:GetValue(1))
                File.WriteAllText(input, "saved")
                Assert.True(table:PutValueFile(1, input))
                Assert.True(RuntimeState.Workareas:CloseArea(table))
                Assert.Equal("saved", (STRING)reader:GetValue(1))
                Assert.False(File.Exists((STRING)reader:Info(DbInfo.DBI_MEMOPATH, NULL)))
            })
            RETURN

        [Fact];
        PUBLIC METHOD CursorMemoReplacementsSurviveWriterClose() AS VOID
            WithTemporaryCursor({table, name =>
                Assert.True(table:AppendValues({ => table:PutValue(1, "original") }))
                Assert.True(table:GoCold())
                Assert.True(CoreDb.UseCursorAgain(TRUE, table, "memoview"))
                VAR reader := RuntimeState.Workareas:CurrentWorkarea
                FOREACH VAR text IN <STRING>{"first", "", "last"}
                    Assert.True(table:PutValue(1, text))
                    Assert.Equal(text, (STRING)reader:GetValue(1))
                    Assert.True(table:GoCold())
                    Assert.True(reader:Refresh())
                    Assert.Equal(text, (STRING)reader:GetValue(1))
                NEXT
                Assert.True(RuntimeState.Workareas:CloseArea(table))
                Assert.True(reader:GoTop())
                Assert.Equal("last", (STRING)reader:GetValue(1))
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ReadOnlyMemoAssignments(attached AS LOGIC) AS VOID
            WithTemporaryCursor({table, name =>
                Assert.True(table:AppendValues({ => table:PutValue(1, "original") }))
                Assert.True(table:GoCold())
                IF attached
                    Assert.True(CoreDb.UseCursorAgain(TRUE, table, "protectedview"))
                ELSE
                    table:SetReadOnly(TRUE)
                ENDIF
                VAR target := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
                VAR called := FALSE
                LOCAL assignments := { =>
                    called := TRUE
                    target:PutValue(1, String{c'x', 1024 * 1024})
                } AS Action
                Assert.Throws<RddError>({ => target:EditRecord(assignments) })
                Assert.Throws<RddError>({ => target:AppendValues(assignments) })
                RuntimeState.LastRddError := NULL
                Assert.False(called)
                Assert.False(File.Exists(Path.ChangeExtension(name, ".fpt")))
                Assert.Equal(1u, table:RecCount)
                Assert.Equal("original", (STRING)table:GetValue(1))
                table:SetReadOnly(FALSE)
                Assert.True(table:EditRecord({ => table:PutValue(1, "saved") }))
                Assert.Equal("saved", (STRING)target:GetValue(1))
            })
            RETURN

        [Fact];
        PUBLIC METHOD CursorReaderMemoConflicts() AS VOID
            WithTemporaryCursor({table, name =>
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, "safe"))
                Assert.True(CoreDb.UseCursorAgain(TRUE, table, "protectedview"))
                VAR reader := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
                VAR stream := (FileStream)reader:Info(DbInfo.DBI_MEMOSTREAM, NULL)
                VAR length := stream:Length
                FOREACH VAR area IN <Workarea>{table, reader}
                    Assert.False(area:CloseMemFile())
                    AssertCursorInUse()
                    Assert.False(area:Memo:CreateMemFile(area:OpenInfo))
                    AssertCursorInUse()
                    Assert.False(area:Memo:OpenMemFile(area:OpenInfo))
                    AssertCursorInUse()
                    Assert.False(area:Memo:Zap())
                    AssertCursorInUse()
                NEXT
                FOREACH VAR operation IN <DbInfo>{DbInfo.BLOB_DIRECT_PUT, DbInfo.BLOB_DIRECT_IMPORT, DbInfo.BLOB_ROOT_PUT}
                    Assert.False((LOGIC)table:Info(operation, BlobData{}{Data := "unsafe"}))
                    AssertCursorInUse()
                NEXT
                VAR memo := ((Workarea)table):Memo
                Assert.False(memo:PutValue(1, <BYTE>{0, 0, 0, 0, 0, 0, 0, 0}))
                AssertCursorInUse()
                Assert.False(memo:PutValueFile(1, name))
                AssertCursorInUse()
                Assert.Throws<RddError>({ => reader:PutValue(1, "unsafe") })
                Assert.Throws<RddError>({ => reader:PutValueFile(1, name) })
                Assert.Throws<RddError>({ => reader:EditRecord({ => reader:PutValue(1, "unsafe") }) })
                RuntimeState.LastRddError := NULL
                Assert.Equal(length, stream:Length)
                VAR original := table:GetRec()
                Assert.True(table:PutValue(1, "pending"))
                Assert.False(table:PutRec(original))
                AssertCursorInUse()
                // A failed record write must leave the pending memo available for rollback.
                table:SetReadOnly(TRUE)
                TRY
                    Assert.Throws<RddError>({ => table:GoCold() })
                FINALLY
                    table:SetReadOnly(FALSE)
                    RuntimeState.LastRddError := NULL
                END TRY
                AssertFailedFlush(table)
                Assert.Equal("pending", (STRING)reader:GetValue(1))
                Assert.True(table:Refresh())
                Assert.Equal("safe", (STRING)reader:GetValue(1))
                Assert.Equal("safe", (STRING)table:GetValue(1))
            })
            RETURN

        [Theory, InlineData("DBF", FALSE), InlineData("DBF", TRUE), InlineData("DBFCDX", FALSE), InlineData("DBFVFP", FALSE)];
        PUBLIC METHOD ExclusiveTableReaders(driver AS STRING, failClose AS LOGIC) AS VOID
            WithRddDirectory({dir =>
                VAR session := DataSession{"exclusive table"}
                VAR previous := RuntimeState.SetDataSession(session)
                TRY
                    VAR name := Path.Combine(dir, "cities.dbf")
                    VAR fields := <RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}}
                    Assert.True(CoreDb.Create(name, fields, driver, TRUE, "cities", "", TRUE, FALSE))
                    VAR table := (DBF)session:CurrentWorkarea
                    FOREACH VAR city IN <STRING>{"Rome", "Paris"}
                        Assert.True(table:Append(TRUE))
                        Assert.True(table:PutValue(1, city))
                    NEXT
                    VAR other := DataSession{"other session"}
                    RuntimeState.SetDataSession(other)
                    TRY
                        Assert.False(CoreDb.UseCursorAgain(TRUE, table, "otherreader"))
                        Assert.Empty(other:OpenAliases)
                    FINALLY
                        DataSession.Close(other)
                        RuntimeState.SetDataSession(session)
                    END TRY
                    Assert.True(CoreDb.UseCursorAgain(TRUE, table, "firstview"))
                    VAR reader := (DBF)session:CurrentWorkarea
                    Assert.Equal(table:GetType(), reader:GetType())
                    Assert.Same(table:Info(DbInfo.DBI_FILESTREAM, NULL), reader:Info(DbInfo.DBI_FILESTREAM, NULL))
                    Assert.False((LOGIC)reader:Info(DbInfo.DBI_ISTEMPORARY, NULL))
                    Assert.True(reader:Exclusive)
                    reader:SetReadOnly(FALSE)
                    Assert.True(reader:ReadOnly)
                    Assert.Throws<RddError>({ => reader:PutValue(1, "invalid") })
                    Assert.Throws<RddError>({ => reader:Append(TRUE) })
                    Assert.Throws<RddError>({ => reader:Delete() })
                    RuntimeState.LastRddError := NULL
                    Assert.False(table:Pack())
                    AssertCursorInUse()
                    Assert.False(table:Zap())
                    AssertCursorInUse()
                    Assert.Equal(2u, table:RecNo)
                    Assert.Equal(1u, reader:RecNo)
                    Assert.True(table:GoTop())
                    Assert.True(table:PutValue(1, "Oslo"))
                    Assert.Equal("Oslo", ((STRING)reader:GetValue(1)):Trim())
                    Assert.True(table:Delete())
                    Assert.True(reader:Deleted)
                    Assert.True(table:Recall())
                    Assert.False(reader:Deleted)
                    table:SetReadOnly(failClose)
                    Assert.Equal(!failClose, session:CloseArea(table))
                    IF failClose
                        Assert.NotNull(RuntimeState.LastRddError)
                        RuntimeState.LastRddError := NULL
                    ENDIF
                    Assert.Throws<IOException>({ => File.ReadAllBytes(name) })
                    VAR saved := IIF(failClose, "Rome", "Oslo")
                    Assert.Equal(saved, ((STRING)reader:GetValue(1)):Trim())
                    Assert.True(reader:GoBottom())
                    Assert.Equal("Paris", ((STRING)reader:GetValue(1)):Trim())
                    Assert.True(session:CloseArea(reader))
                    Assert.True(File.Exists(name))
                    Assert.True(CoreDb.UseArea(TRUE, table:GetType(), name, "cities", FALSE, TRUE))
                    VAR reopened := session:CurrentWorkarea
                    Assert.True(CoreDb.UseCursorAgain(TRUE, reopened, "nextview"))
                    Assert.Equal(saved, ((STRING)session:CurrentWorkarea:GetValue(1)):Trim())
                    Assert.True(CoreDb.CloseArea())
                    Assert.Same(reopened, reopened:Info(DbInfo.DBI_CURSORSTORAGE, NULL))
                FINALLY
                    DataSession.Close(session)
                    RuntimeState.SetDataSession(previous)
                END TRY
            })
            RETURN

        [Fact];
        PUBLIC METHOD ExclusiveTableBacklinkConflicts() AS VOID
            WithCdxTable({table, name, indexName =>
                VAR writer := (DBFVFP)table
                VAR catalog := Path.ChangeExtension(name, ".dbc")
                VAR apply := writer:PrepareBacklink(catalog, OUT NULL)
                Assert.True(CoreDb.UseCursorAgain(TRUE, writer, "viewrows"))
                Assert.Throws<RddError>({ => writer:PrepareBacklink(catalog, OUT NULL) })
                AssertCursorInUse()
                Assert.Throws<RddError>({ => writer:WriteBacklink("sales.dbc") })
                AssertCursorInUse()
                Assert.Throws<RddError>({ => apply() })
                AssertCursorInUse()
                Assert.Empty(writer:CatalogName)
                Assert.False(writer:IsTransactable)
                Assert.True(CoreDb.CloseArea())
                apply()
                Assert.Equal(catalog, writer:CatalogName)
                writer:ClearBacklink()
            }, "DBFVFP")
            RETURN

        [Theory, InlineData("DBFCDX"), InlineData("DBFVFP")];
        PUBLIC METHOD ExclusiveTableMemoEdits(driver AS STRING) AS VOID
            WithCdxTable({table, name, indexName =>
                VAR input := Path.ChangeExtension(name, ".txt")
                VAR contents := String{c'y', 70000}
                File.WriteAllText(input, contents)
                Assert.True(CoreDb.UseCursorAgain(TRUE, table, "notesview"))
                VAR reader := RuntimeState.Workareas:CurrentWorkarea
                Assert.Same(table:Info(DbInfo.DBI_MEMOSTREAM, NULL), reader:Info(DbInfo.DBI_MEMOSTREAM, NULL))
                Assert.Throws<RddError>({ => reader:PutValueFile(2, input) })
                RuntimeState.LastRddError := NULL
                VAR original := table:_getMemoBlockNumber(2)
                Assert.True(table:PutValue(2, "Oslo"))
                Assert.NotEqual(original, table:_getMemoBlockNumber(2))
                Assert.Equal("Oslo", (STRING)reader:GetValue(2))
                Assert.True(table:PutValue(2, DBNull.Value))
                Assert.Equal("", (STRING)reader:GetValue(2))
                table:Info(DbInfo.DBI_ROLLBACK, NULL)
                Assert.Equal(original, table:_getMemoBlockNumber(2))
                Assert.Equal("Rome", (STRING)reader:GetValue(2))
                Assert.True(table:PutValueFile(2, input))
                Assert.Equal(contents, (STRING)reader:GetValue(2))
                Assert.True(table:GoCold())
                Assert.True(table:PutValue(2, ""))
                Assert.Equal("", (STRING)reader:GetValue(2))
                Assert.True(CoreDb.CloseArea())
                Assert.False(table:Zap())
                AssertCursorInUse()
                Assert.True(table:Refresh())
                Assert.Equal(contents, (STRING)table:GetValue(2))
                Assert.Same(table, table:Info(DbInfo.DBI_CURSORSTORAGE, NULL))
                Assert.True(RuntimeState.Workareas:CloseArea(table))
                Assert.True(CoreDb.UseArea(TRUE, table:GetType(), name, "cities", FALSE, TRUE))
                Assert.Equal(contents, (STRING)RuntimeState.Workareas:CurrentWorkarea:GetValue(2))
            }, driver, TRUE)
            RETURN

        [Theory, InlineData("W", 4), InlineData("M", 4), InlineData("M", 10)];
        PUBLIC METHOD BinaryMemoRoundTrip(kind AS STRING, width AS INT) AS VOID
            WithRddDirectory({dir =>
                VAR info := DbOpenInfo{Path.Combine(dir, "bytes.dbf"), "bytes", 1, FALSE, FALSE}
                VAR field := RddFieldInfo{"Payload", kind, width, 0}
                field:Flags := DBFFieldFlags.Binary
                VAR payload := <BYTE>{0, 0xFF, 0x1A, 0x80, 0x20, 0}
                USING VAR table := DBFVFP{}
                table:SetFieldExtent(1)
                table:CreateFields(<RddFieldInfo>{field})
                Assert.True(table:Create(info))
                TRY
                    Assert.True(table:Append(TRUE))
                    Assert.Empty((BYTE[])table:GetValue(1))
                    Assert.True(table:PutValue(1, payload))
                    Assert.Equal<BYTE>(payload, (BYTE[])table:GetValue(1))
                    Assert.True(table:Flush())
                    Assert.Equal(payload:Length, table:GetValueLength(1))
                    table:ReturnRawData := TRUE
                    VAR raw := (BYTE[])table:GetValue(1)
                    Assert.Equal<BYTE>(<BYTE>{0, 0, 0, 1, 0, 0, 0, 6, 0, 0xFF, 0x1A, 0x80, 0x20, 0}, raw)
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, raw))
                    table:ReturnRawData := FALSE
                    Assert.Equal<BYTE>(payload, (BYTE[])table:GetValue(1))
                FINALLY
                    table:Close()
                END TRY
                USING VAR reader := DBFVFP{}
                Assert.True(reader:Open(info))
                TRY
                    Assert.True(reader:GoTop())
                    Assert.Equal<BYTE>(payload, (BYTE[])reader:GetValue(1))
                    Assert.True(reader:Skip(1))
                    Assert.Equal<BYTE>(payload, (BYTE[])reader:GetValue(1))
                    Assert.True(reader:PutValue(1, <BYTE>{}))
                    Assert.Empty((BYTE[])reader:GetValue(1))
                FINALLY
                    reader:Close()
                END TRY
            })
            RETURN

        [Theory, InlineData("blob"), InlineData("mixed"), InlineData("custom")];
        PUBLIC METHOD UnsupportedCursorReaders(kind AS STRING) AS VOID
            WithRddDirectory({dir =>
                VAR session := DataSession{"unsupported reader"}
                VAR previous := RuntimeState.SetDataSession(session)
                VAR compiler := SetMacroCompiler(TYPEOF(XSharp.Runtime.MacroCompiler))
                TRY
                    VAR fields := <RddFieldInfo>{RddFieldInfo{"Id", IIF(kind == "blob", "W", "I"), 4, 0}}
                    IF kind == "mixed"
                        fields := <RddFieldInfo>{RddFieldInfo{"Notes", "M", 4, 0}, RddFieldInfo{"Content", "W", 4, 0}}
                    ENDIF
                    VAR name := Path.Combine(dir, "source.dbf")
                    Assert.True(CoreDb.Create(name, fields, TYPEOF(DBFVFP), TRUE, "source", "", TRUE, FALSE, 1252, TRUE))
                    VAR table := (DBFVFP)session:CurrentWorkarea
                    Assert.Equal(kind != "custom", File.Exists(name))
                    Assert.Equal(kind != "custom", File.Exists(Path.ChangeExtension(name, ".fpt")))
                    IF kind == "custom"
                        Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                        table:OrderInfo(DBOI_CUSTOM, DbOrderInfo{}{Result := TRUE})
                        Assert.True((LOGIC)table:OrderInfo(DBOI_CUSTOM, DbOrderInfo{}))
                    ENDIF
                    Assert.Null(table:Info(DbInfo.DBI_CURSORSTORAGE, NULL))
                    Assert.False(CoreDb.UseCursorAgain(TRUE, table, "othercursor"))
                    Assert.Same(table, session:CurrentWorkarea)
                    Assert.Single(session:OpenAliases)
                FINALLY
                    DataSession.Close(session)
                    RuntimeState.SetDataSession(previous)
                    SetMacroCompiler(compiler)
                END TRY
            })
            RETURN

        [Theory, InlineData(""), InlineData("  "), InlineData("abc  "), InlineData("      "), InlineData("abcde ")];
        PUBLIC METHOD VarcharLength(value AS STRING) AS VOID
            WithRddDirectory({dir =>
                VAR info := DbOpenInfo{Path.Combine(dir, "text.dbf"), "texts", 1, FALSE, FALSE}
                USING VAR table := DBFVFP{}
                table:SetFieldExtent(3)
                table:CreateFields(<RddFieldInfo>{RddFieldInfo{"Txt", "V", 6, 0}, RddFieldInfo{"Fixed", "C", 6, 0}, ;
                    RddFieldInfo{"_NullFlags", "0", 1, 0}})
                Assert.True(table:Create(info))
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, value))
                Assert.True(table:PutValue(2, value))
                Assert.Equal(value, (STRING)table:GetValue(1))
                Assert.True(table:Close())
                USING VAR reader := DBFVFP{}
                Assert.True(reader:Open(info))
                Assert.True(reader:GoTop())
                Assert.Equal(value, (STRING)reader:GetValue(1))
                Assert.Equal(value:PadRight(6), (STRING)reader:GetValue(2))
                Assert.True(reader:Close())
            })
            RETURN

        [Fact];
        PUBLIC METHOD MemoryCursorRejectsDuplicatePath() AS VOID
            WithMemoryCursor({table, name =>
                VAR info := DbOpenInfo{Path.Combine(Path.GetDirectoryName(name), ".", "cities.dbf"), "another", 2, FALSE, FALSE}
                info:CreateTemporary := TRUE
                USING VAR other := DBFVFP{}
                other:SetFieldExtent(1)
                other:CreateFields(<RddFieldInfo>{RddFieldInfo{"Id", "I", 4, 0}})
                Assert.Throws<RddError>({ => other:Create(info) })
                RuntimeState.LastRddError := NULL
                Assert.False(File.Exists(name))
                Assert.NotNull(table:Info(DbInfo.DBI_FILESTREAM, NULL))
                Assert.True(CoreDb.CloseArea())
                Assert.False(File.Exists(name))
            })
            RETURN

        [Fact];
        PUBLIC METHOD MemoryCursorEditsAndClose() AS VOID
            WithMemoryCursor({table, name =>
                table:FieldInfo(1, DbFieldInfo.DBS_COUNTER, 10)
                table:FieldInfo(1, DbFieldInfo.DBS_STEP, 3)
                Assert.True(table:Append(TRUE))
                Assert.Equal(10, (INT)table:GetValue(1))
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(2, "Paris"))
                Assert.True(table:GoTop())
                Assert.True(table:Delete())
                Assert.True(table:Pack())
                Assert.Equal(1u, table:RecCount)
                Assert.True(table:GoTop())
                Assert.Equal(13, (INT)table:GetValue(1))
                Assert.Equal("Paris", ((STRING)table:GetValue(2)):Trim())
                Assert.True(table:Zap())
                Assert.Equal(0u, table:RecCount)
                Assert.True(table:Flush())
                Assert.False(File.Exists(name))
                File.WriteAllText(name, "unrelated")
                Assert.True(CoreDb.CloseArea())
                Assert.Equal("unrelated", File.ReadAllText(name))
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TemporaryCursorReadOnlyFlush(persistent AS LOGIC) AS VOID
            WithMemoryCursor({table, name =>
                IF persistent
                    Assert.NotNull(table:Info(DbInfo.DBI_FILESTREAM, NULL))
                ENDIF
                FOREACH VAR city IN <STRING>{"Rome", "Paris"}
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(2, city))
                    Assert.True(table:Flush())
                NEXT
                table:SetReadOnly(TRUE)
                table:OpenInfo:ReadOnly := TRUE
                Assert.True(table:Flush())
                Assert.Throws<RddError>({ => table:PutValue(2, "London") })
                RuntimeState.LastRddError := NULL
                Assert.True(table:Flush())
                Assert.Equal(persistent, File.Exists(name))
                Assert.True((LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, FALSE))
                Assert.True(CoreDb.CloseArea())
                Assert.True(CoreDb.UseArea(TRUE, TYPEOF(DBFVFP), name, "cities", FALSE, TRUE))
                VAR reopened := RuntimeState.Workareas:CurrentWorkarea
                Assert.Equal(2u, reopened:RecCount)
                Assert.Equal("Rome", ((STRING)reopened:GetValue(2)):Trim())
                Assert.True(reopened:GoBottom())
                Assert.Equal("Paris", ((STRING)reopened:GetValue(2)):Trim())
            })
            RETURN

        [Theory, InlineData(DbInfo.DBI_FILESTREAM), InlineData(DbInfo.DBI_FILEHANDLE), InlineData(DbInfo.DBI_ISTEMPORARY)];
        PUBLIC METHOD MemoryCursorFileRequest(request AS DbInfo) AS VOID
            WithMemoryCursor({table, name =>
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(2, "Rome"))
                Assert.True(table:Flush())
                Assert.False(File.Exists(name))
                VAR retain := request == DbInfo.DBI_ISTEMPORARY
                LOCAL setting := NULL AS OBJECT
                IF retain
                    setting := FALSE
                ENDIF
                File.WriteAllText(name, "occupied")
                Assert.Throws<RddError>({ => table:Info((INT)request, setting) })
                RuntimeState.LastRddError := NULL
                Assert.Equal("occupied", File.ReadAllText(name))
                Assert.True((LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, NULL))
                Assert.Equal("Rome", ((STRING)table:GetValue(2)):Trim())
                File.Delete(name)
                VAR result := table:Info((INT)request, setting)
                Assert.True(File.Exists(name))
                Assert.True(table:Exclusive)
                Assert.Equal(!retain, (LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, NULL))
                VAR handle := (IntPtr)table:Info(DbInfo.DBI_FILEHANDLE, NULL)
                VAR stream := (FileStream)table:Info(DbInfo.DBI_FILESTREAM, NULL)
                Assert.NotNull(stream)
                Assert.Same(stream, FGetStream(handle))
                SWITCH request
                CASE DbInfo.DBI_FILESTREAM
                    Assert.Same(stream, result)
                CASE DbInfo.DBI_FILEHANDLE
                    Assert.Equal(handle, (IntPtr)result)
                CASE DbInfo.DBI_ISTEMPORARY
                    Assert.True((LOGIC)result)
                END SWITCH
                Assert.True(table:Append(TRUE))
                Assert.True(CoreDb.CloseArea())
                Assert.Null(FGetStream(handle))
                Assert.False(stream:CanRead)
                Assert.Equal(retain, File.Exists(name))
                IF retain
                    Assert.True(CoreDb.UseArea(TRUE, TYPEOF(DBFVFP), name, "cities", FALSE, TRUE))
                    VAR reopened := RuntimeState.Workareas:CurrentWorkarea
                    Assert.Equal(2u, reopened:RecCount)
                    Assert.Equal("Rome", ((STRING)reopened:GetValue(2)):Trim())
                ENDIF
            })
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD PhysicalNtxLocking(newLock AS LOGIC, hpLock AS LOGIC) AS VOID
            WithRddDirectory({dir =>
                VAR session := DataSession{"NTX storage"}
                VAR previous := RuntimeState.SetDataSession(session)
                VAR compiler := SetMacroCompiler(TYPEOF(XSharp.Runtime.MacroCompiler))
                VAR oldNewLock := RuntimeState.NewIndexLock
                VAR oldHpLock := RuntimeState.HPLocking
                VAR hardCommit := RuntimeState.SetValue(Set.HardCommit, newLock)
                TRY
                    RuntimeState.NewIndexLock := newLock
                    RuntimeState.HPLocking := hpLock
                    VAR name := Path.Combine(dir, "records.dbf")
                    VAR bag := Path.ChangeExtension(name, ".ntx")
                    VAR rdd := IIF(hpLock, TYPEOF(DBFMEMO), TYPEOF(DBFNTX))
                    VAR fields := <RddFieldInfo>{RddFieldInfo{"Id", "N", 7, 0}}
                    Assert.True(CoreDb.Create(name, fields, rdd, TRUE, "records", "", TRUE, FALSE))
                    VAR table := session:CurrentWorkarea
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, 7))
                    Assert.True(table:OrderCreate(DbOrderCreateInfo{}{BagName := bag, Expression := "ID"}))
                    Assert.True(table:Flush())
                    Assert.True(session:CloseArea(table))

                    // Reopen with opposite defaults to verify that the NTX header wins.
                    RuntimeState.NewIndexLock := !newLock
                    RuntimeState.HPLocking := !hpLock
                    // The legacy HP lock seed requires a nonnegative tick count.
                    VAR shared := !hpLock .OR. Environment.TickCount >= 0
                    Assert.True(CoreDb.UseArea(TRUE, rdd, name, "reader", shared, TRUE))
                    VAR reader := session:CurrentWorkarea
                    IF hpLock .AND. shared
                        // Block every possible HP initialization slot, then retry after release.
                        BEGIN USING VAR blocker := File.Open(bag, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite)
                            blocker:Lock((INT64)UInt32.MaxValue - 1025, 1025)
                            Assert.False(reader:OrderListAdd(DbOrderInfo{}{BagName := bag}))
                            Assert.Equal((DWORD)Subcodes.ERDD_INIT_LOCK, ((RddError)RuntimeState.LastRddError):SubCode)
                            RuntimeState.LastRddError := NULL
                        END USING
                    ENDIF
                    Assert.True(reader:OrderListAdd(DbOrderInfo{}{BagName := bag}))
                    Assert.False(((FileStream)reader:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{})):CanWrite)
                    Assert.Equal(hpLock, (LOGIC)reader:OrderInfo(DBOI_HPLOCKING, DbOrderInfo{}))
                    Assert.Equal(IIF(newLock, (INT64)UInt32.MaxValue, (INT64)1000000000), (INT64)reader:OrderInfo(DBOI_LOCKOFFSET, DbOrderInfo{}))
                    Assert.True(reader:Seek(DbSeekInfo{}{Value := 7}))
                    Assert.True(reader:Found)
                    IF !hpLock
                        Assert.True(CoreDb.UseArea(TRUE, rdd, name, "writer", TRUE, FALSE))
                        VAR writer := session:CurrentWorkarea
                        Assert.True(writer:OrderListAdd(DbOrderInfo{}{BagName := bag}))
                        Assert.True(writer:Append(TRUE))
                        Assert.True(writer:PutValue(1, 3))
                        Assert.True(writer:Flush())
                        Assert.True(writer:UnLock(2))
                        Assert.True(reader:Seek(DbSeekInfo{}{Value := 3}))
                        Assert.True(reader:Found)
                        Assert.Equal(2u, reader:RecNo)
                    ENDIF
                FINALLY
                    DataSession.Close(session)
                    RuntimeState.NewIndexLock := oldNewLock
                    RuntimeState.HPLocking := oldHpLock
                    RuntimeState.SetValue(Set.HardCommit, hardCommit)
                    SetMacroCompiler(compiler)
                    RuntimeState.SetDataSession(previous)
                END TRY
            })
            RETURN

        PRIVATE STATIC METHOD WithCdxTable(work AS Action<DBFCDX, STRING, STRING>, driver := "temporary" AS STRING, ;
                memo := FALSE AS LOGIC) AS VOID
            VAR fields := <RddFieldInfo>{RddFieldInfo{"Id", "N", 7, 0}, ;
                IIF(memo, RddFieldInfo{"City", "M", IIF(driver == "DBFCDX", 10, 4), 0}, RddFieldInfo{"City", "C", 140, 0})}
            WithCdxFields(fields, {table, name, indexName =>
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, 7))
                Assert.True(table:PutValue(2, "Rome"))
                work(table, name, indexName)
            }, driver)
            RETURN

        PRIVATE STATIC METHOD WithCdxFields(fields AS RddFieldInfo[], work AS Action<DBFCDX, STRING, STRING>, driver := "DBFVFP" AS STRING) AS VOID
            WithRddDirectory({dir =>
                VAR session := DataSession{"CDX storage"}
                VAR previous := RuntimeState.SetDataSession(session)
                VAR compiler := SetMacroCompiler(TYPEOF(XSharp.Runtime.MacroCompiler))
                VAR autoOpen := RuntimeState.AutoOpen
                TRY
                    RuntimeState.AutoOpen := TRUE
                    VAR name := Path.Combine(dir, "cities.dbf")
                    VAR rdd := IIF(driver == "DBFCDX", TYPEOF(DBFCDX), TYPEOF(DBFVFP))
                    Assert.True(CoreDb.Create(name, fields, rdd, TRUE, "cities", "", TRUE, FALSE, 1252, driver == "temporary"))
                    work((DBFCDX)session:CurrentWorkarea, name, Path.ChangeExtension(name, ".cdx"))
                FINALLY
                    DataSession.Close(session)
                    RuntimeState.AutoOpen := autoOpen
                    SetMacroCompiler(compiler)
                    RuntimeState.SetDataSession(previous)
                END TRY
            })
            RETURN

        PRIVATE STATIC METHOD OpenCdxReader(source AS IRdd, aliasName := "viewrows" AS STRING, tag := "byid" AS STRING) AS DBFCDX
            Assert.True(CoreDb.UseCursorAgain(TRUE, source, aliasName))
            VAR reader := (DBFCDX)RuntimeState.Workareas:CurrentWorkarea
            Assert.True(reader:ReadOnly)
            Assert.Equal(0, (INT)reader:OrderInfo(DBOI_NUMBER, DbOrderInfo{}))
            Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := tag}))
            RETURN reader

        PRIVATE STATIC METHOD CreateIndependentCdx(table AS DBFCDX, name AS STRING) AS STRING
            VAR extra := Path.ChangeExtension(name, ".extra.cdx")
            Assert.True(table:OrderCreate(DbOrderCreateInfo{}{BagName := extra, Order := "doubleid", Expression := "ID * 2"}))
            RETURN extra

        PRIVATE STATIC METHOD AssertCdxSeek(area AS IRdd, key AS OBJECT, record AS DWORD) AS VOID
            Assert.True(area:Seek(DbSeekInfo{}{Value := key}))
            Assert.Equal(record != 0, area:Found)
            IF record != 0
                Assert.Equal(record, area:RecNo)
            ENDIF
            RETURN

        [Fact];
        PUBLIC METHOD ConcurrentKeyWidths() AS VOID
            VAR helpers := TYPEOF(DBFVFP):Assembly:GetType("XSharp.RDD.CDX.CdxHelpers", TRUE)
            VAR methodInfo := helpers:GetMethod("GetBits", System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.NonPublic)
            VAR width := (Func<WORD, BYTE>)methodInfo:CreateDelegate(TYPEOF(Func<WORD, BYTE>))
            // Each width changes at the next power of two, including zero and the full WORD range.
            LOCAL verify := { =>
                VAR first := 0
                FOR VAR bits := 0 TO 16
                    VAR limit := 1 << bits
                    FOR VAR length := first TO limit - 1
                        Assert.Equal(bits, (INT)width((WORD)length))
                    NEXT
                    first := limit
                NEXT
            } AS Action
            System.Threading.Tasks.Parallel.Invoke(verify, verify)
            RETURN

        [Fact];
        PUBLIC METHOD ConcurrentCdxTables() AS VOID
            LOCAL verify := { =>
                WithCdxTable({table, name, indexName =>
                    Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "bycity", Expression := "CITY"}))
                    Assert.True(RuntimeState.Workareas:CloseArea(table))
                    Assert.True(CoreDb.UseArea(TRUE, TYPEOF(DBFVFP), name, "cities", FALSE, TRUE))
                    AssertCdxSeek(RuntimeState.Workareas:CurrentWorkarea, "Rome", 1)
                }, "DBFVFP")
            } AS Action
            System.Threading.Tasks.Parallel.Invoke(verify, verify)
            RETURN

        PRIVATE STATIC METHOD CreatePositionOrder(table AS DBFCDX) AS VOID
            // Reverse physical order, with three records per key across multiple leaves.
            FOR VAR id := 256 DOWNTO 1
                FOR VAR n := 1 TO 3
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, id))
                NEXT
            NEXT
            Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
            RETURN

        [Theory, InlineData("DBFCDX"), InlineData("DBFVFP")];
        PUBLIC METHOD CdxKeyPosition(driver AS STRING) AS VOID
            WithCdxFields(<RddFieldInfo>{RddFieldInfo{"Id", "N", 7, 0}}, {table, name, indexName =>
                CreatePositionOrder(table)
                FOREACH VAR descending IN <LOGIC>{TRUE, FALSE}
                    table:OrderInfo(DBOI_ISDESC, DbOrderInfo{}{Result := descending})
                    Assert.True(table:GoTop())
                    Assert.Equal((DWORD)IIF(descending, 768, 1), (DWORD)table:OrderInfo(DBOI_POSITION, DbOrderInfo{}))
                    Assert.True(table:Seek(DbSeekInfo{}{Value := 128, Last := descending}))
                    FOR VAR i := 0 TO 2
                        Assert.Equal((DWORD)(382 + i), (DWORD)table:OrderInfo(DBOI_POSITION, DbOrderInfo{}))
                        Assert.Equal((DWORD)(385 + i), table:RecNo)
                        Assert.True(table:Skip(IIF(descending, -1, 1)))
                    NEXT
                    Assert.True(table:GoBottom())
                    Assert.Equal((DWORD)IIF(descending, 1, 768), (DWORD)table:OrderInfo(DBOI_POSITION, DbOrderInfo{}))
                    Assert.True(table:Skip(1))
                    Assert.True(table:EoF)
                    Assert.Equal(0u, (DWORD)table:OrderInfo(DBOI_POSITION, DbOrderInfo{}))
                NEXT
                table:OrderInfo(DBOI_SCOPETOP, DbOrderInfo{}{Result := 128})
                table:OrderInfo(DBOI_SCOPEBOTTOM, DbOrderInfo{}{Result := 130})
                Assert.True(table:GoBottom())
                Assert.Equal(9u, (DWORD)table:OrderInfo(DBOI_POSITION, DbOrderInfo{}))
            }, driver)
            RETURN

        [Theory, InlineData("cycle"), InlineData("backlink"), InlineData("missing"), InlineData("branch")];
        PUBLIC METHOD CorruptCdxKeyPosition(fault AS STRING) AS VOID
            WithCdxFields(<RddFieldInfo>{RddFieldInfo{"Id", "N", 7, 0}}, {table, name, indexName =>
                CreatePositionOrder(table)
                Assert.True(RuntimeState.Workareas:CloseArea(table))
                VAR bytes := File.ReadAllBytes(indexName)
                // Find the last non-root leaf. Its sibling pointers are at offsets 4 and 8.
                VAR last := 0
                FOR VAR offset := 1024 TO bytes:Length - 512 STEP 512
                    VAR kind := BitConverter.ToUInt16(bytes, offset)
                    IF (kind == 2 .OR. kind == 6) .AND. BitConverter.ToInt32(bytes, offset + 8) == -1
                        last := offset
                        EXIT
                    ENDIF
                NEXT
                Assert.True(last > 0)
                VAR previous := BitConverter.ToInt32(bytes, last + 4)
                Assert.Equal(last, BitConverter.ToInt32(bytes, previous + 8))
                SWITCH fault
                CASE "cycle"
                    BitConverter.GetBytes(last):CopyTo(bytes, previous + 4)
                    BitConverter.GetBytes(previous):CopyTo(bytes, last + 8)
                CASE "backlink"
                    BitConverter.GetBytes(-1):CopyTo(bytes, previous + 8)
                CASE "missing"
                    BitConverter.GetBytes(bytes:Length):CopyTo(bytes, last + 4)
                CASE "branch"
                    BitConverter.GetBytes((WORD)0):CopyTo(bytes, previous)
                END SWITCH
                File.WriteAllBytes(indexName, bytes)
                Assert.True(CoreDb.UseArea(TRUE, TYPEOF(DBFVFP), name, "cities", FALSE, TRUE))
                VAR reader := RuntimeState.Workareas:CurrentWorkarea
                Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := "byid"}))
                Assert.True(reader:GoBottom())
                VAR failure := Assert.Throws<RddError>({ => reader:OrderInfo(DBOI_POSITION, DbOrderInfo{}) })
                Assert.Same(failure, RuntimeState.LastRddError)
                Assert.Equal((DWORD)Gencode.EG_CORRUPTION, failure:GenCode)
                Assert.Equal((DWORD)Subcodes.ERDD_INVALID_ORDER, failure:SubCode)
            })
            RETURN

        [Theory, InlineData("C:N", "DBFVFP"), InlineData("V:N", "DBFVFP"), InlineData("C", "DBFCDX")];
        PUBLIC METHOD CharacterTagOpenedOnEmptyTableKeepsTextKeys(fieldType AS STRING, driver AS STRING) AS VOID
            VAR field := RddFieldInfo{"City", fieldType, 5, 0}
            VAR fields := IIF(field:IsNullable, <RddFieldInfo>{field, RddFieldInfo{"_NullFlags", "0", 1, 0}}, <RddFieldInfo>{field})
            WithCdxFields(fields, {table, name, indexName =>
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{BagName := indexName, Order := "bycity", Expression := "CITY"}))
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, "one"))
                Assert.True(table:GoCold())
                AssertCdxSeek(table, "one", 1)
                AssertCdxSeek(table, "two", 0)
                IF field:IsNullable
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, DBNull.Value))
                    Assert.True(table:GoCold())
                    AssertCdxSeek(table, "one", 1)
                ENDIF
            }, driver)
            RETURN

        [Theory, InlineData(4, FALSE), InlineData(10, FALSE), InlineData(4, TRUE)];
        PUBLIC METHOD StoredMemoExpressionWidth(width AS INT, nullable AS LOGIC) AS VOID
            VAR field := RddFieldInfo{"Payload", IIF(nullable, "M:N", "M"), 4, 0}
            VAR fields := IIF(nullable, <RddFieldInfo>{field, RddFieldInfo{"_NullFlags", "0", 1, 0}}, <RddFieldInfo>{field})
            WithCdxFields(fields, {table, name, indexName =>
                IF nullable
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, DBNull.Value))
                ENDIF
                FOREACH VAR text IN <STRING>{"same-BBBBB-tail", "same-AAAAA-tail"}
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, text))
                NEXT
                // Build real four-byte (legacy X#) or ten-byte keys. The equal-length
                // expression swap leaves the CDX header offsets and compressed keys intact.
                VAR seed := IIF(width == 4, "PADR(PAYLOAD, 4)", "PADR(PAYLOAD,10)")
                VAR expression := "LEFT(PAYLOAD,10)"
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "bymemo", Expression := seed}))
                Assert.True(RuntimeState.Workareas:CloseArea(table))
                VAR bytes := File.ReadAllBytes(indexName)
                VAR offset := System.Text.Encoding.ASCII:GetString(bytes):IndexOf(seed, StringComparison.Ordinal)
                Assert.True(offset >= 512)
                VAR storedWidth := width + IIF(nullable, 1, 0)
                Assert.Equal(storedWidth, (INT)BitConverter.ToUInt16(bytes, offset - 512 + 12))
                Assert.Equal(expression:Length + 1, (INT)BitConverter.ToUInt16(bytes, offset - 2))
                System.Text.Encoding.ASCII:GetBytes(expression):CopyTo(bytes, offset)
                File.WriteAllBytes(indexName, bytes)

                FOREACH VAR rebuild IN <LOGIC>{TRUE, FALSE}
                    Assert.True(CoreDb.UseArea(TRUE, TYPEOF(DBFVFP), name, "cities", FALSE, FALSE))
                    VAR reader := RuntimeState.Workareas:CurrentWorkarea
                    Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := "bymemo"}))
                    Assert.Equal(expression, (STRING)reader:OrderInfo(DBOI_EXPRESSION, DbOrderInfo{}))
                    Assert.Equal(storedWidth, Convert.ToInt32(reader:OrderInfo(DBOI_KEYSIZE, DbOrderInfo{})))
                    LOCAL first := IIF(nullable, 2u, 1u) AS DWORD
                    AssertCdxSeek(reader, IIF(width == 4, "same", "same-AAAAA"), (DWORD)IIF(width == 4, first, 2u))
                    IF rebuild
                        IF width == 4
                            // Preflight must refresh the null flags before checking each row.
                            IF nullable
                                Assert.True(reader:GoTo(1))
                                Assert.Same(DBNull.Value, reader:GetValue(1))
                            ENDIF
                            Assert.Equal(2199u, Assert.Throws<RddError>({ => reader:OrderListRebuild() }):SubCode)
                            RuntimeState.LastRddError := NULL
                            AssertCdxSeek(reader, "same", first)
                        ELSE
                            Assert.True(reader:OrderListRebuild())
                        ENDIF
                    ENDIF
                    Assert.True(RuntimeState.Workareas:CloseArea(reader))
                    IF width == 4
                        Assert.Equal(bytes, File.ReadAllBytes(indexName))
                    ENDIF
                NEXT
            })
            RETURN

        [Fact];
        PUBLIC METHOD MemoOverflowPreservesEarlierTag() AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "bymemo", ;
                    Expression := "IIF(ID == 9, LEFT(CITY,10), LEFT(CITY,4))"}))
                Assert.True(table:GoTo(1))
                Assert.True(table:PutValue(1, 9))
                Assert.True(table:PutValue(2, "Paris"))
                Assert.False(table:GoCold())
                Assert.Equal(2199u, Assert.IsType<RddError>(RuntimeState.LastRddError):SubCode)
                RuntimeState.LastRddError := NULL
                Assert.False(table:IsHot)
                VAR reader := OpenCdxReader(table)
                AssertCdxSeek(reader, 9, 0)
                AssertCdxSeek(reader, 7, 1)
                Assert.Equal(7, Convert.ToInt32(reader:GetValue(1)))
                Assert.Equal("Rome", (STRING)reader:GetValue(2))
                Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := "bymemo"}))
                AssertCdxSeek(reader, "Pari", 0)
                AssertCdxSeek(reader, "Rome", 1)
            }, "DBFVFP", TRUE)
            RETURN

        [Fact];
        PUBLIC METHOD ClassicCdxRejectsEmptyMemoKey() AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.False(table:OrderCreate(DbOrderCreateInfo{}{Order := "bycity", Expression := "LEFT(CITY,10)"}))
                VAR failure := Assert.IsType<RddError>(RuntimeState.LastRddError)
                Assert.Equal((DWORD)Subcodes.EDB_EXPRESSION, failure:SubCode)
                Assert.Equal((DWORD)Gencode.EG_SYNTAX, failure:GenCode)
            }, "DBFCDX", TRUE)
            RETURN

        [Theory, InlineData("F", 4, FALSE), InlineData("F:N", 5, TRUE), InlineData("F", 8, TRUE), ;
            InlineData("F", 12, FALSE), InlineData("B", 8, TRUE), InlineData("B:N", 8, FALSE)];
        PUBLIC METHOD FloatingPointCdx(fieldType AS STRING, width AS INT, populated AS LOGIC) AS VOID
            VAR field := RddFieldInfo{"Qty", fieldType, width, 1}
            VAR fields := IIF(field:IsNullable, <RddFieldInfo>{field, RddFieldInfo{"_NullFlags", "0", 1, 0}}, <RddFieldInfo>{field})
            WithCdxFields(fields, {table, name, indexName =>
                VAR tag := DbOrderCreateInfo{}{Order := "byqty", Expression := "QTY"}
                IF !populated
                    Assert.True(table:OrderCreate(tag))
                ENDIF
                FOREACH VAR qty IN <REAL8>{1.5, -1.5, 0, -2.5, -1.5}
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, qty))
                NEXT
                IF field:IsNullable
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, DBNull.Value))
                ENDIF
                IF populated
                    Assert.True(table:OrderCreate(tag))
                ENDIF
                Assert.Equal(IIF(field:IsNullable, 9, 8), Convert.ToInt32(table:OrderInfo(DBOI_KEYSIZE, DbOrderInfo{})))
                Assert.True(table:GoTop())
                IF field:IsNullable
                    Assert.Equal(6u, table:RecNo)
                    Assert.True(table:Skip(1))
                ENDIF
                FOREACH VAR record IN <DWORD>{4, 2, 5, 3, 1}
                    Assert.Equal(record, table:RecNo)
                    Assert.True(table:Skip(1))
                NEXT
                Assert.True(table:EoF)
                AssertCdxSeek(table, 0, 3)
                AssertCdxSeek(table, -1.5, 2)
                Assert.True(table:PutValue(1, 2.5))
                Assert.True(table:GoCold())
                AssertCdxSeek(table, -1.5, 5)
                AssertCdxSeek(table, 2.5, 2)
                AssertCdxSeek(table, 1.4, 0)
                Assert.True(table:OrderListRebuild())
                AssertCdxSeek(table, -2.5, 4)
                Assert.True(RuntimeState.Workareas:CloseArea(table))
                FOREACH VAR rdd IN <System.Type>{TYPEOF(DBFVFP), TYPEOF(DBFCDX)}
                    Assert.True(CoreDb.UseArea(TRUE, rdd, name, "cities", FALSE, TRUE))
                    VAR reader := RuntimeState.Workareas:CurrentWorkarea
                    Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := "byqty"}))
                    AssertCdxSeek(reader, -1.5, 5)
                    AssertCdxSeek(reader, 2.5, 2)
                    Assert.True(RuntimeState.Workareas:CloseArea(reader))
                NEXT
            })
            RETURN

        [Fact];
        PUBLIC METHOD FloatCandidateCdx() AS VOID
            WithCdxFields(<RddFieldInfo>{RddFieldInfo{"Qty", "F", 4, 1}}, {table, name, indexName =>
                FOREACH VAR qty IN <REAL8>{1.2, 1.3}
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, qty))
                NEXT
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byqty", Expression := "QTY", Candidate := TRUE}))
                Assert.True((LOGIC)table:OrderInfo(DbOrder_Info.DBOI_CANDIDATE, DbOrderInfo{}))
                AssertCdxSeek(table, 1.3, 2)
                Assert.False(((DBFVFP)table):EditRecord({ => table:PutValue(1, 1.2) }))
                Assert.Equal(1884u, ((Error)RuntimeState.LastRddError):SubCode)
                RuntimeState.LastRddError := NULL
                AssertCdxSeek(table, 1.2, 1)
                AssertCdxSeek(table, 1.3, 2)
            })
            RETURN

        [Fact];
        PUBLIC METHOD DatabaseCandidateCdx() AS VOID
            WithCdxTable({table, name, indexName =>
                VAR dialect := RuntimeState.Dialect
                VAR areas := RuntimeState.Workareas
                TRY
                    RuntimeState.Dialect := XSharpDialect.FoxPro
                    Assert.True(areas:CloseArea(table))
                    Assert.True(Dbc.Create(Path.Combine(Path.GetDirectoryName(name), "tags.dbc")))
                    Assert.True(DbcManager.AddTable(name, "cities"))
                    Assert.True(CoreDb.UseArea(TRUE, TYPEOF(DBFVFP), name, "cities", FALSE, FALSE))
                    VAR writer := areas:CurrentWorkarea
                    Assert.True(writer:OrderCreate(DbOrderCreateInfo{}{BagName := Path.ChangeExtension(name, ".extra.cdx"), ;
                        Order := "external", Expression := "ID", Candidate := TRUE}))
                    Assert.Empty(DbcManager.ActiveDatabase:FindTable("cities"):Indexes)
                    Assert.True(writer:OrderCreate(DbOrderCreateInfo{}{BagName := indexName, Order := "byid", ;
                        Expression := "ID", Candidate := TRUE}))
                    Assert.Single(DbcManager.ActiveDatabase:FindTable("cities"):Indexes)
                    Assert.True(areas:CloseArea(writer))

                    // Structural flag 0x04 also denotes a Comix custom tag in DBFCDX.
                    FOREACH VAR fox IN <LOGIC>{TRUE, FALSE}
                        RuntimeState.Dialect := IIF(fox, XSharpDialect.FoxPro, XSharpDialect.VO)
                        Assert.True(CoreDb.UseArea(TRUE, IIF(fox, TYPEOF(DBFVFP), TYPEOF(DBFCDX)), name, "cities", FALSE, TRUE))
                        VAR reader := areas:CurrentWorkarea
                        Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := "byid"}))
                        Assert.Equal(fox, (LOGIC)reader:OrderInfo(DbOrder_Info.DBOI_CANDIDATE, DbOrderInfo{}))
                        Assert.Equal(!fox, (LOGIC)reader:OrderInfo(DBOI_CUSTOM, DbOrderInfo{}))
                        AssertCdxSeek(reader, 7, 1)
                        Assert.True(areas:CloseArea(reader))
                    NEXT
                FINALLY
                    Dbc.Close(FALSE)
                    RuntimeState.Dialect := dialect
                END TRY
            }, "DBFVFP")
            RETURN

        [Theory, InlineData(5, TRUE), InlineData(12, FALSE)];
        PUBLIC METHOD IncompatibleFloatCdx(width AS INT, structural AS LOGIC) AS VOID
            WithCdxFields(<RddFieldInfo>{RddFieldInfo{"Qty", "C", width, 0}}, {table, name, indexName =>
                IF !structural
                    indexName := Path.ChangeExtension(name, ".extra.cdx")
                ENDIF
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, "7":PadLeft(width)))
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byqty", Expression := "QTY", BagName := indexName}))
                Assert.True(RuntimeState.Workareas:CloseArea(table))
                VAR dbf := File.ReadAllBytes(name)
                // Change only the first field type to simulate an older raw Float key.
                Assert.Equal((BYTE)c'C', dbf[32 + 12])
                dbf[32 + 12] := (BYTE)c'F'
                File.WriteAllBytes(name, dbf)
                VAR cdx := File.ReadAllBytes(indexName)
                Assert.Equal(!structural, CoreDb.UseArea(TRUE, TYPEOF(DBFVFP), name, "cities", FALSE, TRUE))
                IF !structural
                    VAR reader := RuntimeState.Workareas:CurrentWorkarea
                    Assert.False(reader:OrderListAdd(DbOrderInfo{}{BagName := indexName}))
                    Assert.Equal(0, (INT)reader:OrderInfo(DBOI_BAGCOUNT, DbOrderInfo{}))
                    Assert.True(RuntimeState.Workareas:CloseArea(reader))
                ENDIF
                VAR failure := Assert.IsType<RddError>(RuntimeState.LastRddError)
                Assert.Equal((DWORD)Subcodes.ERDD_CORRUPT_HEADER, failure:SubCode)
                Assert.Equal((DWORD)Gencode.EG_CORRUPTION, failure:GenCode)
                Assert.Contains("BYQTY", failure:Description:ToUpperInvariant())
                Assert.Contains(Path.GetFileName(indexName), failure:Description, StringComparison.OrdinalIgnoreCase)
                Assert.Equal(dbf, File.ReadAllBytes(name))
                Assert.Equal(cdx, File.ReadAllBytes(indexName))
            })
            RETURN

        [Theory, InlineData("temporary", FALSE, FALSE), InlineData("temporary", TRUE, FALSE), ;
            InlineData("temporary", FALSE, TRUE), InlineData("temporary", TRUE, TRUE), ;
            InlineData("DBFCDX", FALSE, TRUE), InlineData("DBFVFP", TRUE, TRUE)];
        PUBLIC METHOD CursorReaderCdxLifetime(driver AS STRING, readOnlySource AS LOGIC, memo AS LOGIC) AS VOID
            WithCdxTable({table, name, indexName =>
                VAR areas := RuntimeState.Workareas
                VAR persistent := driver != "temporary"
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                Assert.True(table:Flush())
                IF persistent .AND. readOnlySource
                    Assert.True(areas:CloseArea(table))
                    Assert.True(CoreDb.UseArea(TRUE, table:GetType(), name, "cities", FALSE, TRUE))
                    table := (DBFCDX)areas:CurrentWorkarea
                ELSE
                    table:SetReadOnly(readOnlySource)
                ENDIF
                VAR reader := OpenCdxReader(table)
                AssertCdxSeek(reader, 7, 1)
                Assert.Equal(persistent, File.Exists(name))
                Assert.Equal(persistent, File.Exists(indexName))
                VAR handle := (IntPtr)reader:OrderInfo(DBOI_FILEHANDLE, DbOrderInfo{})
                VAR stream := (FileStream)table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{})
                Assert.Same(stream, FGetStream(handle))
                Assert.Equal(persistent, File.Exists(name))
                Assert.Equal(persistent .AND. memo, File.Exists(Path.ChangeExtension(name, ".fpt")))
                Assert.True(File.Exists(indexName))
                IF !readOnlySource
                    Assert.True(table:PutValue(1, 8))
                    Assert.True(table:PutValue(2, "Paris"))
                ENDIF
                Assert.True(areas:CloseArea(table))
                Assert.False(reader:OrderListDelete(DbOrderInfo{}{BagName := indexName}))
                AssertCursorInUse()
                VAR second := OpenCdxReader(reader, "nextview")
                Assert.True(areas:CloseArea(reader))
                Assert.Same(stream, second:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{}))
                AssertCdxSeek(second, (INT)IIF(readOnlySource, 7, 8), 1)
                Assert.Equal(IIF(readOnlySource, "Rome", "Paris"), ((STRING)second:GetValue(2)):Trim())
                Assert.True(areas:CloseArea(second))
                Assert.False(stream:CanRead)
                Assert.Null(FGetStream(handle))
                Assert.Equal(persistent, File.Exists(indexName))
                Assert.Equal(persistent, File.Exists(name))
                Assert.Equal(persistent .AND. memo, File.Exists(Path.ChangeExtension(name, ".fpt")))
            }, driver, memo)
            RETURN

        [Theory, InlineData("temporary", TRUE), InlineData("temporary", FALSE), ;
            InlineData("DBFCDX", FALSE), InlineData("DBFVFP", TRUE)];
        PUBLIC METHOD CursorReaderIndependentBags(driver AS STRING, structural AS LOGIC) AS VOID
            WithCdxTable({table, name, indexName =>
                VAR areas := RuntimeState.Workareas
                VAR ids := Path.ChangeExtension(name, ".ids.cdx")
                VAR cities := Path.ChangeExtension(name, ".names.cdx")
                LOCAL last := IIF(structural, 3, 2) AS INT
                // Duplicate tag names in different bags, with the structural bag in between.
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{BagName := ids, Order := "byid", Expression := "ID"}))
                IF structural
                    Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "doubleid", Expression := "ID * 2"}))
                ENDIF
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{BagName := cities, Order := "byid", Expression := "CITY"}))
                VAR reader := OpenCdxReader(table)
                Assert.Equal(last, (INT)reader:OrderInfo(DBOI_BAGCOUNT, DbOrderInfo{}))
                Assert.Equal(1, (INT)reader:OrderInfo(DBOI_NUMBER, DbOrderInfo{}))
                Assert.Equal(last, (INT)table:OrderInfo(DBOI_NUMBER, DbOrderInfo{}))
                Assert.Equal(ids, (STRING)reader:OrderInfo(DBOI_BAGNAME, DbOrderInfo{}{Order := 1}))
                Assert.Equal(cities, (STRING)reader:OrderInfo(DBOI_FULLPATH, DbOrderInfo{}{Order := last}))
                VAR firstStream := (FileStream)reader:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{})
                VAR lastStream := (FileStream)table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{})
                Assert.NotSame(firstStream, lastStream)
                FOREACH VAR area IN <DBFCDX>{table, reader}
                    Assert.False(area:OrderListDelete(DbOrderInfo{}{AllTags := TRUE}))
                    AssertCursorInUse()
                    Assert.False(area:OrderListDelete(DbOrderInfo{}{BagName := cities}))
                    AssertCursorInUse()
                    Assert.Equal(last, (INT)area:OrderInfo(DBOI_BAGCOUNT, DbOrderInfo{}))
                NEXT
                AssertCdxSeek(reader, 7, 1)
                Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := "byid", BagName := cities}))
                Assert.Same(lastStream, reader:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{}))
                AssertCdxSeek(reader, "Rome", 1)
                Assert.True(table:PutValue(2, "Paris"))
                AssertCdxSeek(reader, "Paris", 0)
                AssertCdxSeek(reader, "Rome", 1)
                Assert.True(table:GoCold())
                AssertCdxSeek(reader, "Rome", 0)
                AssertCdxSeek(reader, "Paris", 1)
                Assert.True(table:PutValue(1, 8))
                Assert.True(table:GoCold())
                Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := 1}))
                AssertCdxSeek(reader, 7, 0)
                AssertCdxSeek(reader, 8, 1)
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, 9))
                Assert.True(table:PutValue(2, "Oslo"))
                Assert.True(table:GoCold())
                // Query a changed, non-controlling bag without disturbing the current order.
                Assert.Equal(2u, (DWORD)reader:OrderInfo(DBOI_KEYCOUNT, DbOrderInfo{}{Order := last}))
                AssertCdxSeek(reader, 9, 2)
                Assert.True(areas:CloseArea(table))
                VAR second := OpenCdxReader(reader, "secondview")
                Assert.True(areas:CloseArea(reader))
                Assert.Same(firstStream, second:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{}))
                AssertCdxSeek(second, 8, 1)
                IF structural
                    Assert.True(second:OrderListFocus(DbOrderInfo{}{Order := 2}))
                    AssertCdxSeek(second, 16, 1)
                ENDIF
                Assert.True(second:OrderListFocus(DbOrderInfo{}{Order := last}))
                AssertCdxSeek(second, "Paris", 1)
                AssertCdxSeek(second, "Oslo", 2)
                Assert.True(areas:CloseArea(second))
                Assert.False(firstStream:CanRead)
                Assert.False(lastStream:CanRead)
                Assert.True(File.Exists(ids))
                Assert.True(File.Exists(cities))
                Assert.Equal(structural .AND. driver != "temporary", File.Exists(indexName))
            }, driver)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UnsupportedIndependentTag(candidate AS LOGIC) AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                VAR extra := Path.ChangeExtension(name, ".extra.cdx")
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{BagName := extra, Order := "other", ;
                    Expression := "ID", Candidate := candidate}))
                IF !candidate
                    table:OrderInfo(DBOI_CUSTOM, DbOrderInfo{}{Result := TRUE})
                ENDIF
                Assert.Null(table:Info(DbInfo.DBI_CURSORSTORAGE, NULL))
                Assert.False(CoreDb.UseCursorAgain(TRUE, table, "failed"))
                Assert.Same(table, RuntimeState.Workareas:CurrentWorkarea)
                Assert.True(table:OrderListDelete(DbOrderInfo{}{AllTags := TRUE}))
                AssertCdxSeek(OpenCdxReader(table), 7, 1)
            })
            RETURN

        [Theory, InlineData("temporary"), InlineData("DBFCDX"), InlineData("DBFVFP")];
        PUBLIC METHOD CursorReaderCdxPendingChanges(driver AS STRING) AS VOID
            WithCdxTable({table, name, indexName =>
                FOREACH VAR id IN <INT>{8, 10}
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, id))
                NEXT
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                Assert.True(table:GoTop())
                VAR reader := OpenCdxReader(table)
                AssertCdxSeek(reader, 7, 1)
                // Fields are live, but indexed navigation uses saved keys until GoCold.
                Assert.True(table:PutValue(1, 9))
                Assert.Equal(9, Convert.ToInt32(reader:GetValue(1)))
                AssertCdxSeek(reader, 9, 0)
                AssertCdxSeek(reader, 7, 1)
                Assert.Equal(9, Convert.ToInt32(reader:GetValue(1)))
                Assert.True(reader:Skip(1))
                Assert.Equal(2u, reader:RecNo)
                Assert.True(table:IsHot)
                Assert.True(table:Refresh())
                AssertCdxSeek(reader, 7, 1)
                Assert.Equal(7, Convert.ToInt32(reader:GetValue(1)))
                Assert.True(table:PutValue(1, 9))
                table:SetReadOnly(TRUE)
                TRY
                    Assert.Throws<RddError>({ => table:GoCold() })
                FINALLY
                    table:SetReadOnly(FALSE)
                    RuntimeState.LastRddError := NULL
                END TRY
                Assert.True(table:IsHot)
                AssertCdxSeek(reader, 9, 0)
                AssertCdxSeek(reader, 7, 1)
                Assert.True(table:GoCold())
                // The same record is now between 8 and 10.
                Assert.True(reader:Skip(1))
                Assert.Equal(3u, reader:RecNo)
                AssertCdxSeek(reader, 7, 0)
                AssertCdxSeek(reader, 9, 1)
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, 11))
                Assert.Equal(4u, reader:RecCount)
                AssertCdxSeek(reader, 11, 0)
                Assert.True(table:Refresh())
                Assert.Equal(3u, reader:RecCount)
                AssertCdxSeek(reader, 11, 0)
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, 12))
                Assert.Equal(4u, table:RecNo)
                Assert.True(reader:GoTo(4))
                table:Info(DbInfo.DBI_ROLLBACK, NULL)
                Assert.Equal(3u, reader:RecCount)
                Assert.True(reader:EoF)
                AssertCdxSeek(reader, 12, 0)
                Assert.Equal(driver != "temporary", File.Exists(indexName))
                Assert.Equal(driver != "temporary", File.Exists(name))
            }, driver)
            RETURN

        PRIVATE STATIC METHOD AssertCdxReaderRejected(source AS IRdd) AS VOID
            Assert.False(CoreDb.UseCursorAgain(TRUE, source, "failed"))
            Assert.Equal((DWORD)Gencode.EG_READ, ((Error)RuntimeState.LastRddError):GenCode)
            RuntimeState.LastRddError := NULL
            RETURN

        [Theory, InlineData("temporary", TRUE), InlineData("DBFCDX", FALSE), InlineData("DBFVFP", TRUE)];
        PUBLIC METHOD CursorReaderCdxFailedSave(driver AS STRING, attached AS LOGIC) AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                CreateIndependentCdx(table, name)
                VAR reader := IIF(attached, OpenCdxReader(table), NULL)
                Assert.True(table:PutValue(1, 9))
                // Fail only the DBF record write, after the CDX pages have been updated.
                AssertFailedFlush(table)
                Assert.True(table:Refresh())
                AssertCdxReaderRejected(table)
                IF attached
                    AssertCdxReaderRejected(reader)
                    Assert.True(table:PutValue(2, "Paris"))
                    Assert.True(table:GoCold())
                    Assert.Throws<RddError>({ => reader:Seek(DbSeekInfo{}{Value := 9}) })
                    RuntimeState.LastRddError := NULL
                    Assert.Throws<RddError>({ => reader:OrderInfo(DBOI_KEYCOUNT, DbOrderInfo{}{Order := 2}) })
                    RuntimeState.LastRddError := NULL
                    Assert.True(RuntimeState.Workareas:CloseArea(reader))
                    AssertCdxReaderRejected(table)
                ENDIF
                Assert.True(table:PutValue(2, "Oslo"))
                Assert.True(table:GoCold())
                AssertCdxReaderRejected(table)
                IF driver == "temporary"
                    File.WriteAllText(indexName, "occupied")
                    Assert.Throws<RddError>({ => table:OrderListRebuild() })
                    RuntimeState.LastRddError := NULL
                    File.Delete(indexName)
                    AssertCdxReaderRejected(table)
                ENDIF
                IF driver == "DBFVFP"
                    Assert.True(DbTransactionManager.MakeRddTransactable(table))
                    BEGIN USING VAR rollback := DbTransactionManager.BeginScope()
                        Assert.True(table:OrderListRebuild())
                    END USING
                    AssertCdxReaderRejected(table)
                    BEGIN USING VAR commit := DbTransactionManager.BeginScope()
                        Assert.True(table:OrderListRebuild())
                        commit:Commit()
                    END USING
                ELSE
                    Assert.True(table:OrderListRebuild())
                ENDIF
                reader := OpenCdxReader(table)
                AssertCdxSeek(reader, 7, 1)
                AssertCdxSeek(reader, 9, 0)
                Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := 2}))
                AssertCdxSeek(reader, 14, 1)
                AssertCdxSeek(reader, 18, 0)
            }, driver, TRUE)
            RETURN

        [Theory, InlineData("temporary"), InlineData("DBFCDX")];
        PUBLIC METHOD CursorReaderCdxStandaloneEdits(driver AS STRING) AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                Assert.True(RuntimeState.Workareas:CloseArea(OpenCdxReader(table)))
                Assert.True(table:PutValue(1, 9))
                Assert.True(table:GoCold())
                CreateIndependentCdx(table, name)
                VAR reader := OpenCdxReader(table)
                AssertCdxSeek(reader, 7, 0)
                AssertCdxSeek(reader, 9, 1)
                Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := 2}))
                AssertCdxSeek(reader, 18, 1)
            }, driver)
            RETURN

        [Fact];
        PUBLIC METHOD CursorReaderCdxFailedClose() AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                VAR extra := CreateIndependentCdx(table, name)
                VAR reader := OpenCdxReader(table)
                VAR stream := (FileStream)reader:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{})
                VAR other := (FileStream)reader:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{}{Order := 2})
                Assert.True(table:PutValue(1, 9))
                table:SetReadOnly(TRUE)
                Assert.False(RuntimeState.Workareas:CloseArea(table))
                Assert.NotNull(RuntimeState.LastRddError)
                RuntimeState.LastRddError := NULL
                AssertCdxSeek(reader, 7, 1)
                Assert.Equal(7, Convert.ToInt32(reader:GetValue(1)))
                Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := 2}))
                AssertCdxSeek(reader, 14, 1)
                Assert.True(CoreDb.CloseArea())
                Assert.False(stream:CanRead)
                Assert.False(other:CanRead)
                Assert.True(File.Exists(extra))
                Assert.False(File.Exists(name))
                Assert.False(File.Exists(indexName))
                Assert.False(File.Exists(Path.ChangeExtension(name, ".fpt")))
            }, "temporary", TRUE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CursorReaderCdxScopes(secondBag AS LOGIC) AS VOID
            WithCdxTable({table, name, indexName =>
                FOREACH VAR city IN <STRING>{"Paris", "Rome"}
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, 8))
                    Assert.True(table:PutValue(2, city))
                NEXT
                IF secondBag
                    CreateIndependentCdx(table, name)
                ENDIF
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "bycity", Expression := "CITY", Unique := TRUE}))
                VAR reader := OpenCdxReader(table)
                Assert.Equal(IIF(secondBag, 3, 2), (INT)reader:OrderInfo(DBOI_ORDERCOUNT, DbOrderInfo{}))
                reader:OrderInfo(DBOI_SCOPETOP, DbOrderInfo{}{Result := 9})
                reader:OrderInfo(DBOI_SCOPEBOTTOM, DbOrderInfo{}{Result := 10})
                Assert.True(reader:GoTop())
                Assert.True(reader:EoF)
                VAR second := OpenCdxReader(reader, "otherreader")
                Assert.True(second:GoTop())
                Assert.Equal(1u, second:RecNo)
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, 9))
                Assert.True(table:PutValue(2, "London"))
                AssertCdxSeek(reader, 9, 0)
                Assert.True(table:Flush())
                Assert.True(reader:GoTop())
                Assert.Equal(4u, reader:RecNo)
                Assert.Equal(2u, (DWORD)second:OrderInfo(DBOI_SKIPUNIQUE, DbOrderInfo{}))
                Assert.Equal(4u, (DWORD)second:OrderInfo(DBOI_SKIPUNIQUE, DbOrderInfo{}))
                second:OrderInfo(DBOI_ISDESC, DbOrderInfo{}{Result := TRUE})
                Assert.False((LOGIC)reader:OrderInfo(DBOI_ISDESC, DbOrderInfo{}))
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, 11))
                Assert.True(table:PutValue(2, "Oslo"))
                Assert.True(table:GoCold())
                Assert.True(second:GoTop())
                Assert.Equal(5u, second:RecNo)
                Assert.True(reader:GoBottom())
                Assert.Equal(4u, reader:RecNo)
                Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := "bycity"}))
                Assert.True((LOGIC)reader:OrderInfo(DBOI_UNIQUE, DbOrderInfo{}))
                Assert.Equal(4u, (DWORD)reader:OrderInfo(DBOI_KEYCOUNT, DbOrderInfo{}))
                AssertCdxSeek(reader, "Paris", 2)
                Assert.Equal(5u, table:RecNo)
                Assert.True(table:GoTop())
                Assert.Equal(4u, table:RecNo)
                Assert.False(File.Exists(indexName))
            })
            RETURN

        [Theory, InlineData("temporary", TRUE), InlineData("DBFVFP", FALSE)];
        PUBLIC METHOD CursorReaderCdxScopeVisibility(driver AS STRING, commit AS LOGIC) AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, 8))
                Assert.True(table:PutValue(2, "Oslo"))
                // Neither tag changes when the writer edits City or the deletion flag.
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "doubleid", Expression := "ID * 2"}))
                Assert.True(table:GoTo(1))
                VAR reader := OpenCdxReader(table)
                Assert.True(reader:SetFilter(DbFilterInfo{}{FilterText := "City = 'Oslo'"}))
                reader:OrderInfo(DBOI_SCOPETOP, DbOrderInfo{}{Result := 7})
                reader:OrderInfo(DBOI_SCOPEBOTTOM, DbOrderInfo{}{Result := 7})
                Assert.True(reader:GoTop())
                Assert.True(reader:BoF .AND. reader:EoF)
                Assert.True(table:PutValue(2, "Oslo"))
                Assert.True(table:GoCold())
                Assert.True(reader:GoTop())
                Assert.Equal(1u, reader:RecNo)

                VAR previous := RuntimeState.Deleted
                TRY
                    RuntimeState.Deleted := TRUE
                    Assert.True(table:Delete())
                    Assert.True(table:GoCold())
                    Assert.True(reader:GoTop())
                    Assert.True(reader:EoF)
                    Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := "doubleid"}))
                    Assert.True(reader:GoTop())
                    Assert.Equal(2u, reader:RecNo)
                    Assert.True(table:Recall())
                    Assert.True(table:GoCold())
                    Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := "byid"}))
                    Assert.True(reader:GoBottom())
                    Assert.Equal(1u, reader:RecNo)
                FINALLY
                    RuntimeState.Deleted := previous
                END TRY

                Assert.True(DbTransactionManager.MakeRddTransactable(table))
                BEGIN USING VAR scope := DbTransactionManager.BeginScope()
                    Assert.True(table:PutValue(2, "Rome"))
                    Assert.True(table:GoCold())
                    Assert.True(reader:GoTop())
                    Assert.True(reader:EoF)
                    IF commit
                        scope:Commit()
                    ENDIF
                END USING
                Assert.True(reader:GoTop())
                Assert.Equal(commit, reader:EoF)
                Assert.Equal(1u, table:RecNo)
            }, driver)
            RETURN

        [Fact];
        PUBLIC METHOD CursorReaderCdxConflicts() AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                VAR reader := OpenCdxReader(table)
                FOREACH VAR area IN <DBFCDX>{table, reader}
                    Assert.False(area:OrderCreate(DbOrderCreateInfo{}{Order := "bycity", Expression := "CITY"}))
                    AssertCursorInUse()
                    Assert.False(area:OrderListAdd(DbOrderInfo{}{BagName := indexName}))
                    AssertCursorInUse()
                    Assert.False(area:OrderListDelete(DbOrderInfo{}{BagName := indexName}))
                    AssertCursorInUse()
                    Assert.False(area:OrderDestroy(DbOrderInfo{}{Order := "byid"}))
                    AssertCursorInUse()
                    Assert.False(area:OrderListRebuild())
                    AssertCursorInUse()
                    FOREACH VAR request IN <DWORD>{DBOI_CUSTOM, DBOI_KEYADD, DBOI_KEYDELETE}
                        Assert.False((LOGIC)area:OrderInfo(request, DbOrderInfo{}{Result := TRUE}))
                        AssertCursorInUse()
                    NEXT
                    Assert.False((LOGIC)area:OrderInfo(DBOI_CUSTOM, DbOrderInfo{}))
                    AssertCdxSeek(area, 7, 1)
                NEXT
                // Clearing the active order keeps the structural bag attached.
                Assert.True(reader:OrderListDelete(DbOrderInfo{}{AllTags := TRUE}))
                Assert.Equal(0, (INT)reader:OrderInfo(DBOI_NUMBER, DbOrderInfo{}))
                Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := "byid"}))
                AssertCdxSeek(table, 7, 1)
                Assert.True(CoreDb.CloseArea())
                Assert.True(table:OrderListRebuild())
                Assert.True(table:OrderDestroy(DbOrderInfo{}{Order := "byid"}))
                Assert.False(File.Exists(indexName))
            })
            RETURN

        [Theory, InlineData("DBFCDX"), InlineData("DBFVFP"), InlineData("temporary")];
        PUBLIC METHOD PhysicalCdxLifetime(driver AS STRING) AS VOID
            WithCdxTable({table, name, indexName =>
                // An independent bag with the same base name must stay on disk.
                VAR independent := driver == "temporary"
                IF independent
                    VAR folder := Directory.CreateDirectory(Path.Combine(Path.GetDirectoryName(name), "other"))
                    indexName := Path.Combine(folder:FullName, Path.GetFileName(indexName))
                ENDIF
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID", BagName := indexName}))
                Assert.True(File.Exists(indexName))
                IF independent
                    Assert.True(table:Flush())
                    table:SetReadOnly(TRUE)
                ENDIF
                RuntimeState.AutoOpen := FALSE
                VAR reader := OpenCdxReader(table)
                AssertCdxSeek(reader, 7, 1)
                Assert.True(RuntimeState.Workareas:CloseArea(reader))
                RuntimeState.AutoOpen := TRUE
                VAR handle := (IntPtr)table:OrderInfo(DBOI_FILEHANDLE, DbOrderInfo{})
                VAR stream := (FileStream)table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{})
                Assert.Same(stream, FGetStream(handle))
                Assert.True(RuntimeState.Workareas:CloseArea(table))
                Assert.False(stream:CanRead)
                Assert.Null(FGetStream(handle))
                Assert.True(File.Exists(indexName))
                Assert.Equal(!independent, File.Exists(name))
                IF !independent
                    Assert.True(CoreDb.UseArea(TRUE, table:GetType(), name, "cities", TRUE, TRUE))
                    VAR reopened := RuntimeState.Workareas:CurrentWorkarea
                    Assert.False(CoreDb.UseCursorAgain(TRUE, reopened, "sharedview"))
                    Assert.True(reopened:OrderListFocus(DbOrderInfo{}{Order := "byid"}))
                    Assert.True(reopened:Seek(DbSeekInfo{}{Value := 7}))
                    Assert.True(reopened:Found)
                    Assert.False(((FileStream)reopened:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{})):CanWrite)
                ENDIF
            }, driver)
            RETURN

        [Fact];
        PUBLIC METHOD PhysicalCdxOpenFailure() AS VOID
            WithCdxTable({table, name, indexName =>
                VAR corrupt := Path.ChangeExtension(name, ".bad.cdx")
                File.WriteAllBytes(corrupt, BYTE[]{0})
                Assert.False(table:OrderListAdd(DbOrderInfo{}{BagName := corrupt}))
                Assert.NotNull(RuntimeState.LastRddError)
                RuntimeState.LastRddError := NULL
                Assert.Equal(0, (INT)table:OrderInfo(DBOI_BAGCOUNT, DbOrderInfo{}))
                File.Delete(corrupt)
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
            })
            RETURN

        [Theory, InlineData("stream"), InlineData("handle"), InlineData("retain")];
        PUBLIC METHOD MemoryCdxFileRequest(request AS STRING) AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                Assert.True(table:Flush())
                Assert.False(File.Exists(name))
                Assert.False(File.Exists(indexName))
                VAR retain := request == "retain"
                VAR ordinal := IIF(request == "stream", DBOI_FILESTREAM, DBOI_FILEHANDLE)
                LOCAL requestFile := { => IIF(retain, table:Info(DbInfo.DBI_ISTEMPORARY, FALSE), ;
                    table:OrderInfo((DWORD)ordinal, DbOrderInfo{})) } AS Func<OBJECT>
                File.WriteAllText(indexName, "occupied")
                Assert.Throws<RddError>({ => requestFile() })
                RuntimeState.LastRddError := NULL
                Assert.Equal("occupied", File.ReadAllText(indexName))
                Assert.True((LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, NULL))
                Assert.True(table:Seek(DbSeekInfo{}{Value := 7}))
                Assert.True(table:Found)
                File.Delete(indexName)
                VAR result := requestFile()
                Assert.True(File.Exists(indexName))
                Assert.Equal(retain, File.Exists(name))
                VAR stream := (FileStream)table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{})
                VAR handle := (IntPtr)table:OrderInfo(DBOI_FILEHANDLE, DbOrderInfo{})
                Assert.Same(stream, FGetStream(handle))
                IF request == "stream"
                    Assert.Same(stream, result)
                ELSEIF !retain
                    Assert.Equal(handle, (IntPtr)result)
                ENDIF
                Assert.True(table:PutValue(1, 8))
                Assert.True(table:Flush())
                Assert.True(CoreDb.CloseArea())
                Assert.False(stream:CanRead)
                Assert.Null(FGetStream(handle))
                Assert.Equal(retain, File.Exists(name))
                Assert.Equal(retain, File.Exists(indexName))
                IF retain
                    Assert.True(CoreDb.UseArea(TRUE, TYPEOF(DBFVFP), name, "cities", FALSE, TRUE))
                    VAR reopened := RuntimeState.Workareas:CurrentWorkarea
                    Assert.True(reopened:OrderListFocus(DbOrderInfo{}{Order := "byid"}))
                    Assert.True(reopened:Seek(DbSeekInfo{}{Value := 7}))
                    Assert.False(reopened:Found)
                    Assert.True(reopened:Seek(DbSeekInfo{}{Value := 8}))
                    Assert.True(reopened:Found)
                ENDIF
            })
            RETURN

        [Theory, InlineData(DbInfo.DBI_FILEHANDLE), InlineData(DbInfo.DBI_FILESTREAM)];
        PUBLIC METHOD MemoryCdxRebuild(request AS DbInfo) AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, 8))
                Assert.True(table:PutValue(2, "Paris"))
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "bycity", Expression := "CITY"}))
                Assert.True(table:OrderListRebuild())
                Assert.True(table:GoTop())
                Assert.Equal(2u, table:RecNo)
                Assert.Equal(2, (INT)table:OrderInfo(DBOI_ORDERCOUNT, DbOrderInfo{}))
                Assert.False(File.Exists(name))
                Assert.False(File.Exists(indexName))
                table:Info((INT)request, NULL)
                Assert.True(File.Exists(name))
                Assert.False(File.Exists(indexName))
                Assert.True(table:OrderListFocus(DbOrderInfo{}{Order := "byid"}))
                Assert.True(table:Seek(DbSeekInfo{}{Value := 7}))
                Assert.True(table:Found)
                Assert.Equal(1u, table:RecNo)
                VAR streams := ((ISchemaStorage)table):SchemaStreams()
                Assert.True(File.Exists(indexName))
                Assert.Equal(2, streams:Count)
                Assert.Same(streams[0], table:Info(DbInfo.DBI_FILESTREAM, NULL))
                Assert.Same(streams[1], table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{}))
                Assert.True(CoreDb.CloseArea())
                Assert.False(File.Exists(name))
                Assert.False(File.Exists(indexName))
            })
            RETURN

        [Theory, InlineData("create"), InlineData("drop"), InlineData("close"), InlineData("replace"), InlineData("reindex"), InlineData("detach"), InlineData("reader")];
        PUBLIC METHOD MemoryCdxPathCollision(operation AS STRING) AS VOID
            WithCdxTable({table, name, indexName =>
                VAR tag := DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}
                IF operation != "create"
                    Assert.True(table:OrderCreate(tag))
                    Assert.False(File.Exists(indexName))
                ENDIF
                File.WriteAllText(indexName, "unrelated")
                IF operation == "create"
                    Assert.Throws<RddError>({ => table:OrderCreate(tag) })
                    Assert.NotNull(RuntimeState.LastRddError)
                    RuntimeState.LastRddError := NULL
                    Assert.Equal(0, (INT)table:OrderInfo(DBOI_BAGCOUNT, DbOrderInfo{}))
                ELSEIF operation == "drop"
                    Assert.True(table:OrderDestroy(DbOrderInfo{}{Order := "byid"}))
                    Assert.Null(table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{}))
                    Assert.Equal(IntPtr.Zero, (IntPtr)table:OrderInfo(DBOI_FILEHANDLE, DbOrderInfo{}))
                ELSEIF operation == "reader"
                    VAR reader := OpenCdxReader(table)
                    Assert.Throws<RddError>({ => reader:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{}) })
                    RuntimeState.LastRddError := NULL
                    AssertCdxSeek(reader, 7, 1)
                    Assert.True(RuntimeState.Workareas:CloseArea(table))
                ELSEIF operation != "close"
                    IF operation == "replace"
                        Assert.Throws<RddError>({ => table:OrderCreate(tag) })
                    ELSEIF operation == "detach"
                        Assert.Throws<RddError>({ => table:OrderListDelete(DbOrderInfo{}{BagName := indexName}) })
                    ELSE
                        Assert.Throws<RddError>({ => table:OrderListRebuild() })
                    ENDIF
                    RuntimeState.LastRddError := NULL
                    Assert.True(table:Seek(DbSeekInfo{}{Value := 7}))
                    Assert.True(table:Found)
                ENDIF
                Assert.True(CoreDb.CloseArea())
                Assert.Equal("unrelated", File.ReadAllText(indexName))
            })
            RETURN

        [Fact];
        PUBLIC METHOD MemoryCdxDetach() AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:GoCold())
                table:SetReadOnly(TRUE)
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                Assert.False(File.Exists(indexName))
                Assert.True(table:OrderListDelete(DbOrderInfo{}{BagName := indexName}))
                Assert.True(File.Exists(indexName))
                Assert.Null(table:Info(DbInfo.DBI_CURSORSTORAGE, NULL))
                Assert.False(CoreDb.UseCursorAgain(TRUE, table, "detachedview"))
                Assert.True(CoreDb.CloseArea())
                Assert.False(File.Exists(indexName))
                Assert.False(File.Exists(name))
            })
            RETURN

        [Fact];
        PUBLIC METHOD MemoryCdxReattach() AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                Assert.True(table:OrderListDelete(DbOrderInfo{}{BagName := indexName}))
                Assert.True(table:OrderListAdd(DbOrderInfo{}{BagName := indexName}))
                Assert.True(table:OrderListDelete(DbOrderInfo{}{AllTags := TRUE}))
                Assert.True(table:OrderListFocus(DbOrderInfo{}{Order := "byid"}))
                Assert.True(table:Seek(DbSeekInfo{}{Value := 7}))
                Assert.True(table:Found)
                Assert.True(table:OrderDestroy(DbOrderInfo{}{Order := "byid"}))
                Assert.False(File.Exists(indexName))
                File.WriteAllText(indexName, "unrelated")
                Assert.True(CoreDb.CloseArea())
                Assert.Equal("unrelated", File.ReadAllText(indexName))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CancelMemoBeforeCommit(refresh AS LOGIC) AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:GoCold())
                VAR first := table:_getMemoBlockNumber(2)
                Assert.True(DbTransactionManager.MakeRddTransactable(table))
                BEGIN USING VAR scope := DbTransactionManager.BeginScope()
                    Assert.True(table:PutValue(2, "discard"))
                    IF refresh
                        Assert.True(table:Refresh())
                    ELSE
                        table:Info(DbInfo.DBI_ROLLBACK, NULL)
                    ENDIF
                    scope:Commit()
                END USING
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(2, "next"))
                Assert.NotEqual(first, table:_getMemoBlockNumber(2))
                Assert.True(table:GoTop())
                Assert.Equal("Rome", (STRING)table:GetValue(2))
            }, "DBFVFP", TRUE)
            RETURN

        [Fact];
        PUBLIC METHOD MemoCleanupRetry() AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:GoCold())
                VAR first := table:_getMemoBlockNumber(2)
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(2, "Lima"))
                Assert.True(table:GoCold())
                VAR second := table:_getMemoBlockNumber(2)
                Assert.True(DbTransactionManager.MakeRddTransactable(table))
                DbTransactionManager.BeginTransaction()
                Assert.True(table:PutValue(2, "Oslo"))
                Assert.True(table:GoTop())
                Assert.True(table:PutValue(2, "Bern"))
                BEGIN USING VAR fault := TransactionFault{"memo.delete", "", 1, 1}
                    Assert.Throws<AggregateException>({ => DbTransactionManager.EndTransaction() })
                END USING
                Assert.True(DbTransactionManager.CleanupPending)
                VAR data := BlobData{}{Data := "live", Length := Int32.MaxValue}
                data:Pointer := Convert.ToInt32(table:Info(DbInfo.BLOB_DIRECT_PUT, data))
                Assert.True(data:Pointer == first .OR. data:Pointer == second)
                DbTransactionManager.RetryCleanup()
                Assert.Equal("live", table:Info(DbInfo.BLOB_DIRECT_GET, data))
                Assert.True(table:GoTop())
                Assert.Equal("Bern", (STRING)table:GetValue(2))
                Assert.True(table:GoBottom())
                Assert.Equal("Oslo", (STRING)table:GetValue(2))
            }, "DBFVFP", TRUE)
            RETURN

        [Theory, InlineData("temporary", TRUE, TRUE), InlineData("temporary", FALSE, FALSE), ;
            InlineData("DBFVFP", TRUE, FALSE), InlineData("DBFVFP", FALSE, TRUE)];
        PUBLIC METHOD TransactionReaders(driver AS STRING, merge AS LOGIC, commit AS LOGIC) AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                VAR reader := OpenCdxReader(table)
                Assert.True(DbTransactionManager.MakeRddTransactable(IIF(merge, table, reader)))
                Assert.True(DbTransactionManager.IsRddTransactable(table))
                Assert.True(DbTransactionManager.IsRddTransactable(reader))
                LOCAL late AS DBFCDX
                BEGIN USING VAR scope := DbTransactionManager.BeginScope()
                    AssertCdxSeek(reader, 7, 1)
                    Assert.Equal("Rome", (STRING)reader:GetValue(2))
                    Assert.Throws<RddError>({ => reader:PutValue(2, "rejected") })
                    RuntimeState.LastRddError := NULL
                    Assert.False(table:OrderListRebuild())
                    AssertCursorInUse()
                    Assert.False(DbTransactionManager.CurrentSession:TryGetParticipant(name, OUT NULL))
                    VAR memoName := Path.ChangeExtension(name, ".fpt")
                    Assert.Equal(driver != "temporary", File.Exists(memoName))
                    Assert.True(table:GoTop())
                    Assert.True(table:PutValue(1, 8))
                    Assert.True(table:PutValue(2, "Paris"))
                    Assert.True(table:GoCold())
                    Assert.True(File.Exists(memoName))
                    Assert.Equal("Paris", (STRING)reader:GetValue(2))
                    AssertCdxSeek(reader, 7, 0)
                    AssertCdxSeek(reader, 8, 1)
                    // Pending edits supersede the staged row until cancelled or rejected.
                    FOREACH VAR cancel IN <LOGIC>{TRUE, FALSE}
                        Assert.True(table:PutValue(1, 9))
                        Assert.True(table:PutValue(2, "pending"))
                        Assert.Equal(9, Convert.ToInt32(reader:GetValue(1)))
                        Assert.Equal("pending", (STRING)reader:GetValue(2))
                        AssertCdxSeek(reader, 9, 0)
                        AssertCdxSeek(reader, 8, 1)
                        Assert.True(table:IsHot)
                        IF cancel
                            table:Info(DbInfo.DBI_ROLLBACK, NULL)
                        ELSE
                            table:SetReadOnly(TRUE)
                            TRY
                                Assert.Throws<RddError>({ => table:GoCold() })
                            FINALLY
                                table:SetReadOnly(FALSE)
                                RuntimeState.LastRddError := NULL
                            END TRY
                        ENDIF
                        Assert.Equal(8, Convert.ToInt32(reader:GetValue(1)))
                        Assert.Equal("Paris", (STRING)reader:GetValue(2))
                    NEXT
                    Assert.True(table:Delete())
                    Assert.True(table:GoCold())
                    Assert.True(reader:Deleted)
                    Assert.True(table:Recall())
                    Assert.True(table:GoCold())
                    Assert.False(reader:Deleted)
                    BEGIN USING VAR inner := DbTransactionManager.BeginScope()
                        Assert.True(table:PutValue(1, 9))
                        Assert.True(table:PutValue(2, "Riga"))
                        Assert.True(table:Append(TRUE))
                        Assert.True(table:PutValue(1, 10))
                        Assert.True(table:PutValue(2, "Oslo"))
                        Assert.True(table:GoCold())
                        Assert.Equal(2u, reader:RecCount)
                        AssertCdxSeek(reader, 9, 1)
                        late := OpenCdxReader(reader, "lateview")
                        Assert.Equal(2u, late:RecCount)
                        AssertCdxSeek(late, 10, 2)
                        Assert.Equal("Oslo", (STRING)late:GetValue(2))
                        IF merge
                            inner:Commit()
                        ENDIF
                    END USING
                    Assert.Equal(!merge, late:EoF)
                    Assert.Equal((DWORD)IIF(merge, 2, 1), late:RecCount)
                    Assert.Equal(IIF(merge, "Riga", "Paris"), (STRING)reader:GetValue(2))
                    AssertCdxSeek(reader, (INT)IIF(merge, 9, 8), 1)
                    IF commit
                        scope:Commit()
                    ENDIF
                END USING
                FOREACH VAR area IN <DBFCDX>{reader, late}
                    Assert.Equal((DWORD)IIF(commit .AND. merge, 2, 1), area:RecCount)
                    AssertCdxSeek(area, 10, (DWORD)IIF(commit .AND. merge, 2, 0))
                    AssertCdxSeek(area, (INT)IIF(commit, IIF(merge, 9, 8), 7), 1)
                    Assert.Equal(IIF(commit, IIF(merge, "Riga", "Paris"), "Rome"), (STRING)area:GetValue(2))
                NEXT
            }, driver, TRUE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TemporaryCdxTransaction(commit AS LOGIC) AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                Assert.True(DbTransactionManager.MakeRddTransactable(table))
                Assert.True(CoreDb.UseCursorAgain(TRUE, table, "transactionview"))
                Assert.True(CoreDb.CloseArea())
                BEGIN USING VAR scope := DbTransactionManager.BeginScope()
                    Assert.False(File.Exists(indexName))
                    Assert.True(table:OrderListRebuild())
                    Assert.True(File.Exists(indexName))
                    Assert.True(File.Exists(name))
                    Assert.True(table:GoTop())
                    Assert.True(table:PutValue(1, 9))
                    Assert.True(table:GoCold())
                    IF commit
                        scope:Commit()
                    ENDIF
                END USING
                Assert.True(table:Seek(DbSeekInfo{}{Value := 7}))
                Assert.Equal(!commit, table:Found)
                Assert.True(table:Seek(DbSeekInfo{}{Value := 9}))
                Assert.Equal(commit, table:Found)
                Assert.True(RuntimeState.Workareas:CloseArea(table))
                Assert.False(File.Exists(name))
                Assert.False(File.Exists(indexName))
            })
            RETURN

        [Fact];
        PUBLIC METHOD CursorReaderCdxSpill() AS VOID
            WithCdxTable({table, name, indexName =>
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "bycity", Expression := "CITY"}))
                VAR extra := CreateIndependentCdx(table, name)
                VAR reader := OpenCdxReader(table, "spillreader", "bycity")
                AssertCdxSeek(reader, "Rome", 1)
                Assert.False(File.Exists(indexName))
                FOR LOCAL n := 2 AS INT TO 6600
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, n))
                    Assert.True(table:PutValue(2, n:ToString("D5"):PadRight(140, c'x')))
                NEXT
                Assert.True(table:Flush())
                Assert.True(File.Exists(indexName))
                Assert.False(File.Exists(name))
                Assert.True(reader:Skip(-1))
                Assert.Equal(6600u, reader:RecNo)
                Assert.True(RuntimeState.Workareas:CloseArea(table))
                Assert.True(File.Exists(indexName))
                Assert.True(reader:GoTop())
                Assert.Equal(2u, reader:RecNo)
                Assert.True(reader:OrderListFocus(DbOrderInfo{}{Order := 2}))
                AssertCdxSeek(reader, 13200, 6600)
                Assert.True(CoreDb.CloseArea())
                Assert.False(File.Exists(indexName))
                Assert.True(File.Exists(extra))
            })
            RETURN

        [Fact];
        PUBLIC METHOD MemoryCdxSpill() AS VOID
            WithCdxTable({table, name, indexName =>
                // At most three 140-byte keys per leaf even after prefix compression.
                // 6,600 rows still fit in the DBF, while the leaves alone exceed 1 MiB.
                LOCAL key := { n => n:ToString("D5"):PadRight(140, c'x') } AS Func<INT, STRING>
                FOR LOCAL n := 2 AS INT TO 6600
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(2, key(n)))
                NEXT
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                File.WriteAllText(indexName, "occupied")
                VAR byCity := DbOrderCreateInfo{}{Order := "bycity", Expression := "CITY"}
                Assert.Throws<RddError>({ => table:OrderCreate(byCity) })
                RuntimeState.LastRddError := NULL
                Assert.Equal("occupied", File.ReadAllText(indexName))
                Assert.Equal(1, (INT)table:OrderInfo(DBOI_ORDERCOUNT, DbOrderInfo{}))
                Assert.True(table:Seek(DbSeekInfo{}{Value := 7}))
                Assert.True(table:Found)
                File.Delete(indexName)
                Assert.True(table:OrderCreate(byCity))
                Assert.True(File.Exists(indexName))
                Assert.False(File.Exists(name))
                Assert.True(((FileStream)table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{})):Length > 1024 * 1024)
                VAR seek := DbSeekInfo{}{Value := key(3300)}
                Assert.True(table:Seek(seek))
                Assert.True(table:Found)
                Assert.Equal(3300u, table:RecNo)
                Assert.True(table:PutValue(2, "London"))
                Assert.True(table:Flush())
                Assert.True(table:Seek(seek))
                Assert.False(table:Found)
                Assert.True(table:Seek(DbSeekInfo{}{Value := "London"}))
                Assert.True(table:Found)
                Assert.Equal(3300u, table:RecNo)
                Assert.False(File.Exists(name))
                Assert.True(CoreDb.CloseArea())
                Assert.False(File.Exists(indexName))
            })
            RETURN

        // The last in-memory row leaves room for exactly the EOF byte in the first
        // case. In the second the next record fits, but its EOF byte does not.
        [Theory, InlineData(196, 5215, TRUE), InlineData(99, 10078, FALSE)];
        PUBLIC METHOD MemoryCursorSpill(width AS INT, rows AS INT, exact AS LOGIC) AS VOID
            WithMemoryCursor({table, name =>
                VAR header := Convert.ToInt32(table:Info(DbInfo.DBI_GETHEADERSIZE, NULL))
                VAR size := Convert.ToInt32(table:Info(DbInfo.DBI_GETRECSIZE, NULL))
                Assert.Equal(1024 * 1024, header + rows * size + IIF(exact, 1, size))
                FOR LOCAL n := 1 AS INT TO rows
                    Assert.True(table:Append(TRUE))
                NEXT
                Assert.True(table:Flush())
                VAR previous := SetMacroCompiler(TYPEOF(XSharp.Runtime.MacroCompiler))
                TRY
                    Assert.True(table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}))
                FINALLY
                    SetMacroCompiler(previous)
                END TRY
                VAR indexName := Path.ChangeExtension(name, ".cdx")
                Assert.False(File.Exists(indexName))
                Assert.False(File.Exists(name))
                File.WriteAllText(name, "occupied")
                Assert.Throws<RddError>({ => table:Append(TRUE) })
                RuntimeState.LastRddError := NULL
                Assert.Equal("occupied", File.ReadAllText(name))
                Assert.Equal((DWORD)rows, table:RecCount)
                Assert.Equal(rows + 1, (INT)table:FieldInfo(1, DbFieldInfo.DBS_COUNTER, NULL))
                VAR seek := DbSeekInfo{}{Value := rows + 1}
                Assert.True(table:Seek(seek))
                Assert.False(table:Found)
                File.Delete(name)
                Assert.True(table:Append(TRUE))
                Assert.True(File.Exists(name))
                Assert.True(table:Flush())
                Assert.False(File.Exists(indexName))
                Assert.True(table:Seek(seek))
                Assert.True(table:Found)
                Assert.Equal(rows + 1, (INT)table:GetValue(1))
                Assert.True(table:GoTop())
                Assert.Equal(1, (INT)table:GetValue(1))
                Assert.True(CoreDb.CloseArea())
                Assert.False(File.Exists(name))
                Assert.False(File.Exists(indexName))
            }, width)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD MemoryCursorTransaction(commit AS LOGIC) AS VOID
            WithMemoryCursor({table, name =>
                Assert.True(DbTransactionManager.MakeRddTransactable(table))
                BEGIN USING VAR scope := DbTransactionManager.BeginScope()
                    Assert.True(CoreDb.UseCursorAgain(TRUE, table, "emptyview"))
                    VAR reader := RuntimeState.Workareas:CurrentWorkarea
                    Assert.True(reader:EoF)
                    Assert.False(File.Exists(name))
                    File.WriteAllText(name, "occupied")
                    Assert.Throws<RddError>({ => table:Append(TRUE) })
                    RuntimeState.LastRddError := NULL
                    Assert.Equal(0u, table:RecCount)
                    Assert.Equal(0u, reader:RecCount)
                    Assert.Equal("occupied", File.ReadAllText(name))
                    File.Delete(name)
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(2, "Paris"))
                    Assert.True(reader:GoTop())
                    Assert.Equal("Paris", ((STRING)reader:GetValue(2)):Trim())
                    Assert.True(File.Exists(name))
                    IF commit
                        scope:Commit()
                    ENDIF
                END USING
                Assert.Equal((DWORD)IIF(commit, 1, 0), table:RecCount)
                Assert.Equal(table:RecCount, RuntimeState.Workareas:CurrentWorkarea:RecCount)
                Assert.True(CoreDb.CloseArea())
                Assert.True(RuntimeState.Workareas:CloseArea(table))
                Assert.False(File.Exists(name))
            })
            RETURN

        // The FPT has a 1 KiB header and an eight-byte token per memo. With 100-byte
        // blocks the next token and its value fit, but the padding crosses the limit.
        [Theory, InlineData(64, 1024, 1048576), InlineData(100, 1100, 1048500)];
        PUBLIC METHOD MemoryMemoSpill(blockSize AS INT, firstOffset AS INT, nextOffset AS INT) AS VOID
            VAR previous := RuntimeState.MemoBlockSize
            VAR extension := RuntimeState.SetValue(Set.MemoExt, ".custom")
            TRY
                RuntimeState.MemoBlockSize := (WORD)blockSize
                WithTemporaryCursor({table, name =>
                    VAR memoName := Path.ChangeExtension(name, ".custom")
                    VAR original := String{c'x', nextOffset - firstOffset - 8}
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, original))
                    Assert.True(table:Flush())
                    Assert.True(CoreDb.UseCursorAgain(TRUE, table, "spillreader"))
                    VAR reader := RuntimeState.Workareas:CurrentWorkarea
                    Assert.Equal(memoName, (STRING)reader:Info(DbInfo.DBI_MEMOPATH, NULL))
                    Assert.False(File.Exists(memoName))
                    File.WriteAllText(memoName, "occupied")
                    Assert.Throws<RddError>({ => table:PutValue(1, "new") })
                    Assert.NotNull(RuntimeState.LastRddError)
                    RuntimeState.LastRddError := NULL
                    Assert.Equal("occupied", File.ReadAllText(memoName))
                    Assert.Equal(firstOffset, table:_getMemoBlockNumber(1) * blockSize)
                    Assert.Equal(original, (STRING)reader:GetValue(1))
                    File.Delete(memoName)
                    Assert.True(table:PutValue(1, "new"))
                    Assert.Equal(nextOffset, table:_getMemoBlockNumber(1) * blockSize)
                    Assert.True(File.Exists(memoName))
                    Assert.False(File.Exists(name))
                    Assert.Equal("new", (STRING)reader:GetValue(1))
                    VAR stream := (FileStream)reader:Info(DbInfo.DBI_MEMOSTREAM, NULL)
                    Assert.Equal((INT64)nextOffset + blockSize, stream:Length)
                    Assert.Same(stream, FGetStream((IntPtr)table:Info(DbInfo.DBI_MEMOHANDLE, NULL)))
                    Assert.True(table:Refresh())
                    Assert.Equal(original, (STRING)reader:GetValue(1))
                    Assert.True(CoreDb.CloseArea())
                    Assert.True(RuntimeState.Workareas:CloseArea(table))
                    Assert.False(File.Exists(memoName))
                })
            FINALLY
                RuntimeState.MemoBlockSize := previous
                RuntimeState.SetValue(Set.MemoExt, extension)
            END TRY
            RETURN

        [Theory, InlineData(TRUE, FALSE), InlineData(FALSE, FALSE), InlineData(FALSE, TRUE)];
        PUBLIC METHOD MemoryMemoDetach(reopen AS LOGIC, persisted AS LOGIC) AS VOID
            WithTemporaryCursor({table, name =>
                VAR memoName := Path.ChangeExtension(name, ".fpt")
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, "original"))
                Assert.True(table:Flush())
                Assert.Throws<RddError>({ => table:CreateMemFile(table:OpenInfo) })
                RuntimeState.LastRddError := NULL
                Assert.Throws<RddError>({ => table:OpenMemFile(table:OpenInfo) })
                RuntimeState.LastRddError := NULL
                Assert.False(File.Exists(memoName))
                IF persisted
                    Assert.NotNull(table:Info(DbInfo.DBI_MEMOSTREAM, NULL))
                ELSE
                    File.WriteAllText(memoName, "occupied")
                    Assert.Throws<RddError>({ => table:CloseMemFile() })
                    RuntimeState.LastRddError := NULL
                    Assert.Equal("original", (STRING)table:GetValue(1))
                    Assert.Equal("occupied", File.ReadAllText(memoName))
                    File.Delete(memoName)
                ENDIF
                Assert.True(table:CloseMemFile())
                Assert.False(table:CloseMemFile())
                Assert.True(File.Exists(memoName))
                Assert.False(File.Exists(name))
                Assert.Equal(IntPtr.Zero, (IntPtr)table:Info(DbInfo.DBI_MEMOHANDLE, NULL))
                IF reopen
                    Assert.True(table:OpenMemFile(table:OpenInfo))
                    Assert.Equal("original", (STRING)table:GetValue(1))
                ENDIF
                Assert.True(CoreDb.CloseArea())
                Assert.False(File.Exists(memoName))
            })
            RETURN

        [Fact];
        PUBLIC METHOD PhysicalMemoDetachAfterFailedReopen() AS VOID
            WithCdxTable({table, name, indexName =>
                VAR memoName := Path.ChangeExtension(name, ".fpt")
                Assert.True(table:Flush())
                table:Info(DbInfo.DBI_ISTEMPORARY, TRUE)
                Assert.True(table:CloseMemFile())
                BEGIN USING VAR blocked := FileStream{memoName, FileMode.Open, FileAccess.Read, FileShare.None}
                    Assert.Throws<RddError>({ => table:OpenMemFile(table:OpenInfo) })
                END USING
                RuntimeState.LastRddError := NULL
                Assert.True(CoreDb.CloseArea())
                Assert.False(File.Exists(memoName))
            }, "DBFVFP", TRUE)
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD PhysicalMemoDetach(markBefore AS LOGIC, deleteOnClose AS LOGIC) AS VOID
            WithCdxTable({table, name, indexName =>
                VAR memoName := Path.ChangeExtension(name, ".fpt")
                Assert.True(table:Flush())
                table:Info(DbInfo.DBI_ISTEMPORARY, markBefore)
                Assert.True(table:CloseMemFile())
                Assert.False(table:CloseMemFile())
                Assert.True(File.Exists(memoName))
                table:Info(DbInfo.DBI_ISTEMPORARY, deleteOnClose)
                Assert.True(CoreDb.CloseArea())
                Assert.Equal(!deleteOnClose, File.Exists(name))
                Assert.Equal(!deleteOnClose, File.Exists(memoName))
            }, "DBFVFP", TRUE)
            RETURN

        [Fact];
        PUBLIC METHOD MemoryMemoIndexCollision() AS VOID
            VAR extension := RuntimeState.SetValue(Set.MemoExt, ".cdx")
            TRY
                WithTemporaryCursor({table, name =>
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, "saved"))
                    Assert.Throws<RddError>({ => table:OrderCreate(DbOrderCreateInfo{}{Order := "byid", Expression := "ID"}) })
                    RuntimeState.LastRddError := NULL
                    Assert.Equal(0, (INT)table:OrderInfo(DBOI_BAGCOUNT, DbOrderInfo{}))
                    Assert.False(File.Exists(Path.ChangeExtension(name, ".cdx")))
                    Assert.Equal("saved", (STRING)table:GetValue(1))
                }, <RddFieldInfo>{RddFieldInfo{"Notes", "M", 4, 0}, RddFieldInfo{"ID", "I", 4, 0}})
            FINALLY
                RuntimeState.SetValue(Set.MemoExt, extension)
            END TRY
            RETURN

        [Fact];
        PUBLIC METHOD MemoryMemoEditsAndClose() AS VOID
            WithTemporaryCursor({table, name =>
                VAR memoName := Path.ChangeExtension(name, ".fpt")
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, "discard"))
                Assert.True(table:Delete())
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, "keep"))
                Assert.True(table:Pack())
                Assert.True(table:GoTop())
                Assert.Equal("keep", (STRING)table:GetValue(1))
                Assert.True(table:Zap())
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, "after zap"))
                Assert.True(table:Flush())
                Assert.False(File.Exists(name))
                Assert.False(File.Exists(memoName))
                File.WriteAllText(memoName, "unrelated")
                Assert.False(CoreDb.FieldPut(1, String{c'y', 1024 * 1024}))
                Assert.NotNull(RuntimeState.LastRddError)
                RuntimeState.LastRddError := NULL
                Assert.Equal("after zap", (STRING)table:GetValue(1))
                Assert.Throws<RddError>({ => table:Info(DbInfo.DBI_ISTEMPORARY, FALSE) })
                RuntimeState.LastRddError := NULL
                Assert.True((LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, NULL))
                Assert.True(CoreDb.CloseArea())
                Assert.False(File.Exists(name))
                Assert.Equal("unrelated", File.ReadAllText(memoName))
            })
            RETURN

        [Theory, InlineData("G", FALSE), InlineData("P", TRUE), InlineData("mixed", FALSE), InlineData("mixed", TRUE)];
        PUBLIC METHOD MemoryMemoCreateCollision(fieldType AS STRING, directoryExists AS LOGIC) AS VOID
            WithRddDirectory({dir =>
                VAR info := DbOpenInfo{Path.Combine(dir, "binary.dbf"), "binary", 1, FALSE, FALSE}
                info:CreateTemporary := TRUE
                VAR memoName := Path.ChangeExtension(info:FullName, ".fpt")
                IF directoryExists
                    Directory.CreateDirectory(memoName)
                ELSE
                    File.WriteAllText(memoName, "unrelated")
                ENDIF
                USING VAR table := DBFVFP{}
                VAR fields := IIF(fieldType == "mixed", ;
                    <RddFieldInfo>{RddFieldInfo{"Notes", "M", 4, 0}, RddFieldInfo{"Content", "W", 4, 0}}, ;
                    <RddFieldInfo>{RddFieldInfo{"Content", fieldType, 4, 0}})
                table:SetFieldExtent(fields:Length)
                table:CreateFields(fields)
                Assert.Throws<RddError>({ => table:Create(info) })
                RuntimeState.LastRddError := NULL
                Assert.False(table:Exclusive)
                Assert.False(File.Exists(info:FullName))
                IF directoryExists
                    Assert.True(Directory.Exists(memoName))
                ELSE
                    Assert.Equal("unrelated", File.ReadAllText(memoName))
                ENDIF
            })
            RETURN

        [Fact];
        PUBLIC METHOD FailedTemporaryCreateDoesNotClaimExistingFiles() AS VOID
            WithRddDirectory({dir =>
                VAR fileName := Path.Combine(dir, "occupied.dbf")
                VAR indexName := Path.ChangeExtension(fileName, ".cdx")
                File.WriteAllText(fileName, "original")
                File.WriteAllText(indexName, "unrelated")
                VAR info := DbOpenInfo{fileName, "occupied", 1, FALSE, FALSE}
                info:CreateTemporary := TRUE
                VAR table := DBFVFP{}
                TRY
                    table:SetFieldExtent(1)
                    table:CreateFields(<RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}})
                    BEGIN USING VAR guard := FileStream{fileName, FileMode.Open, FileAccess.Read, FileShare.None}
                        Assert.Throws<RddError>({ => table:Create(info) })
                    END USING
                    RuntimeState.LastRddError := NULL
                    Assert.Throws<RddError>({ => table:Create(info) })
                    Assert.False((LOGIC)table:Info(DbInfo.DBI_ISTEMPORARY, NULL))
                    Assert.False(table:Exclusive)
                    Assert.Equal(F_ERROR, (IntPtr)table:Info(DbInfo.DBI_FILEHANDLE, NULL))
                FINALLY
                    table:Close()
                END TRY
                Assert.Equal("original", File.ReadAllText(fileName))
                Assert.Equal("unrelated", File.ReadAllText(indexName))
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD FailedInitializationReleasesFile(creating AS LOGIC) AS VOID
            WithRddDirectory({dir =>
                VAR fileName := Path.Combine(dir, "broken.dbf")
                VAR info := DbOpenInfo{fileName, "broken", 1, FALSE, FALSE}
                VAR table := DBFCDX{}
                TRY
                    IF creating
                        // Force memo creation to fail after the DBF handle was acquired.
                        Directory.CreateDirectory(Path.ChangeExtension(fileName, ".fpt"))
                        table:SetFieldExtent(1)
                        table:CreateFields(<RddFieldInfo>{RddFieldInfo{"Notes", "M", 10, 0}})
                        Assert.Throws<RddError>({ => table:Create(info) })
                    ELSE
                        File.WriteAllBytes(fileName, <BYTE>{3, 1})
                        Assert.Throws<RddError>({ => table:Open(info) })
                    ENDIF
                    Assert.False(table:Exclusive)
                    Assert.Null(table:Info(DbInfo.DBI_FILESTREAM, NULL))
                    Assert.Equal(F_ERROR, (IntPtr)table:Info(DbInfo.DBI_FILEHANDLE, NULL))
                    USING VAR probe := FileStream{fileName, FileMode.Open, FileAccess.ReadWrite, FileShare.None}
                    IF !creating
                        Assert.Equal(2L, probe:Length)
                    ENDIF
                FINALLY
                    table:Close()
                END TRY
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD RejectLegacyBacklink(shortVfp AS LOGIC) AS VOID
            WithRddDirectory({dir =>
                VAR fileName := Path.Combine(dir, "legacy.dbf")
                VAR legacy := DBFCDX{}
                TRY
                    legacy:SetFieldExtent(1)
                    legacy:CreateFields(<RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}})
                    Assert.True(legacy:Create(DbOpenInfo{fileName, "legacy", 1, FALSE, FALSE}))
                    FOR LOCAL n := 1 AS INT TO 25
                        Assert.True(legacy:Append(TRUE))
                        Assert.True(legacy:PutValue(1, "record" + n:ToString()))
                    NEXT
                FINALLY
                    legacy:Close()
                END TRY
                VAR original := File.ReadAllBytes(fileName)
                VAR table := DBFVFP{}
                VAR info := DbOpenInfo{fileName, "legacy", 1, FALSE, FALSE}
                TRY
                    IF shortVfp
                        // A VFP signature and a long file cannot substitute for header space.
                        original[1] := 0x30
                        File.WriteAllBytes(fileName, original)
                        Assert.Throws<RddError>({ => table:Open(info) })
                    ELSE
                        Assert.True(table:Open(info))
                        Assert.Throws<RddError>({ => table:WriteBacklink("sales.dbc") })
                        Assert.Throws<RddError>({ => table:ClearBacklink() })
                    ENDIF
                FINALLY
                    table:Close()
                END TRY
                Assert.Equal(original, File.ReadAllBytes(fileName))
            })
            RETURN

        [Fact];
        PUBLIC METHOD BacklinkValidation() AS VOID
            WithRddDirectory({dir =>
                VAR fileName := Path.Combine(dir, "native.dbf")
                VAR table := DBFVFP{}
                TRY
                    table:SetFieldExtent(1)
                    table:CreateFields(<RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}})
                    Assert.True(table:Create(DbOpenInfo{fileName, "native", 1, FALSE, FALSE}), "create")
                    table:WriteBacklink("sales.dbc")
                    VAR owner := Path.Combine(dir, "sales.dbc")
                    Assert.Equal(owner, table:CatalogName)
                    Assert.Throws<RddError>({ => table:WriteBacklink(String{(CHAR)65, 262}) })
                    Assert.Throws<RddError>({ => table:WriteBacklink(e"test\0.dbc") })
                    Assert.Equal(owner, table:CatalogName)
                    VAR apply := table:PrepareBacklink("", OUT VAR restore)
                    apply()
                    Assert.Empty(table:CatalogName)
                    restore()
                    Assert.Equal(owner, table:CatalogName)
                    table:ClearBacklink()
                    RuntimeState.LastRddError := NULL
                    Assert.True(table:Close(), "close")
                    table := DBFVFP{}
                    Assert.True(table:Open(DbOpenInfo{fileName, "native", 1, FALSE, TRUE}), "open")
                    Assert.Throws<RddError>({ => restore() })
                    Assert.Throws<RddError>({ => table:WriteBacklink("readonly.dbc") })
                    Assert.Empty(table:CatalogName)
                FINALLY
                    table:Close()
                END TRY
            })
            RETURN

        [Fact];
        PUBLIC METHOD ValidatedAppend() AS VOID
            WithRddDirectory({dir =>
                VAR table := DBFVFP{}
                TRY
                    table:SetFieldExtent(2)
                    table:CreateFields(<RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}, RddFieldInfo{"Qty", "I", 4, 0}})
                    Assert.True(table:Create(DbOpenInfo{Path.Combine(dir, "staged.dbf"), "staged", 1, FALSE, FALSE}))
                    LOCAL staged := table AS IVfpValidatedAppend
                    Assert.False(staged:AppendValidatedValues({ pos => TRUE }, { pos =>
                        IF pos == 2
                            VAR failure := Error{"Rejected quantity"}
                            failure:SubCode := 9u
                            THROW failure
                        ENDIF
                        RETURN "rejected"
                    }))
                    Assert.Equal(0u, table:RecCount)
                    Assert.Equal(9u, ((Error)RuntimeState.LastRddError):SubCode)
                    Assert.True(staged:AppendValidatedValues({ pos => pos == 2 }, { pos => pos * 3 }))
                    Assert.Equal("", ((STRING)table:GetValue(1)):Trim())
                    Assert.Equal(6, (INT)table:GetValue(2))
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, "direct"))
                    Assert.Equal(0, (INT)table:GetValue(2))
                    Assert.Equal(2u, table:RecCount)
                FINALLY
                    table:Close()
                END TRY
            })
            RETURN

        [Fact];
        PUBLIC METHOD CheckedReadDenial() AS VOID
            WithRddDirectory({dir =>
                VAR fileName := Path.Combine(dir, "checked.dbf")
                VAR table := DBFVFP{}
                TRY
                    table:SetFieldExtent(1)
                    table:CreateFields(<RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}})
                    Assert.True(table:Create(DbOpenInfo{fileName, "checked", 1, FALSE, FALSE}))
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:Close())
                    table := DBFVFP{}
                    Assert.True(table:Open(DbOpenInfo{fileName, "checked", 1, TRUE, FALSE}))
                    USING VAR probe := FileStream{fileName, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                    LOCAL offset := 281474976710656L AS INT64
                    probe:Lock(offset, 1)
                    TRY
                        Assert.Equal(0u, table:RecCount)
                        BEGIN USING VAR guard := DbStatementReads.BeginCheckedReads()
                            Assert.Throws<RddError>({ => Assert.Equal(1u, table:RecCount) })
                            Assert.Throws<RddError>({ => Assert.False(table:Deleted) })
                            Assert.Throws<RddError>({ => table:GetValue(1) })
                            Assert.Throws<RddError>({ => table:GoTo(1) })
                        END USING
                        Assert.False(table:GoTo(1))
                    FINALLY
                        probe:Unlock(offset, 1)
                    END TRY
                    Assert.Equal(1u, table:RecCount)
                FINALLY
                    table:Close()
                END TRY
            })
            RETURN

        [Theory, InlineData(850, 2), InlineData(1252, 3), InlineData(0, 0)];
        PUBLIC METHOD ExplicitCodePage(codePage AS INT, marker AS INT) AS VOID
            WithRddDirectory({dir =>
                VAR fileName := Path.Combine(dir, "encoded.dbf")
                VAR info := DbOpenInfo{fileName, "encoded", 1, FALSE, FALSE}
                info:CreateCodePage := codePage
                VAR table := DBFVFP{}
                TRY
                    table:SetFieldExtent(1)
                    table:CreateFields(<RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}})
                    Assert.True(table:Create(info))
                    Assert.Equal(codePage, (INT)table:Info(DbInfo.DBI_CODEPAGE, NULL))
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, "café"))
                    Assert.True(table:Flush())
                FINALLY
                    table:Close()
                END TRY
                VAR bytes := File.ReadAllBytes(fileName)
                Assert.Equal(marker, (INT)bytes[30])
                IF codePage != 0
                    VAR start := BitConverter.ToUInt16(bytes, 8)
                    Assert.Equal(IIF(codePage == 850, 130, 233), (INT)bytes[start + 5])
                ENDIF
            })
            RETURN

        [Fact];
        PUBLIC METHOD DbtTerminator() AS VOID
            WithRddDirectory({dir =>
                USING VAR table := DBFNTX{}
                table:SetFieldExtent(1)
                table:CreateFields(<RddFieldInfo>{RddFieldInfo{"Notes", "M", 10, 0}})
                Assert.True(table:Create(DbOpenInfo{Path.Combine(dir, "text.dbf"), "texts", 1, FALSE, FALSE}))
                TRY
                    Assert.True(table:Append(TRUE))
                    VAR bytes := <BYTE>{65,26,66}
                    Assert.True(table:PutValue(1, bytes))
                    Assert.Equal("A", (STRING)table:GetValue(1))
                    BEGIN USING VAR scope := DbStatementReads.BeginCheckedReads()
                        Assert.Throws<RddError>({ => table:PutValue(1, bytes) })
                        RuntimeState.LastRddError := NULL
                        Assert.Equal("A", (STRING)table:GetValue(1))
                        Assert.True(table:PutValue(1, "safe"))
                    END USING
                    Assert.Equal("safe", (STRING)table:GetValue(1))
                FINALLY
                    table:Close()
                END TRY
            })
            RETURN

        PRIVATE STATIC METHOD WhileMemoLocked(path AS STRING, operation AS Action) AS VOID
            USING VAR blocker := FileStream{path, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
            blocker:Lock(0, 1)
            VAR release := System.Threading.Thread{System.Threading.ThreadStart{ { =>
                System.Threading.Thread.Sleep(300)
                blocker:Unlock(0, 1)
            }}}
            release:Start()
            TRY
                operation()
            FINALLY
                Assert.True(release:Join(5000))
            END TRY
            RETURN

        [Theory, InlineData("DBFCDX"), InlineData("DBFFPT"), InlineData("DBFMEMO"), InlineData("DBFBLOB")];
        PUBLIC METHOD ClassicMemoContention(driver AS STRING) AS VOID
            WithRddDirectory({dir =>
                VAR blob := driver == "DBFBLOB"
                VAR name := Path.Combine(dir, IIF(blob, "test.dbv", "test.dbf"))
                VAR memoPath := Path.ChangeExtension(name, IIF(blob .OR. driver == "DBFMEMO", ".dbv", ".fpt"))
                USING VAR creator := IIF(blob, (Workarea)DBFBLOB{}, (Workarea)NewTable(driver))
                creator:SetFieldExtent(1)
                creator:CreateFields(<RddFieldInfo>{RddFieldInfo{"Notes", "M", 10, 0}})
                Assert.True(creator:Create(DbOpenInfo{name, "test", 1, FALSE, FALSE}))
                Assert.True(creator:Close())
                USING VAR table := IIF(blob, (Workarea)DBFBLOB{}, (Workarea)NewTable(driver))
                VAR tries := RuntimeState.LockTries
                TRY
                    RuntimeState.LockTries := 1
                    WhileMemoLocked(memoPath, { => Assert.True(table:Open(DbOpenInfo{name, "test", 1, TRUE, FALSE})) })
                    IF !blob
                        Assert.True(table:Append(TRUE))
                        WhileMemoLocked(memoPath, { => Assert.True(table:PutValue(1, "original")) })
                        Assert.True(table:Flush())
                        Assert.Equal("original", (STRING)table:GetValue(1))
                    ENDIF
                    VAR data := BlobData{}{Data := "first", Length := Int32.MaxValue}
                    WhileMemoLocked(memoPath, { =>
                        data:Pointer := Convert.ToInt32(table:Info(DbInfo.BLOB_DIRECT_PUT, data))
                        Assert.True(data:Pointer > 0)
                    })
                    data:Data := String{'a', 2050}
                    data:Pointer := Convert.ToInt32(table:Info(DbInfo.BLOB_DIRECT_PUT, data))
                    Assert.True(data:Pointer > 0)
                    Assert.Equal(data:Data, table:Info(DbInfo.BLOB_DIRECT_GET, data))
                FINALLY
                    RuntimeState.LockTries := tries
                    table:Close()
                END TRY
            })
            RETURN

        [Theory, InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP")];
        PUBLIC METHOD MemoWriteRetry(driver AS STRING) AS VOID
            WithRddDirectory({dir =>
                VAR fileName := Path.Combine(dir, "retry.dbf")
                USING VAR table := NewTable(driver)
                table:SetFieldExtent(1)
                table:CreateFields(<RddFieldInfo>{RddFieldInfo{"Notes", "M", IIF(driver == "DBFVFP", 4, 10), 0}})
                Assert.True(table:Create(DbOpenInfo{fileName, "retry", 1, FALSE, FALSE}))
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, "original"))
                Assert.True(table:Close())
                USING VAR sharedTable := NewTable(driver)
                Assert.True(sharedTable:Open(DbOpenInfo{fileName, "retry", 1, TRUE, FALSE}))
                Assert.True(sharedTable:GoTop())
                VAR recordLock := DbLockInfo{}
                recordLock:@@Method := DbLockInfo.LockMethod.Exclusive
                Assert.True(sharedTable:Lock(REF recordLock))
                VAR memo := (FileStream)sharedTable:Info(DbInfo.DBI_MEMOSTREAM, NULL)
                USING VAR blocker := FileStream{memo:Name, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                VAR tries := RuntimeState.LockTries
                VAR payload := String{'a', 2050}
                TRY
                    RuntimeState.LockTries := 2
                    // Deny the append while leaving the header readable and lockable.
                    VAR start := memo:Length
                    blocker:Lock(start, 8192)
                    TRY
                        Assert.Throws<RddError>({ => sharedTable:PutValue(1, payload) })
                    FINALLY
                        blocker:Unlock(start, 8192)
                    END TRY
                    RuntimeState.LastRddError := NULL
                    Assert.Equal("original", (STRING)sharedTable:GetValue(1))
                    IF driver != "DBFNTX"
                        // Checked operations and DBFVFP retain bounded retries.
                        USING VAR scope := IIF(driver == "DBFVFP", NULL, DbStatementReads.BeginCheckedReads())
                        WhileMemoLocked(memo:Name, { =>
                            VAR failure := Assert.Throws<RddError>({ => sharedTable:PutValue(1, payload) })
                            Assert.Equal((DWORD)Gencode.EG_LOCK_TIMEOUT, failure:GenCode)
                        })
                        RuntimeState.LastRddError := NULL
                    ENDIF
                    Assert.True(sharedTable:PutValue(1, payload))
                    Assert.True(sharedTable:Flush())
                    Assert.Equal(payload, (STRING)sharedTable:GetValue(1))
                FINALLY
                    RuntimeState.LockTries := tries
                    sharedTable:Close()
                END TRY
            })
            RETURN

        [Theory, InlineData("DBFDBT", FALSE), InlineData("DBFNTX", FALSE), InlineData("DBFCDX", FALSE), ;
            InlineData("DBFFPT", TRUE), InlineData("DBFFPT", FALSE), InlineData("DBFMEMO", FALSE), ;
            InlineData("DBFVFP", FALSE), InlineData("DBFVFP", TRUE)];
        PUBLIC METHOD IncompleteMemo(driver AS STRING, truncateHeader AS LOGIC) AS VOID
            WithRddDirectory({dir =>
                USING VAR table := NewTable(driver)
                VAR info := DbOpenInfo{Path.Combine(dir, "notes.dbf"), "notes", 1, FALSE, FALSE}
                table:SetFieldExtent(1)
                table:CreateFields(<RddFieldInfo>{RddFieldInfo{"Notes", "M", IIF(driver == "DBFVFP", 4, 10), 0}})
                Assert.True(table:Create(info))
                TRY
                    Assert.True(table:Append(TRUE))
                    Assert.Equal(0, table:GetValueLength(1))
                    VAR contents := "!" + String{'x', 520}
                    Assert.True(table:PutValue(1, contents))
                    Assert.True(table:Flush())
                    Assert.Equal(contents, (STRING)table:GetValue(1))
                    Assert.Equal(contents:Length, table:GetValueLength(1))
                    VAR memo := (FileStream)table:Info(DbInfo.DBI_MEMOSTREAM, NULL)
                    VAR data := BYTE[]{(INT)memo:Length}
                    Assert.True(memo:SafeReadAt(0, data, data:Length))
                    VAR first := Array.IndexOf<BYTE>(data, 33, 512)
                    Assert.True(first >= 512)
                    VAR dbt := driver == "DBFDBT" .OR. driver == "DBFNTX"
                    // Keep all DBT text but lose the terminator. For FPT truncate the token or its payload.
                    memo:SetLength(IIF(truncateHeader, first - 1, first + contents:Length - IIF(dbt, 0, 1)))
                    TRY
                        IF driver != "DBFVFP"
                            // Unchecked VO reads retain the DBT text or report the FPT token length.
                            Assert.Equal(IIF(truncateHeader, 0, contents:Length), table:GetValueLength(1))
                            IF truncateHeader
                                Assert.Throws<RddError>({ => table:GetValue(1) })
                                RuntimeState.LastRddError := NULL
                            ELSE
                                Assert.Equal(IIF(dbt, contents, ""), (STRING)table:GetValue(1))
                                Assert.Null(RuntimeState.LastRddError)
                            ENDIF
                        ENDIF
                        BEGIN USING VAR scope := IIF(driver == "DBFVFP", NULL, DbStatementReads.BeginCheckedReads())
                            Assert.Throws<RddError>({ => table:GetValueLength(1) })
                            Assert.Throws<RddError>({ => table:GetValue(1) })
                        END USING
                        IF driver != "DBFVFP" .AND. !truncateHeader
                            RuntimeState.LastRddError := NULL
                            Assert.Equal(IIF(dbt, contents, ""), (STRING)table:GetValue(1))
                        ENDIF
                    FINALLY
                        RuntimeState.LastRddError := NULL
                        Assert.True(memo:SafeWriteAt(0, data, data:Length))
                    END TRY
                    Assert.Equal(contents, (STRING)table:GetValue(1))
                FINALLY
                    table:Close()
                END TRY
            })
            RETURN

        [Theory, InlineData("DBFDBT"), InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFFPT"), InlineData("DBFMEMO")];
        PUBLIC METHOD LegacyMemoPointers(driver AS STRING) AS VOID
            WithRddDirectory({dir =>
                VAR fileName := Path.Combine(dir, "legacy.dbf")
                FOREACH VAR createNew IN <LOGIC>{TRUE, FALSE}
                    VAR table := NewTable(driver)
                    VAR info := DbOpenInfo{fileName, "legacy", 1, FALSE, FALSE}
                    LOCAL handle AS IntPtr
                    TRY
                        IF createNew
                            table:SetFieldExtent(1)
                            table:CreateFields(<RddFieldInfo>{RddFieldInfo{"Notes", "M", 10, 0}})
                            Assert.True(table:Create(info))
                            Assert.True(table:Append(TRUE))
                            Assert.True(table:PutValue(1, "unchanged pointer layout"))
                            Assert.True(table:Flush())
                        ELSE
                            Assert.True(table:Open(info))
                            Assert.True(table:GoTop())
                            Assert.Equal("unchanged pointer layout", (STRING)table:GetValue(1))
                        ENDIF
                        Assert.Equal(10, (INT)table:FieldInfo(1, DbFieldInfo.DBS_LEN, NULL))
                        handle := (IntPtr)table:Info(DbInfo.DBI_MEMOHANDLE, NULL)
                        VAR memo := (FileStream)table:Info(DbInfo.DBI_MEMOSTREAM, NULL)
                        Assert.Same(memo, FGetStream(handle))
                        Assert.True(File.Exists(memo:Name))
                    FINALLY
                        table:Close()
                    END TRY
                    Assert.Null(FGetStream(handle))
                    Assert.Equal(IntPtr.Zero, (IntPtr)table:Info(DbInfo.DBI_MEMOHANDLE, NULL))
                NEXT
            })
            RETURN
    END CLASS
END NAMESPACE
