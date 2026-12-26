// TestDbfNtx.prg
// Created by    : fabri
// Creation Date : 9/16/2018 4:17:53 PM
// Created for   :
// WorkStation   : FABPORTABLE


USING System
USING System.IO
USING System.Reflection
USING Xunit
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.Rdd.Support
USING Xsharp.Core

BEGIN NAMESPACE XSharp.RDD.Tests
    PUBLIC CLASS TestDbfNtx INHERIT RddTestFiles
        PRIVATE METHOD WithIndex(name AS STRING, createNew AS LOGIC, action AS Action<DbfNtx>, readOnly := FALSE AS LOGIC) AS VOID
            VAR areas := RuntimeState.Workareas
            VAR previous := areas:CurrentWorkAreaNO
            VAR info := DbOpenInfo{name, "", 1, FALSE, readOnly}
            VAR table := DbfNtx{}
            VAR area := 0U
            VAR previousCompiler := SetMacroCompiler(TYPEOF(XSharp.Runtime.MacroCompiler))
            TRY
                IF createNew
                    VAR fields := <RddFieldInfo>{;
                        RddFieldInfo{"ID", "N", 5, 0}, RddFieldInfo{"NAME", "C", 20, 0},;
                        RddFieldInfo{"MAN", "L", 1, 0}, RddFieldInfo{"BIRTHDAY", "D", 8, 0}}
                    table:SetFieldExtent(fields:Length)
                    table:CreateFields(fields)
                    Assert.True(table:Create(info))
                ELSE
                    Assert.True(table:Open(info))
                ENDIF
                area := areas:FindEmptyArea(TRUE)
                info:WorkArea := area
                areas:SetArea(area, table)
                areas:CurrentWorkAreaNO := area
                IF createNew
                    VAR order := DbOrderCreateInfo{}
                    order:BagName := name
                    order:Order := name
                    order:Expression := "ID"
                    Assert.True(table:OrderCreate(order))
                ELSE
                    VAR bag := DbOrderInfo{}
                    bag:BagName := name
                    bag:Order := name
                    Assert.True(table:OrderListAdd(bag))
                ENDIF
                IF action != NULL
                    action(table)
                ENDIF
            FINALLY
                TRY
                    IF area != 0
                        areas:CloseArea(area)
                    ELSE
                        table:Close()
                    ENDIF
                FINALLY
                    areas:CurrentWorkAreaNO := previous
                    SetMacroCompiler(previousCompiler)
                END TRY
            END TRY
        END METHOD

        [Fact, Trait("DbfNtx", "Macro")];
        METHOD ConcurrentMacroAndMissingFile() AS VOID
            VAR missing := SELF:TempFileName() + ".dbf"
            System.Threading.Tasks.Parallel.Invoke(;
                Action{ { =>
                    VAR compiler := XSharp.Runtime.MacroCompiler{}
                    Assert.Equal(42, Convert.ToInt32(compiler:Compile("40 + 2"):EvalBlock()))
                } },;
                Action{ { =>
                    VAR table := DBF{}
                    TRY
                        VAR info := DbOpenInfo{missing, "missing", 1, FALSE, FALSE}
                        Assert.Throws(TYPEOF(RddError), { => table:Open(info) })
                    FINALLY
                        table:Close()
                    END TRY
                } })
        END METHOD

        [Fact, Trait("DbfNtx", "Macro")];
        METHOD MacroResolvesLateAssembly() AS VOID
            VAR compiler := XSharp.Runtime.MacroCompiler{}
            Assert.NotNull(compiler:Compile("1"))
#ifdef NET8_0_OR_GREATER
            VAR assembly := System.Reflection.Assembly.Load("System.IO.Pipes")
            VAR typeName := "System.IO.Pipes.AnonymousPipeServerStream"
#else
            VAR assembly := System.Reflection.Assembly.Load("System.Device, Version=4.0.0.0, Culture=neutral, PublicKeyToken=b77a5c561934e089")
            VAR typeName := "System.Device.Location.GeoCoordinate"
#endif
            VAR block := compiler:Compile(typeName + "{}")
            Assert.Equal(assembly:GetType(typeName, TRUE), block:EvalBlock():GetType())
        END METHOD

        [Fact, Trait("DbfNtx", "Create")];
        METHOD CreateDBFNtx() AS VOID
            SELF:WithIndex(SELF:TempFileName(), TRUE, NULL)

        [Fact, Trait("DbfNtx", "Open")];
        METHOD OpenDBFNtx() AS VOID
            VAR name := SELF:TempFileName()
            FOREACH VAR createNew IN <LOGIC>{TRUE, FALSE}
                SELF:WithIndex(name, createNew, { table =>
                    VAR handle := (IntPtr)table:OrderInfo(DBOI_FILEHANDLE, DbOrderInfo{})
                    VAR stream := (FileStream)table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{})
                    Assert.Same(stream, FGetStream(handle))
                    Assert.True(stream:CanWrite)
                    Assert.Equal(name + ".NTX", Path.GetFileName(stream:Name), TRUE)
                    Assert.Equal(stream:Name, (STRING)table:OrderInfo(DBOI_FULLPATH, DbOrderInfo{}))
                    Assert.True(table:OrderListDelete(DbOrderInfo{}{AllTags := TRUE}))
                    Assert.False(stream:CanRead)
                    Assert.Null(FGetStream(handle))
                    Assert.Null(table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{}))
                    Assert.Equal(IntPtr.Zero, (IntPtr)table:OrderInfo(DBOI_FILEHANDLE, DbOrderInfo{}))
                })
            NEXT

        PRIVATE STATIC METHOD AppendData(table AS DbfNtx) AS VOID
            FOREACH VAR row IN <STRING>{"5,Diablo,T", "2,Wolverine,T", "4,Cyclops,T", "3,Tornade,F", "1,Professor Xavier,T"}
                VAR values := row:Split(',')
                Assert.True(table:Append(FALSE))
                table:PutValue(1, Convert.ToInt32(values[1]))
                table:PutValue(2, values[2])
                table:PutValue(3, values[3] == "T")
                table:PutValue(4, DateTime.Today)
            NEXT

        PRIVATE STATIC METHOD CheckKeyCount(table AS DbfNtx, expected AS DWORD) AS VOID
            VAR record := table:RecNo
            Assert.Equal(expected, (DWORD)table:OrderInfo(DBOI_KEYCOUNT, DbOrderInfo{}))
            Assert.Equal(record, table:RecNo)
            RETURN

        [Fact, Trait("DbfNtx", "Orders")];
        METHOD KeyCountAndPosition() AS VOID
            SELF:WithIndex(SELF:TempFileName(), TRUE, { table =>
                CheckKeyCount(table, 0)
                AppendData(table)
                Assert.True(table:GoTop())
                Assert.True(table:Skip(-1))
                Assert.True(table:BoF)
                CheckKeyCount(table, 5)
                Assert.True(table:GoBottom())
                Assert.True(table:Skip(1))
                Assert.True(table:EoF)
                CheckKeyCount(table, 5)
                Assert.True(table:Seek(DbSeekInfo{}{Value := 3}))
                Assert.Equal(3u, (DWORD)table:OrderInfo(DBOI_POSITION, DbOrderInfo{}{Order := 1}))
                Assert.Equal(4u, table:RecNo)
                table:OrderInfo(DBOI_SCOPETOP, DbOrderInfo{}{Result := 2})
                table:OrderInfo(DBOI_SCOPEBOTTOM, DbOrderInfo{}{Result := 4})
                CheckKeyCount(table, 3)
                table:OrderInfo(DBOI_SCOPETOPCLEAR, DbOrderInfo{})
                table:OrderInfo(DBOI_SCOPEBOTTOMCLEAR, DbOrderInfo{})
                Assert.True(table:SetFilter(DbFilterInfo{}{FilterText := "ID > 1"}))
                CheckKeyCount(table, 4)
                Assert.True(table:ClearFilter())
                AppendData(table)
                CheckKeyCount(table, 10)
            })
            RETURN

        [Theory, InlineData("NAME"), InlineData("BIRTHDAY")];
        METHOD DescendingKeyCount(expression AS STRING) AS VOID
            SELF:WithIndex(SELF:TempFileName(), TRUE, { table =>
                AppendData(table)
                Assert.True(table:OrderCondition(DbOrderCondInfo{}{Descending := TRUE}))
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{BagName := SELF:TempFileName() + ".ntx", ;
                    Expression := expression, Unique := TRUE}))
                Assert.True(table:GoTop())
                CheckKeyCount(table, (DWORD)IIF(expression == "NAME", 5, 1))
            })
            RETURN

        [Fact, Trait("DbfNtx", "CreateAppend")];
        METHOD CreateAppend() AS VOID
            VAR name := SELF:TempFileName()
            SELF:WithIndex(name, TRUE, AppendData)
            SELF:CheckOrder(name, 5)

        [Fact, Trait("DbfNtx", "Open")];
        METHOD LegacyOrderWithoutName() AS VOID
            VAR name := SELF:TempFileName()
            File.Copy("TESTNTX2.DBF", name + ".dbf")
            File.Copy("TESTNTX2.NTX", name + ".ntx")
            SELF:WithIndex(name, FALSE, { table =>
                Assert.Equal(name:ToUpper(), (STRING)table:OrderInfo(DBOI_NAME, DbOrderInfo{}))
                Assert.True(table:GoTop())
                Assert.Equal(1, Convert.ToInt32(table:GetValue(1)))
                Assert.True(table:GoBottom())
                Assert.Equal(6, Convert.ToInt32(table:GetValue(1)))
            }, TRUE)
            Assert.Equal(File.ReadAllBytes("TESTNTX2.NTX"), File.ReadAllBytes(name + ".ntx"))
            SELF:CheckOrder(name, 5)

        PRIVATE STATIC METHOD CheckError(code AS DWORD) AS VOID
            VAR failure := Assert.IsType<RddError>(RuntimeState.LastRddError)
            Assert.Equal(code, failure:SubCode)
            RuntimeState.LastRddError := NULL

        [Fact, Trait("DbfNtx", "Open")];
        METHOD FailedOpenReleasesFile() AS VOID
            WithRddDirectory({dir =>
                VAR name := Path.Combine(dir, "source")
                VAR other := Path.Combine(dir, "other.ntx")
                SELF:WithIndex(name, TRUE, AppendData)
                VAR bytes := File.ReadAllBytes(name + ".ntx")
                SELF:WithIndex(name, FALSE, { table =>
                    VAR bag := DbOrderInfo{}{BagName := other}
                    Assert.False(table:OrderListAdd(bag))
                    Assert.Equal(1, (INT)table:OrderInfo(DBOI_NUMBER, DbOrderInfo{}))
                    File.WriteAllBytes(other, BYTE[]{17})
                    Assert.False(table:OrderListAdd(bag))
                    CheckError(Subcodes.ERDD_OPEN_ORDER)
                    Assert.Equal(0, (INT)table:OrderInfo(DBOI_NUMBER, DbOrderInfo{}))
                    Assert.Equal(1, (INT)table:OrderInfo(DBOI_ORDERCOUNT, DbOrderInfo{}))
                    // Replace the key expression with an invalid expression in the NTX header.
                    VAR damaged := (BYTE[])bytes:Clone()
                    damaged[23] := 40
                    File.WriteAllBytes(other, damaged)
                    Assert.False(table:OrderListAdd(bag))
                    CheckError(Subcodes.EDB_EXPRESSION)
                    Assert.Equal(damaged, File.ReadAllBytes(other))
                    File.WriteAllBytes(other, bytes)
                    Assert.True(table:OrderListAdd(bag))
                    Assert.True(table:OrderListFocus(DbOrderInfo{}{Order := 2}))
                    Assert.True(table:Seek(DbSeekInfo{}{Value := 3}))
                    Assert.True(table:Found)
                })
            })

        [Fact, Trait("DbfNtx", "Create")];
        METHOD FailedCreatePreservesOtherFiles() AS VOID
            WithRddDirectory({dir =>
                VAR target := Path.Combine(dir, "other")
                VAR bagPath := target + ".ntx"
                File.WriteAllText(target, "untouched")
                File.WriteAllText(bagPath, "locked")
                SELF:WithIndex(Path.Combine(dir, "source"), TRUE, { table =>
                    AppendData(table)
                    VAR order := DbOrderCreateInfo{}{BagName := target, Expression := "ID"}
                    BEGIN USING VAR locked := File.Open(bagPath, FileMode.Open, FileAccess.Read, FileShare.None)
                        Assert.False(table:OrderListAdd(DbOrderInfo{}{BagName := target}))
                        CheckError(Subcodes.ERDD_OPEN_ORDER)
                        Assert.False(table:OrderCreate(order))
                        CheckError(Subcodes.ERDD_CREATE_ORDER)
                        Assert.NotNull(FException())
                    END USING
                    Assert.Equal("locked", File.ReadAllText(bagPath))
                    // Fail during index construction after the header has been written.
                    VAR condition := DbOrderCondInfo{}{EvalBlock := table:Compile(e"System.Int32.Parse(\"bad\")")}
                    Assert.True(table:OrderCondition(condition))
                    Assert.False(table:OrderCreate(order))
                    CheckError(Subcodes.ERDD_KEY_EVAL)
                    Assert.False(File.Exists(bagPath))
                    Assert.Equal("untouched", File.ReadAllText(target))
                    Assert.True(table:OrderCondition(DbOrderCondInfo{}))
                    // An error positioning the new order must leave the completed file usable.
                    Assert.True(table:SetFilter(DbFilterInfo{}{FilterText := e"System.Int32.Parse(\"bad\") == 1"}))
                    Assert.False(table:OrderCreate(order))
                    Assert.NotNull(RuntimeState.LastRddError)
                    RuntimeState.LastRddError := NULL
                    Assert.True(table:ClearFilter())
                    Assert.Equal(0, (INT)table:OrderInfo(DBOI_ORDERCOUNT, DbOrderInfo{}))
                    Assert.True(table:OrderListAdd(DbOrderInfo{}{BagName := target}))
                    Assert.True(table:GoTop())
                    Assert.Equal(1, Convert.ToInt32(table:GetValue(1)))
                })
            })

        PRIVATE STATIC METHOD IndexStorage(table AS DBFNTX, number AS INT) AS XSharp.IO.DbStream
            Assert.True(table:OrderListFocus(DbOrderInfo{}{Order := number}))
            VAR flags := BindingFlags.Instance | BindingFlags.NonPublic
            VAR order := TYPEOF(DBFNTX):GetProperty("CurrentOrder", flags):GetValue(table)
            RETURN (XSharp.IO.DbStream)order:GetType():GetProperty("Stream", flags):GetValue(order)

        [Theory, InlineData("REINDEX"), InlineData("PACK"), InlineData("ZAP")];
        METHOD ResizeFailureStopsRebuild(operation AS STRING) AS VOID
            WithRddDirectory({dir =>
                VAR name := Path.Combine(dir, "source")
                VAR other := Path.Combine(dir, "other.ntx")
                SELF:WithIndex(name, TRUE, AppendData)
                File.Copy(name + ".ntx", other)
                SELF:WithIndex(name, FALSE, { table =>
                    Assert.True(table:OrderListAdd(DbOrderInfo{}{BagName := other}))
                    VAR second := IndexStorage(table, 2)
                    VAR storage := IndexStorage(table, 1)
                    VAR generation := second:Generation
                    VAR field := TYPEOF(XSharp.IO.DbStream):GetField("_stream", BindingFlags.Instance | BindingFlags.NonPublic)
                    VAR saved := field:GetValue(storage)
                    USING VAR blocked := MemoryStream{Array.Empty<BYTE>(), FALSE}
                    TRY
                        field:SetValue(storage, blocked)
                        SWITCH operation
                        CASE "REINDEX"
                            Assert.False(table:OrderListRebuild())
                        CASE "PACK"
                            Assert.False(table:Pack())
                        CASE "ZAP"
                            Assert.False(table:Zap())
                        END SWITCH
                        CheckError(Subcodes.ERDD_WRITE)
                        Assert.NotNull(FException())
                        Assert.Equal(generation, second:Generation)
                    FINALLY
                        field:SetValue(storage, saved)
                    END TRY
                    Assert.True(table:OrderListRebuild())
                    Assert.True(second:Generation > generation)
                    Assert.Equal(1, (INT)table:OrderInfo(DBOI_NUMBER, DbOrderInfo{}))
                })
                SELF:CheckOrder(name, IIF(operation == "ZAP", 0, 5))
            })

        [Fact, Trait("DbfNtx", "Rebuild")];
        METHOD UpdatePackAndZap() AS VOID
            VAR name := SELF:TempFileName()
            SELF:WithIndex(name, TRUE, AppendData)
            SELF:WithIndex(name, FALSE, { table =>
                VAR stream := table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{})
                Assert.True(table:Seek(DbSeekInfo{}{Value := 3}))
                Assert.True(table:Found)
                Assert.True(table:PutValue(1, 6))
                Assert.True(table:GoBottom())
                Assert.Equal(6, Convert.ToInt32(table:GetValue(1)))
                Assert.True(table:GoTop())
                Assert.True(table:Delete())
                Assert.True(table:Pack())
                Assert.True(table:GoTop())
                Assert.Equal(2, Convert.ToInt32(table:GetValue(1)))
                Assert.Same(stream, table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{}))
            })
            SELF:CheckOrder(name, 4)
            SELF:WithIndex(name, FALSE, { table => Assert.True(table:Zap()) })
            SELF:CheckOrder(name, 0)

        [Fact, Trait("DbfNtx", "Orders")];
        METHOD ReopenConditionalOrder() AS VOID
            VAR name := SELF:TempFileName()
            VAR extra := SELF:TempFileName() + ".ntx"
            SELF:WithIndex(name, TRUE, { table =>
                AppendData(table)
                AppendData(table)
                Assert.True(table:OrderCondition(DbOrderCondInfo{}{ForExpression := "MAN", Descending := TRUE}))
                Assert.True(table:OrderCreate(DbOrderCreateInfo{}{BagName := extra, Expression := "ID", Unique := TRUE}))
            })
            SELF:WithIndex(name, FALSE, { table =>
                VAR first := table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{})
                Assert.True(table:OrderListAdd(DbOrderInfo{}{BagName := extra}))
                Assert.Same(first, table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{}))
                table:OrderInfo(DBOI_SCOPETOP, DbOrderInfo{}{Result := 2})
                Assert.True(table:OrderListFocus(DbOrderInfo{}{Order := 2}))
                Assert.NotSame(first, table:OrderInfo(DBOI_FILESTREAM, DbOrderInfo{}))
                Assert.True((LOGIC)table:OrderInfo(DBOI_UNIQUE, DbOrderInfo{}))
                Assert.True((LOGIC)table:OrderInfo(DBOI_ISCOND, DbOrderInfo{}))
                Assert.True((LOGIC)table:OrderInfo(DBOI_ISDESC, DbOrderInfo{}))
                Assert.True(table:GoTop())
                FOREACH VAR id IN <INT>{5, 4, 2, 1}
                    Assert.Equal(id, Convert.ToInt32(table:GetValue(1)))
                    table:Skip(1)
                NEXT
                Assert.True(table:EoF)
                Assert.True(table:OrderListFocus(DbOrderInfo{}{Order := 1}))
                Assert.True(table:GoTop())
                Assert.Equal(2, Convert.ToInt32(table:GetValue(1)))
            })

        [Fact, Trait("DbfNtx", "CreateAppendSkipZero")];
        METHOD CreateAppendSkipZero() AS VOID
            VAR name := SELF:TempFileName()
            SELF:WithIndex(name, TRUE, AppendData)
            SELF:WithIndex(name, FALSE, { table =>
                table:GoTop()
                table:Skip(1)
                VAR id := table:GetValue(1)
                Assert.Equal(2, Convert.ToInt32(id))
                table:Skip(0)
                Assert.Equal(id, table:GetValue(1))
            })

        [Fact, Trait("DbfNtx", "BigCreateAppend")];
        METHOD BigCreateAppend() AS VOID
            VAR name := SELF:TempFileName()
            SELF:WithIndex(name, TRUE, { table =>
                VAR rnd := Random{12345}
                FOR VAR i := 1 TO 3000
                    Assert.True(table:Append(FALSE))
                    table:PutValue(1, rnd:Next(1, 5000))
                    table:PutValue(2, LoremIpsum(20))
                    table:PutValue(3, rnd:Next(0, 2) == 1)
                    table:PutValue(4, DateTime.Today)
                NEXT
            })
            SELF:CheckOrder(name, 3000)
            SELF:WithIndex(name, FALSE, { table => Assert.True(table:OrderListRebuild()) })
            SELF:CheckOrder(name, 3000)

        PRIVATE METHOD CheckOrder(name AS STRING, count AS INT) AS VOID
            SELF:WithIndex(name, FALSE, { table =>
                table:GoTop()
                VAR previous := 0
                FOR VAR i := 1 TO count
                    Assert.False(table:EoF)
                    VAR id := Convert.ToInt32(table:GetValue(1))
                    Assert.True(previous <= id)
                    previous := id
                    table:Skip(1)
                NEXT
                Assert.True(table:EoF)
            })
    END CLASS
END NAMESPACE
