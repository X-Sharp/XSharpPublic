// TestDbfNtx.prg
// Created by    : fabri
// Creation Date : 9/16/2018 4:17:53 PM
// Created for   :
// WorkStation   : FABPORTABLE


USING System
USING Xunit
USING XSharp.RDD
USING XSharp.Rdd.Support
USING Xsharp.Core

BEGIN NAMESPACE XSharp.RDD.Tests
    PUBLIC CLASS TestDbfNtx INHERIT RddTestFiles
        PRIVATE METHOD WithIndex(name AS STRING, createNew AS LOGIC, action AS Action<DbfNtx>) AS VOID
            VAR areas := RuntimeState.Workareas
            VAR previous := areas:CurrentWorkAreaNO
            VAR info := DbOpenInfo{name, "", 1, FALSE, FALSE}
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
            SELF:WithIndex(name, TRUE, NULL)
            SELF:WithIndex(name, FALSE, NULL)

        PRIVATE STATIC METHOD AppendData(table AS DbfNtx) AS VOID
            FOREACH VAR row IN <STRING>{"5,Diablo,T", "2,Wolverine,T", "4,Cyclops,T", "3,Tornade,F", "1,Professor Xavier,T"}
                VAR values := row:Split(',')
                Assert.True(table:Append(FALSE))
                table:PutValue(1, Convert.ToInt32(values[1]))
                table:PutValue(2, values[2])
                table:PutValue(3, values[3] == "T")
                table:PutValue(4, DateTime.Today)
            NEXT

        [Fact, Trait("DbfNtx", "CreateAppend")];
        METHOD CreateAppend() AS VOID
            VAR name := SELF:TempFileName()
            SELF:WithIndex(name, TRUE, AppendData)
            SELF:CheckOrder(name, 5)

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
