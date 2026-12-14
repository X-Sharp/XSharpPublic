USING System
USING System.IO
USING Xunit
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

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

        [Theory, InlineData("DBFDBT"), InlineData("DBFNTX"), InlineData("DBFCDX")];
        PUBLIC METHOD LegacyMemoPointers(driver AS STRING) AS VOID
            WithRddDirectory({dir =>
                VAR fileName := Path.Combine(dir, "legacy.dbf")
                FOREACH VAR createNew IN <LOGIC>{TRUE, FALSE}
                    LOCAL table AS DBF
                    DO CASE
                    CASE driver == "DBFDBT"
                        table := DBFDBT{}
                    CASE driver == "DBFNTX"
                        table := DBFNTX{}
                    OTHERWISE
                        table := DBFCDX{}
                    ENDCASE
                    VAR info := DbOpenInfo{fileName, "legacy", 1, FALSE, FALSE}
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
                    FINALLY
                        table:Close()
                    END TRY
                NEXT
            })
            RETURN
    END CLASS
END NAMESPACE
