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
