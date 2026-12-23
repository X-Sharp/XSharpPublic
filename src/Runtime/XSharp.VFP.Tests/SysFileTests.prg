// SysFileTests.prg
// SYS(2000) and the report system variables, with the values VFP 9 gives

USING System
USING System.IO
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests

    CLASS SysFileTests

        [Fact, Trait("Category", "Sys")];
        METHOD Sys2000Test AS VOID
            LOCAL cDir := Path.Combine(Path.GetTempPath(), "sys2000_" + Guid.NewGuid():ToString("N")) AS STRING
            // System.IO. in front: a statement that starts with Directory. is read as the FoxPro DIRECTORY command
            System.IO.Directory.CreateDirectory(cDir)
            TRY
                File.WriteAllText(Path.Combine(cDir, "Alpha.txt"), "")
                File.WriteAllText(Path.Combine(cDir, "beta.TXT"), "")
                File.WriteAllText(Path.Combine(cDir, "gamma.dbf"), "")
                LOCAL cSkel := Path.Combine(cDir, "*.txt") AS STRING
                // the first match, without its path, in upper case; with 1 the next one; then ""
                Assert.Equal("ALPHA.TXT", (STRING) Sys(2000, cSkel))
                Assert.Equal("BETA.TXT", (STRING) Sys(2000, cSkel, 1))
                Assert.Equal("", (STRING) Sys(2000, cSkel, 1))
                Assert.Equal("", (STRING) Sys(2000, cSkel, 1))
                // a new skeleton starts again
                Assert.Equal("GAMMA.DBF", (STRING) Sys(2000, Path.Combine(cDir, "gamma.dbf")))
                Assert.Equal("ALPHA.TXT", (STRING) Sys(2000, cSkel))
                // no match
                Assert.Equal("", (STRING) Sys(2000, Path.Combine(cDir, "*.xyz")))
                Assert.Equal("", (STRING) Sys(2000, Path.Combine(cDir, "*.xyz"), 1))
            FINALLY
                System.IO.Directory.Delete(cDir, TRUE)
            END TRY

        [Fact, Trait("Category", "Sys")];
        METHOD ReportSystemVariablesTest AS VOID
            // VFP: HOME() + "ReportOutput.app" etc. X# has no such programs, so they are empty, and they can be set
            Assert.Equal("", _REPORTOUTPUT)
            Assert.Equal("", _REPORTPREVIEW)
            Assert.Equal("", _REPORTBUILDER)
            _REPORTOUTPUT := "my.app"
            TRY
                Assert.Equal("my.app", _REPORTOUTPUT)
            FINALLY
                _REPORTOUTPUT := ""
            END TRY

    END CLASS

END NAMESPACE
