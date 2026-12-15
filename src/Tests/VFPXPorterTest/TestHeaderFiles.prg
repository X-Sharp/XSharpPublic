// TestHeaderFiles.prg
// Tests for HeaderFiles: #include rewriting and header copy

USING System
USING System.IO
USING Microsoft.VisualStudio.TestTools.UnitTesting
USING VFPXPorterLib

BEGIN NAMESPACE VFPXPorterTest

    [TestClass];
    CLASS TestHeaderFiles

        PRIVATE folder AS STRING

        [TestInitialize];
        METHOD Setup() AS VOID
            SELF:folder := Path.Combine( Path.GetTempPath(), "VFPXPorterTest_" + Guid.NewGuid():ToString("N") )
            Directory.CreateDirectory( Path.Combine( SELF:folder, "src", "inc" ) )

        [TestCleanup];
        METHOD Cleanup() AS VOID
            IF Directory.Exists( SELF:folder )
                Directory.Delete( SELF:folder, TRUE )
            ENDIF

        [TestMethod];
        METHOD GetIncludeNameForms() AS VOID
            Assert.AreEqual( "foxpro_reporting.h", HeaderFiles.GetIncludeName( "#include foxpro_reporting.h" ) )
            Assert.AreEqual( "REPORTOUTPUT.H", HeaderFiles.GetIncludeName( "#INCLUDE REPORTOUTPUT.H" ) )
            Assert.AreEqual( "gdiplus_locs.h", HeaderFiles.GetIncludeName( e"#include \"gdiplus_locs.h\"" ) )
            Assert.AreEqual( "a.h", HeaderFiles.GetIncludeName( "  #  include 'a.h'" ) )
            Assert.AreEqual( "sys.h", HeaderFiles.GetIncludeName( "#include <sys.h>" ) )
            Assert.AreEqual( "x.h", HeaderFiles.GetIncludeName( "#include x.h && comment" ) )
            Assert.IsNull( HeaderFiles.GetIncludeName( "#define INCLUDE_IT 1" ) )
            Assert.IsNull( HeaderFiles.GetIncludeName( "* #include x.h" ) )
            Assert.IsNull( HeaderFiles.GetIncludeName( "" ) )

        [TestMethod];
        METHOD QuoteIncludeRewritesOnlyIncludes() AS VOID
            Assert.AreEqual( e"#INCLUDE \"REPORTOUTPUT.H\"", HeaderFiles.QuoteInclude( "#INCLUDE REPORTOUTPUT.H" ) )
            Assert.AreEqual( e"#include \"x.h\" && comment", HeaderFiles.QuoteInclude( "#include x.h && comment" ) )
            Assert.AreEqual( e"#include \"a.h\"", HeaderFiles.QuoteInclude( e"#include \"a.h\"" ) )
            Assert.AreEqual( "? 1 + 2", HeaderFiles.QuoteInclude( "? 1 + 2" ) )

        [TestMethod];
        METHOD ExportCopiesNestedHeadersOnce() AS VOID
            VAR src := Path.Combine( SELF:folder, "src" )
            File.WriteAllText( Path.Combine( src, "main.h" ), "#INCLUDE inc\sub.h" + e"\r\n" + "#DEFINE MAIN_C 1" + e"\r\n" )
            File.WriteAllText( Path.Combine( src, "inc", "sub.h" ), "#include ..\main.h" + e"\r\n" + "#define SUB_C 2" + e"\r\n" )
            VAR outDir := Path.Combine( SELF:folder, "out" )
            VAR headers := HeaderFiles{}
            VAR result := headers:Export( Path.Combine( src, "main.h" ), Path.Combine( outDir, "main.h" ) )
            Assert.AreEqual( Path.Combine( outDir, "main.h" ), result )
            // Includes quoted, nested header copied at the same relative place, include cycle not followed twice
            StringAssert.Contains( File.ReadAllText( result ), e"#INCLUDE \"inc\\sub.h\"" )
            Assert.IsTrue( File.Exists( Path.Combine( outDir, "inc", "sub.h" ) ) )
            StringAssert.Contains( File.ReadAllText( Path.Combine( outDir, "inc", "sub.h" ) ), e"#include \"..\\main.h\"" )
            Assert.AreEqual( 2, headers:TakeNewFiles():Count )
            Assert.AreEqual( 0, headers:TakeNewFiles():Count )
            // A second request returns the first copy, wherever it is asked to go
            Assert.AreEqual( result, headers:Export( Path.Combine( src, "main.h" ), Path.Combine( SELF:folder, "elsewhere.h" ) ) )
            Assert.AreEqual( result, headers:Find( Path.Combine( src, "main.h" ) ) )

        [TestMethod];
        METHOD FoxproHeaderIsCommentedOut() AS VOID
            Assert.IsTrue( HeaderFiles.IsVfpStandardHeader( "..\..\_vfp\FOXPRO.H" ) )
            Assert.IsFalse( HeaderFiles.IsVfpStandardHeader( "myfoxpro.h" ) )
            VAR converted := HeaderFiles.ConvertIncludeLine( "#INCLUDE FOXPRO.H" )
            Assert.IsTrue( converted:StartsWith( "// #INCLUDE FOXPRO.H" ) )
            StringAssert.Contains( converted, HeaderFiles.VfpStandardHeaderNote )
            Assert.AreEqual( e"#include \"app.h\"", HeaderFiles.ConvertIncludeLine( "#include app.h" ) )
            // Inside a header: commented out, not copied
            VAR src := Path.Combine( SELF:folder, "src" )
            File.WriteAllText( Path.Combine( src, "app.h" ), "#include foxpro.h" + e"\r\n" + "#define APP_C 1" + e"\r\n" )
            VAR headers := HeaderFiles{}
            VAR result := headers:Export( Path.Combine( src, "app.h" ), Path.Combine( SELF:folder, "outDir", "app.h" ) )
            StringAssert.Contains( File.ReadAllText( result ), "// #include foxpro.h" )
            Assert.AreEqual( 1, headers:TakeNewFiles():Count )

        [TestMethod];
        METHOD ExportMissingHeader() AS VOID
            VAR headers := HeaderFiles{}
            Assert.IsNull( headers:Export( Path.Combine( SELF:folder, "none.h" ), Path.Combine( SELF:folder, "out", "none.h" ) ) )
            Assert.AreEqual( 0, headers:TakeNewFiles():Count )

    END CLASS

END NAMESPACE
