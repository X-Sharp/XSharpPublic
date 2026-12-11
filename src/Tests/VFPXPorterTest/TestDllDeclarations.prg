// TestDllDeclarations.prg
// Tests for DllDeclarations: VFP DECLARE ... IN statements turned into X# DLL functions and wrappers

USING System
USING System.IO
USING System.Collections.Generic
USING Microsoft.VisualStudio.TestTools.UnitTesting
USING VFPXPorterLib

BEGIN NAMESPACE VFPXPorterTest

    [TestClass];
    CLASS TestDllDeclarations

        [TestMethod];
        METHOD ParseFullForm() AS VOID
            VAR fn := DllDeclarations.Parse( "Declare Integer GdipCreateHatchBrush In GDIPlus.Dll integer nHatchStyle, intEGER nForeColor, Integer @nBrush" )
            Assert.IsNotNull( fn )
            Assert.AreEqual( "INTEGER", fn:ReturnType )
            Assert.AreEqual( "GdipCreateHatchBrush", fn:Name )
            Assert.AreEqual( "GDIPlus.Dll", fn:Library )
            Assert.IsNull( fn:Alias )
            Assert.AreEqual( 3, fn:Parameters:Count )
            Assert.IsFalse( fn:Parameters[0]:ByRef )
            Assert.AreEqual( "INTEGER", fn:Parameters[2]:VfpType )
            Assert.IsTrue( fn:Parameters[2]:ByRef )

        [TestMethod];
        METHOD ParseShortForms() AS VOID
            // No return type, unnamed parameters, "@" alone, abbreviated types, an alias
            VAR fn := DllDeclarations.Parse( "DECLARE CreateIC IN WIN32API AS xCreateIC STRI cDriver, string, stri @, inte" )
            Assert.IsNotNull( fn )
            Assert.AreEqual( "", fn:ReturnType )
            Assert.AreEqual( "xCreateIC", fn:Alias )
            Assert.AreEqual( "xCreateIC", fn:WrapperName )
            Assert.AreEqual( 4, fn:Parameters:Count )
            Assert.AreEqual( "STRING", fn:Parameters[1]:VfpType )
            Assert.IsTrue( fn:Parameters[2]:ByRef )
            Assert.AreEqual( "INTEGER", fn:Parameters[3]:VfpType )

        [TestMethod];
        METHOD ParseNotADllDeclaration() AS VOID
            // DECLARE is also a synonym of DIMENSION
            Assert.IsNull( DllDeclarations.Parse( "DECLARE laItems[5]" ) )
            Assert.IsNull( DllDeclarations.Parse( "DECLARE laItems(3, 2)" ) )

        [TestMethod];
        METHOD MergeKeepsByReference() AS VOID
            VAR functions := DllDeclarations.Merge( <STRING>{ ;
                "declare integer GdipSaveImageToFile in gdiplus.dll integer, string, string, integer", ;
                "declare integer GdipSaveImageToFile in gdiplus.dll integer, string @, string, integer", ;
                "declare integer GetDC in win32api integer" } )
            Assert.AreEqual( 2, functions:Count )
            Assert.IsTrue( functions[0]:Parameters[1]:ByRef )
            Assert.IsFalse( functions[0]:Parameters[2]:ByRef )

        [TestMethod];
        METHOD ResolveLikeVfp() AS VOID
            // WIN32API: searched in kernel32, gdi32, user32...
            VAR getDC := DllDeclarations.Parse( "DECLARE integer GetDC IN WIN32API integer" )
            DllDeclarations.Resolve( getDC )
            Assert.AreEqual( "user32.dll", getDC:ResolvedLibrary:ToLowerInvariant() )
            Assert.AreEqual( "GetDC", getDC:EntryPoint )
            // The ANSI entry point when the name has no "A" suffix
            VAR createIC := DllDeclarations.Parse( "DECLARE integer CreateIC IN gdi32 string, string, string, string" )
            DllDeclarations.Resolve( createIC )
            Assert.AreEqual( "gdi32.dll", createIC:ResolvedLibrary:ToLowerInvariant() )
            Assert.AreEqual( "CreateICA", createIC:EntryPoint )
            // Not found: kept as written
            VAR missing := DllDeclarations.Parse( "DECLARE integer NoSuchFunction IN kernel32 integer" )
            DllDeclarations.Resolve( missing )
            Assert.AreEqual( "NoSuchFunction", missing:EntryPoint )

        [TestMethod];
        METHOD GeneratedWrapper() AS VOID
            VAR fn := DllDeclarations.Parse( "DECLARE integer StringFromGUID2 IN ole32 string cGuid, string @ cBuffer, integer nSize" )
            fn:ResolvedLibrary := "ole32.dll"
            fn:EntryPoint := "StringFromGUID2"
            VAR code := DllDeclarations.GenerateCode( <DllFunction>{ fn }, "test" )
            StringAssert.Contains( code, "DECLARE LONG StringFromGUID2 IN ole32.dll AS __dll_StringFromGUID2 BYTE[] p1, BYTE[] p2, LONG p3" )
            StringAssert.Contains( code, "INTERNAL FUNCTION StringFromGUID2( p1, p2, p3 ) AS USUAL CLIPPER" )
            StringAssert.Contains( code, "LOCAL a2 := __VFPDll.ToBytes( p2 ) AS BYTE[]" )
            StringAssert.Contains( code, "p2 := __VFPDll.FromBytes( a2, p2 )" )
            // A numeric parameter passed by reference
            VAR byRef := DllDeclarations.Parse( "DECLARE integer QueryPerformanceCounter IN kernel32 integer @ nCount" )
            code := DllDeclarations.GenerateCode( <DllFunction>{ byRef }, "test" )
            StringAssert.Contains( code, "LONG @ p1" )
            StringAssert.Contains( code, "__dll_QueryPerformanceCounter( REF a1 )" )
            StringAssert.Contains( code, "p1 := a1" )

        [TestMethod];
        METHOD ConverterMarksDeclareStatements() AS VOID
            // The converter comments the statement out with the marker; ReadStatements joins the continued lines
            VAR cvt := CodeConverter{ FALSE, FALSE, FALSE, FALSE, FALSE }
            cvt:ProcessProcedure( e"DECLARE integer GetDC IN WIN32API ;  && device context\r\n\tinteger hWnd\r\nDECLARE laItems[5]\r\nx = 1", "test" )
            VAR result := cvt:ToString()
            StringAssert.Contains( result, DllDeclarations.Marker + "DECLARE integer GetDC IN WIN32API ;" )
            Assert.IsFalse( result:Contains( DllDeclarations.Marker + "DECLARE laItems" ) )
            VAR tempFile := Path.Combine( Path.GetTempPath(), "VFPXPorterTest_" + Guid.NewGuid():ToString("N") + ".prg" )
            TRY
                File.WriteAllText( tempFile, result )
                VAR statements := DllDeclarations.ReadStatements( <STRING>{ tempFile } )
                Assert.AreEqual( 1, statements:Count )
                Assert.AreEqual( "DECLARE integer GetDC IN WIN32API integer hWnd", statements[0] )
            FINALLY
                File.Delete( tempFile )
            END TRY

    END CLASS

END NAMESPACE
