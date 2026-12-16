// SysMemoryTests.prg
// SYS(2600): read and write memory, as VFP code does around DLL calls (ReportOutput's _gdiplus)

USING System
USING System.Runtime.InteropServices
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests

    CLASS SysMemoryTests

        [Fact, Trait("Category", "Sys")];
        METHOD Sys2600ReadTest AS VOID
            LOCAL abData := <BYTE>{ 0x41, 0x00, 0x42, 0xFF, 0x80 } AS BYTE[]
            LOCAL pMemory := Marshal.AllocHGlobal( abData:Length ) AS IntPtr
            TRY
                Marshal.Copy( abData, 0, pMemory, abData:Length )
                LOCAL nAddr := pMemory:ToInt64() AS INT64
                LOCAL cRead := Sys( 2600, nAddr, 5 ) AS STRING
                // One character per byte, every byte value kept
                Assert.Equal( 5, cRead:Length )
                Assert.Equal( "A", Left( cRead, 1 ) )
                Assert.Equal( 0, (INT) Asc( SubStr( cRead, 2, 1 ) ) )
                Assert.Equal( 0xFF, (INT) Asc( SubStr( cRead, 4, 1 ) ) )
                Assert.Equal( 0x80, (INT) Asc( SubStr( cRead, 5, 1 ) ) )
                // A part of the buffer
                Assert.Equal( "B", Sys( 2600, nAddr + 2, 1 ) )
                Assert.Equal( "", Sys( 2600, nAddr, 0 ) )
            FINALLY
                Marshal.FreeHGlobal( pMemory )
            END TRY

        [Fact, Trait("Category", "Sys")];
        METHOD Sys2600WriteTest AS VOID
            LOCAL pMemory := Marshal.AllocHGlobal( 4 ) AS IntPtr
            TRY
                Marshal.Copy( <BYTE>{ 0, 0, 0, 0 }, 0, pMemory, 4 )
                LOCAL nAddr := pMemory:ToInt64() AS INT64
                // Only nLength bytes are written; the result is what was written
                Assert.Equal( "XY", Sys( 2600, nAddr, 2, "XYZ" ) )
                LOCAL abBack := BYTE[]{ 4 } AS BYTE[]
                Marshal.Copy( pMemory, abBack, 0, 4 )
                Assert.Equal( (BYTE) 0x58, abBack[1] )
                Assert.Equal( (BYTE) 0x59, abBack[2] )
                Assert.Equal( (BYTE) 0, abBack[3] )
                Assert.Equal( "XY" + Chr(0), Sys( 2600, nAddr, 3 ) )
            FINALLY
                Marshal.FreeHGlobal( pMemory )
            END TRY

        [Fact, Trait("Category", "Sys")];
        METHOD Sys2600PointerBytesTest AS VOID
            // A pointer with bytes 0x80-0x9F (the Windows code page maps them to other characters, e.g. 0x80 is the
            // euro sign): CTOBIN(SYS(2600, ...), "RS") must give the same value back (_gdiplus GetEncoderClsid)
            LOCAL pMemory := Marshal.AllocHGlobal( 4 ) AS IntPtr
            TRY
                FOREACH nValue AS INT IN <INT>{ 0x00A99C80, (INT) 0x9D8F8190, 0x11D28D81, 0x7F9F8E8A }
                    Marshal.WriteInt32( pMemory, nValue )
                    Assert.Equal( nValue, (INT) CToBin( Sys( 2600, pMemory:ToInt64(), 4 ), "RS" ) )
                NEXT
            FINALLY
                Marshal.FreeHGlobal( pMemory )
            END TRY

        [Fact, Trait("Category", "Sys")];
        METHOD Sys2600AllBytesTest AS VOID
            // Every byte reads as the character CHR() gives for it, and is written back unchanged
            LOCAL abData := BYTE[]{ 256 } AS BYTE[]
            LOCAL cExpected := "" AS STRING
            FOR VAR i := 0 TO 255
                abData[i + 1] := (BYTE) i
                cExpected += Chr( (DWORD) i )
            NEXT
            LOCAL pMemory := Marshal.AllocHGlobal( 256 ) AS IntPtr
            TRY
                Marshal.Copy( abData, 0, pMemory, 256 )
                LOCAL cRead := Sys( 2600, pMemory:ToInt64(), 256 ) AS STRING
                Assert.Equal( cExpected, cRead )
                Marshal.Copy( BYTE[]{ 256 }, 0, pMemory, 256 )
                Sys( 2600, pMemory:ToInt64(), 256, cRead )
                LOCAL abBack := BYTE[]{ 256 } AS BYTE[]
                Marshal.Copy( pMemory, abBack, 0, 256 )
                FOR VAR i := 1 TO 256
                    Assert.Equal( abData[i], abBack[i] )
                NEXT
            FINALLY
                Marshal.FreeHGlobal( pMemory )
            END TRY

        [Fact, Trait("Category", "Sys")];
        METHOD Sys2600IntegerTest AS VOID
            // As _gdiplus reads a pointer: CTOBIN(SYS(2600, nAddress, 4), "RS")
            LOCAL pMemory := Marshal.AllocHGlobal( 4 ) AS IntPtr
            TRY
                Marshal.WriteInt32( pMemory, 123456789 )
                Assert.Equal( 123456789, (INT) CToBin( Sys( 2600, pMemory:ToInt64(), 4 ), "RS" ) )
            FINALLY
                Marshal.FreeHGlobal( pMemory )
            END TRY

    END CLASS
END NAMESPACE
