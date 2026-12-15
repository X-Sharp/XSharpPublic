using System
using System.Text
using XUnit
using XSharp.VFP

begin namespace XSharp.VFP.Tests
    class StrConvTests
        [Fact, Trait("Category", "StrConv")];
        method Base64Tests() as void
            // String -> Base64
            Assert.Equal("QWJjZA==", StrConv("Abcd", 13))

            // Base64 -> Binary (14)
            var res := StrConv("QWJjZA==", 14)
            Assert.True(IsBinary(res))
            VAR bytes := (BINARY)res
            VAR content := Encoding.UTF8.GetString(bytes)
            Assert.Equal("Abcd", content)

            // Binary Input -> Base64 (13)
            var binInput := (BINARY) 0h010203
            Assert.Equal("AQID", StrConv(binInput, 13))
        end method

        [Fact, Trait("Category", "StrConv")];
        method HexTests() as void
            // String -> Hex (15)
            Assert.Equal("41626364", StrConv("Abcd", 15))

            // Hex -> Binary (16)
            var res := StrConv("41626364", 16)
            Assert.True(IsBinary(res))
            Assert.Equal("Abcd", (STRING)(BINARY)res)

            // Binary Input -> Hex (15)
            var binInput := (BINARY) 0h010203
            Assert.Equal("010203", StrConv(binInput, 15))

        end method

        [Fact, Trait("Category", "StrConv")];
        method CaseTests() as void
            // Lower (7)
            Assert.Equal("hello world", StrConv("HELLO WORLD", 7))

            // Upper (8)
            Assert.Equal("HELLO WORLD", StrConv("hello world", 8))
        end method

        [Fact, Trait("Category", "StrConv")];
        method UnicodeUTF8Tests() as void
            // Unicode String -> UTF8 Bytes (10)
            var cOriginal := "World"
            var resUTF8 := StrConv(cOriginal, 10)

            Assert.True(IsBinary(resUTF8))

            // "Pará" -> "á" is C3 A1 in UTF8
            var cWithAccent := "Pará"
            var resWithAccent := StrConv(cWithAccent, 10)


            var hexString := (STRING) resWithAccent
            Assert.Equal("0h506172C3A1", hexString)

            // UTF8 Bytes -> Unicode String (12)
            var resRevert := StrConv(resWithAccent, 12)
            Assert.Equal("Pará", resRevert)


        end method

        [Fact, Trait("Category", "StrConv")];
        method UnicodeByteStringTests() as void
            // Expected values from VFP 9: STRCONV(x,5) returns the UTF-16 bytes, one character per byte
            var cUni := StrConv("{AB}", 5)
            Assert.Equal(8, (int) Len(cUni))
            Assert.Equal(e"{\0A\0B\0}\0", (string) cUni)
            Assert.Equal("{AB}", StrConv(cUni, 6))
            // Round trip, also for characters outside the Windows code page
            Assert.Equal("Pará Ω €", StrConv(StrConv("Pará Ω €", 5), 6))
            // A binary argument of mode 6 holds UTF-16 bytes too
            Assert.Equal("AB", StrConv((binary) <byte>{0x41, 0, 0x42, 0}, 6))
            // X#: a binary argument of mode 5 holds text in the code page, and becomes text
            Assert.Equal("AB", StrConv((binary) <byte>{0x41, 0x42}, 5))
            // As in VFP, LEN() of a binary is its number of bytes
            local uBin := (binary) <byte>{1, 2, 3} as usual
            Assert.Equal(3, (int) Len(uBin))
        end method

        [Fact, Trait("Category", "StrConv")];
        method ByteStringsSurviveTheWindowsCodePage() as void
            // Byte strings use one character per byte, decoded with the Windows code page: all byte values must survive
            var aBytes := byte[]{256}
            for var i := 1 to 256
                aBytes[i] := (byte) (i - 1)
            next
            var enc := Encoding.GetEncoding(XSharp.RuntimeState.WinCodePage)
            Assert.Equal(aBytes, enc:GetBytes(enc:GetString(aBytes)))
        end method
    end class
end namespace
