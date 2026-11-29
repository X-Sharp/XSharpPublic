using System
using System.Text
using XUnit
using XSharp.VFP

begin namespace XSharp.VFP.Tests
    class CpConvertTests
        [Fact, Trait("Category", "CpConvert")];
        method WindowsToDosTests() as void
            // "A" + e acute + n tilde
            Assert.Equal("0h4182A4", (STRING) CpConvert(1252, 850, 0h41E9F1))
            Assert.Equal("0h4182A4", (STRING) CpConvert(1252, 437, 0h41E9F1))
            Assert.Equal("0h41E9F1", (STRING) CpConvert(850, 1252, 0h4182A4))
            Assert.Equal("0h41E9F1", (STRING) CpConvert(437, 1252, 0h4182A4))
            Assert.Equal("0h4182", (STRING) CpConvert(1252, 852, 0h41E9))
        end method

        [Fact, Trait("Category", "CpConvert")];
        method MacintoshTests() as void
            Assert.Equal("0h418E96", (STRING) CpConvert(1252, 10000, 0h41E9F1))
            Assert.Equal("0h41E9F1", (STRING) CpConvert(10000, 1252, 0h418E96))
        end method

        [Fact, Trait("Category", "CpConvert")];
        method CyrillicTests() as void
            Assert.Equal("0hC0C1C2", (STRING) CpConvert(866, 1251, 0h808182))
            Assert.Equal("0h808182", (STRING) CpConvert(1251, 866, 0hC0C1C2))
        end method

        [Fact, Trait("Category", "CpConvert")];
        method StringTests() as void
            var res := CpConvert(1252, 850, "A" + Chr(233))
            Assert.True(IsString(res))
            Assert.Equal("A" + Chr(130), (STRING) res)
            Assert.Equal("A" + Chr(233), (STRING) CpConvert(850, 1252, "A" + Chr(130)))
            Assert.Equal("abc   ", (STRING) CpConvert(1252, 850, "abc   "))
            Assert.Equal("", (STRING) CpConvert(1252, 850, ""))
        end method

        [Fact, Trait("Category", "CpConvert")];
        method BinaryTests() as void
            var res := CpConvert(1252, 850, 0h41E9)
            Assert.True(IsBinary(res))
            Assert.Equal("0h4182", (STRING) res)
        end method

        [Fact, Trait("Category", "CpConvert")];
        method NoConversionTests() as void
            // code page 0, or twice the same one: nothing changes and nothing is checked
            Assert.Equal("0h41E9", (STRING) CpConvert(0, 850, 0h41E9))
            Assert.Equal("0h41E9", (STRING) CpConvert(850, 0, 0h41E9))
            Assert.Equal("0h41E9", (STRING) CpConvert(0, 999, 0h41E9))
            Assert.Equal("0h41E9", (STRING) CpConvert(999, 999, 0h41E9))
            Assert.Equal("0h41E9", (STRING) CpConvert(1252, 1252, 0h41E9))
            // the double byte code pages are not translated
            Assert.Equal("0h41E9F1", (STRING) CpConvert(1252, 932, 0h41E9F1))
            Assert.Equal("0h82A041", (STRING) CpConvert(932, 1252, 0h82A041))
        end method

        [Fact, Trait("Category", "CpConvert")];
        method DecimalsTests() as void
            Assert.Equal("0h4182", (STRING) CpConvert(1252.9, 850.9, 0h41E9))
            Assert.Equal("0h41E9", (STRING) CpConvert(-0.5, 850, 0h41E9))
        end method

        [Fact, Trait("Category", "CpConvert")];
        method InvalidCodePageTests() as void
            Assert.Throws(typeof(XSharp.Error),{ => CpConvert(999, 1252, "A") })
            Assert.Throws(typeof(XSharp.Error),{ => CpConvert(1252, 999, "A") })
            Assert.Throws(typeof(XSharp.Error),{ => CpConvert(1252, 1255, "A") })
            Assert.Throws(typeof(XSharp.Error),{ => CpConvert(1252, 65001, "A") })
            Assert.Throws(typeof(XSharp.Error),{ => CpConvert(999, 850, "") })
        end method

        [Fact, Trait("Category", "CpConvert")];
        method InvalidTypeTests() as void
            Assert.Throws(typeof(XSharp.Error),{ => CpConvert("1252", 850, "A") })
            Assert.Throws(typeof(XSharp.Error),{ => CpConvert(1252, "850", "A") })
            Assert.Throws(typeof(XSharp.Error),{ => CpConvert(1252, 850, 123) })
            Assert.Throws(typeof(XSharp.Error),{ => CpConvert(0, 0, 123) })
        end method
    end class
end namespace
