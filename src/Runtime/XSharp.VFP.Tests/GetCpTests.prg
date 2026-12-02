using System
using XUnit
using XSharp.VFP

begin namespace XSharp.VFP.Tests
    // Stands in for the dialog: keeps what GETCP() sends to it and selects the code page it gets
    class GetCpProvider inherit HeadlessUIProvider implements IVfpUIProvider
        public property Calls as long auto
        public property CodePage as long auto
        public property Text as string auto
        public property DialogTitle as string auto

        public override method GetCp(nCodePage as long, cText as string, cDialogTitle as string) as long
            self:Calls += 1
            self:CodePage := nCodePage
            self:Text := cText
            self:DialogTitle := cDialogTitle
            return nCodePage
        end method
    end class

    class GetCpTests
        [Fact, Trait("Category", "GetCp")];
        method ArgumentsTests() as void
            var oPrev := VfpUIService.Provider
            var oDialog := GetCpProvider{}
            try
                VfpUIService.Provider := oDialog
                Assert.Equal(1252, GetCp(1252, "Select a Code Page", "Code Page Selection"))
                Assert.Equal(1252, oDialog:CodePage)
                Assert.Equal("Select a Code Page", oDialog:Text)
                Assert.Equal("Code Page Selection", oDialog:DialogTitle)
            finally
                VfpUIService.Provider := oPrev
            end try
        end method

        [Fact, Trait("Category", "GetCp")];
        method NoArgumentsTests() as void
            var oPrev := VfpUIService.Provider
            var oDialog := GetCpProvider{}
            try
                VfpUIService.Provider := oDialog
                Assert.Equal(0, GetCp())
                Assert.Equal(1, oDialog:Calls)
                Assert.Equal(0, oDialog:CodePage)
                Assert.Equal("", oDialog:Text)
                Assert.Equal("", oDialog:DialogTitle)
            finally
                VfpUIService.Provider := oPrev
            end try
        end method

        [Fact, Trait("Category", "GetCp")];
        method DecimalsTests() as void
            var oPrev := VfpUIService.Provider
            var oDialog := GetCpProvider{}
            try
                VfpUIService.Provider := oDialog
                Assert.Equal(1252, GetCp(1252.7))
                Assert.Equal(850, GetCp(850.2, "Text"))
            finally
                VfpUIService.Provider := oPrev
            end try
        end method

        [Fact, Trait("Category", "GetCp")];
        method InvalidTypeTests() as void
            var oPrev := VfpUIService.Provider
            var oDialog := GetCpProvider{}
            try
                VfpUIService.Provider := oDialog
                Assert.Throws(typeof(XSharp.Error), { => GetCp("1252") })
                Assert.Throws(typeof(XSharp.Error), { => GetCp(.T.) })
                Assert.Throws(typeof(XSharp.Error), { => GetCp(NIL, "Text") })
                Assert.Throws(typeof(XSharp.Error), { => GetCp(1252, 123) })
                Assert.Throws(typeof(XSharp.Error), { => GetCp(1252, "Text", 123) })
                // the dialog is not shown
                Assert.Equal(0, oDialog:Calls)
            finally
                VfpUIService.Provider := oPrev
            end try
        end method

        [Fact, Trait("Category", "GetCp")];
        method HeadlessTests() as void
            var oPrev := VfpUIService.Provider
            try
                VfpUIService.Provider := HeadlessUIProvider{}
                Assert.Equal(0, GetCp(1252))
            finally
                VfpUIService.Provider := oPrev
            end try
        end method
    end class
end namespace
