// TestCodeContinuation.prg
// Tests for CodeConverter.IsContinuedLine (VFP ";" continuation followed by an && comment)

USING System
USING Microsoft.VisualStudio.TestTools.UnitTesting
USING VFPXPorterLib

BEGIN NAMESPACE VFPXPorterTest

    [TestClass];
    CLASS TestCodeContinuation

        [TestMethod];
        METHOD PlainContinuation() AS VOID
            Assert.IsTrue( CodeConverter.IsContinuedLine( "lparameters ;" ) )
            Assert.IsTrue( CodeConverter.IsContinuedLine( "lparameters ;   " ) )
            Assert.IsFalse( CodeConverter.IsContinuedLine( "lparameters tnSize" ) )
            Assert.IsFalse( CodeConverter.IsContinuedLine( "" ) )
            Assert.IsFalse( CodeConverter.IsContinuedLine( NULL ) )

        [TestMethod];
        METHOD ContinuationWithComment() AS VOID
            // gpfont.create: the exporter used to insert its thisObject line inside the LPARAMETERS statement
            Assert.IsTrue( CodeConverter.IsContinuedLine( e"\ttvFontNameOrFamily ;\t&& Font name or Fontfamily (created separately)" ) )
            Assert.IsTrue( CodeConverter.IsContinuedLine( "  , tnSize as Number ;   && size in units;" ) )
            Assert.IsFalse( CodeConverter.IsContinuedLine( "  , tnUnit as integer   && see GDIPLUS_Unit_xxx values;" ) )

        [TestMethod];
        METHOD AmpersandsInStrings() AS VOID
            // "&&" inside a string is not a comment
            Assert.IsFalse( CodeConverter.IsContinuedLine( e"x = \"a && b ;\"" ) )
            Assert.IsTrue( CodeConverter.IsContinuedLine( "x = 'a && b' + ;" ) )
            Assert.IsTrue( CodeConverter.IsContinuedLine( "x = [a && b] + ; && comment" ) )

    END CLASS

END NAMESPACE
