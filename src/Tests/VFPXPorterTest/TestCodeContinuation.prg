// TestCodeContinuation.prg
// Tests for CodeConverter: IsContinuedLine (";" followed by an && comment) and VFP declaration types

USING System
USING System.Collections.Generic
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

        [TestMethod];
        METHOD DeclarationTypesBecomeUsual() AS VOID
            // VFP type names are hints only (an omitted parameter is .F.): they become AS USUAL
            Assert.AreEqual( "lparameters tx AS USUAL,ty AS USUAL", CodeConverter.ConvertDeclarationTypesInLine( "lparameters tx as number,ty as Integer" ) )
            Assert.AreEqual( e"\t, tnSize AS USUAL ;\t\t&& size as integer", CodeConverter.ConvertDeclarationTypesInLine( e"\t, tnSize as Number ;\t\t&& size as integer" ) )
            Assert.AreEqual( "local loObj AS USUAL, lnX AS USUAL", CodeConverter.ConvertDeclarationTypesInLine( "local loObj as Object of mylib.vcx, lnX as Long" ) )
            Assert.AreEqual( "lparameters taArray AS USUAL", CodeConverter.ConvertDeclarationTypesInLine( "lparameters taArray as array" ) )
            // Class and COM names are hints too
            Assert.AreEqual( "local loForm AS USUAL", CodeConverter.ConvertDeclarationTypesInLine( "local loForm as Form" ) )
            Assert.AreEqual( "lparameters toBrush AS USUAL, tnWidth AS USUAL", CodeConverter.ConvertDeclarationTypesInLine( "lparameters toBrush as Brush, tnWidth AS USUAL" ) )
            Assert.AreEqual( "LOCAL loXML AS USUAL", CodeConverter.ConvertDeclarationTypesInLine( "LOCAL loXML AS MSXML2.DOMDocument" ) )
            Assert.AreEqual( "LOCAL m.liIndex, m.loXs AS USUAL", CodeConverter.ConvertDeclarationTypesInLine( "LOCAL m.liIndex, m.loXs as Collection" ) )
            Assert.AreEqual( "local loGfx AS USUAL, lnX AS USUAL", CodeConverter.ConvertDeclarationTypesInLine( "local loGfx as gpGraphics of _gdiplus.vcx, lnX as Long" ) )
            // Text in strings and comments is left alone
            Assert.AreEqual( "local lcX AS USUAL && as Form", CodeConverter.ConvertDeclarationTypesInLine( "local lcX as String && as Form" ) )

        [TestMethod];
        METHOD DeclarationTypesOnContinuedLines() AS VOID
            // Through the converter: every line of a continued LPARAMETERS, not other statements
            VAR cvt := CodeConverter{ FALSE, FALSE, FALSE, FALSE, FALSE }
            cvt:ProcessProcedure( e"lparameters tcAlias as string ;  && the alias\r\n\t, tnCols as Integer\r\nx = y as integer", "test" )
            VAR result := cvt:ToString()
            StringAssert.Contains( result, "lparameters tcAlias AS USUAL ;  && the alias" )
            StringAssert.Contains( result, ", tnCols AS USUAL" )
            StringAssert.Contains( result, "x = y as integer" )

        [TestMethod];
        METHOD ParameterMDotIsRemoved() AS VOID
            // VFP accepts m. on declared parameters, X# does not
            Assert.IsTrue( CodeConverter.IsParameterDeclaration( "PROC ReportOutputCleanup( ;" ) )
            Assert.IsTrue( CodeConverter.IsParameterDeclaration( "  lparameters m.tnX" ) )
            Assert.IsTrue( CodeConverter.IsParameterDeclaration( "PARAMETERS m.tnX" ) )
            Assert.IsTrue( CodeConverter.IsParameterDeclaration( "PROTECTED FUNCTION Foo(m.a)" ) )
            Assert.IsFalse( CodeConverter.IsParameterDeclaration( "LOCAL m.a" ) )
            Assert.IsFalse( CodeConverter.IsParameterDeclaration( "m.a = 1" ) )
            Assert.AreEqual( "PROC Foo( tiSelect, tlReset )", CodeConverter.StripParameterMDotInLine( "PROC Foo( m.tiSelect, M.tlReset )" ) )
            Assert.AreEqual( "   tiSelect, tlReset, ;", CodeConverter.StripParameterMDotInLine( "   m.tiSelect, m.tlReset, ;" ) )
            Assert.AreEqual( "LPARAMETERS tnX, toForm.m", CodeConverter.StripParameterMDotInLine( "LPARAMETERS m.tnX, toForm.m" ) )
            // Text in strings and comments is left alone
            Assert.AreEqual( "LPARAMETERS tnX && m.tnX is the size", CodeConverter.StripParameterMDotInLine( "LPARAMETERS m.tnX && m.tnX is the size" ) )
            // Through the converter: the whole continued header, not the code
            VAR cvt := CodeConverter{ FALSE, FALSE, FALSE, FALSE, FALSE }
            cvt:ProcessProcedure( e"PROC Cleanup( ;\r\n   m.tiSelect, ;\r\n   m.toSH )\r\nm.toSH.Execute(m.tiSelect)", "test" )
            VAR result := cvt:ToString()
            StringAssert.Contains( result, "   tiSelect, ;" )
            StringAssert.Contains( result, "   toSH )" )
            StringAssert.Contains( result, "m.toSH.Execute(m.tiSelect)" )

        [TestMethod];
        METHOD CommentEndingWithSemicolon() AS VOID
            // In VFP 9 the line after a comment ending with ';' is part of the comment
            Assert.IsTrue( CodeConverter.CommentEndsWithSemicolon( "IF x = 1 && AND ;" ) )
            Assert.IsTrue( CodeConverter.CommentEndsWithSemicolon( "y = 5 && comment;   " ) )
            Assert.IsTrue( CodeConverter.CommentEndsWithSemicolon( "* star comment ;" ) )
            Assert.IsTrue( CodeConverter.CommentEndsWithSemicolon( "  && b ;" ) )
            Assert.IsFalse( CodeConverter.CommentEndsWithSemicolon( "y = 5 && a;b" ) )
            Assert.IsFalse( CodeConverter.CommentEndsWithSemicolon( "x = a + ; && comment;" ), "the statement continues" )
            Assert.IsFalse( CodeConverter.CommentEndsWithSemicolon( e"x = \"a && b ;\"" ), "&& in a string" )
            Assert.IsFalse( CodeConverter.CommentEndsWithSemicolon( "  * b ;", TRUE ), "a multiplication on a continued line" )

        [TestMethod];
        METHOD LineAfterCommentEndingWithSemicolon() AS VOID
            VAR lines := List<STRING>{ <STRING>{ ;
                "IF VARTYPE(m.toListener) = " + e"\"O\"" + " && AND ;", ;
                e"\t(NOT m.toListener.IsSuccessor)", ;
                "y = 5 && a ;", ;
                "&& b ;", ;
                "y = 9", ;
                "x = a + ;", ;
                "  * b ;", ;
                "  + c", ;
                "TEXT TO lc", ;
                "&& in text ;", ;
                "not a comment", ;
                "ENDTEXT" } }
            Assert.AreEqual( 2, CodeConverter.CommentContinuedComments( lines ) )
            Assert.AreEqual( e"\t&& (NOT m.toListener.IsSuccessor)", lines[1] )
            Assert.AreEqual( "&& b ;", lines[3] )
            Assert.AreEqual( "&& y = 9", lines[4] )
            Assert.AreEqual( "  + c", lines[7] )
            Assert.AreEqual( "not a comment", lines[10] )

    END CLASS

END NAMESPACE
