// TestPropertiesMemo.prg
// Tests for SCXVCXItem.ParsePropertiesMemo (PROPERTIES memo of SCX/VCX records)

USING System
USING System.Collections.Generic
USING Microsoft.VisualStudio.TestTools.UnitTesting
USING VFPXPorterLib

BEGIN NAMESPACE VFPXPorterTest

    [TestClass];
    CLASS TestPropertiesMemo

        // VFP long value: "name = " + 517 x CHR(1) + length on 8 chars + value
        PRIVATE STATIC METHOD LongValue( name AS STRING, value AS STRING ) AS STRING
            RETURN name + " = " + String{ (CHAR) 1, 517 } + value:Length:ToString():PadLeft( 8 ) + value

        [TestMethod];
        METHOD ParsesSimpleLines() AS VOID
            VAR props := SCXVCXItem.ParsePropertiesMemo( "Height = 250" + e"\r\n" + "Caption = ""a = b""" + e"\r\n" + "Empty = " + e"\r\n" )
            Assert.AreEqual( 3, props:Count )
            Assert.AreEqual( "Height", props[0]:Key )
            Assert.AreEqual( "250", props[0]:Value )
            Assert.AreEqual( """a = b""", props[1]:Value, "only the first = separates name and value" )
            Assert.AreEqual( "", props[2]:Value )

        [TestMethod];
        METHOD ParsesLongValueWithLineBreaks() AS VOID
            VAR xml := "<VFPData>" + e"\r" + "<memberdata name=""load"" type=""method""/>" + e"\r" + "<memberdata name=""init"" type=""method""/>" + e"\r" + "</VFPData>"
            VAR memo := "mmx = 0" + e"\r\n" + TestPropertiesMemo.LongValue( "_memberdata", xml ) + e"\r\n" + "orientation = 0" + e"\r\n"
            VAR props := SCXVCXItem.ParsePropertiesMemo( memo )
            Assert.AreEqual( 3, props:Count, "the XML lines must not become properties" )
            Assert.AreEqual( "_memberdata", props[1]:Key )
            Assert.AreEqual( xml, props[1]:Value )
            Assert.AreEqual( "orientation", props[2]:Key )
            Assert.AreEqual( "0", props[2]:Value )

        [TestMethod];
        METHOD LongValueAtEndAndTruncated() AS VOID
            // Last property, no trailing line break
            VAR props := SCXVCXItem.ParsePropertiesMemo( TestPropertiesMemo.LongValue( "Comment", "x" + e"\r\n" + "y" ) )
            Assert.AreEqual( 1, props:Count )
            Assert.AreEqual( "x" + e"\r\n" + "y", props[0]:Value )
            // Declared length larger than the memo: keep what is there, no exception
            VAR cut := "Tag = " + String{ (CHAR) 1, 517 } + "     100" + "short"
            props := SCXVCXItem.ParsePropertiesMemo( cut )
            Assert.AreEqual( "short", props[0]:Value )

        [TestMethod];
        METHOD EmptyOrNoProperties() AS VOID
            Assert.AreEqual( 0, SCXVCXItem.ParsePropertiesMemo( "" ):Count )
            Assert.AreEqual( 0, SCXVCXItem.ParsePropertiesMemo( NULL ):Count )
            Assert.AreEqual( 0, SCXVCXItem.ParsePropertiesMemo( e"\r\n\r\nno equal sign\r\n" ):Count )

    END CLASS

END NAMESPACE
