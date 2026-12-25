//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING System.Linq
USING System.Text
USING XUnit


// WinBool test
BEGIN NAMESPACE XSharp.RT.Tests

	CLASS ClipperCallingTests

		[Fact, Trait("Category", "Clipper")];
		METHOD Clippertest AS VOID
			Assert.Equal(0, SELF:Mtest() )
			Assert.Equal(1, SELF:Mtest(1) )
			Assert.Equal(2, SELF:Mtest(1,2) )
			Assert.Equal(3, SELF:Mtest(1,2,3) )
			Assert.Equal(4, SELF:Mtest(1,2,3,4) )
			Assert.Equal(0, SMtest() )
			Assert.Equal(1, SMtest(1) )
			Assert.Equal(2, SMtest(1,2) )
			Assert.Equal(3, SMtest(1,2,3) )
			Assert.Equal(4, SMtest(1,2,3,4) )
		    Assert.Equal( 1, Ftest( 1 ) )
		    Assert.Equal( 1, Ftest( 2 ) )
		    Assert.Equal( 2, Ftest( 1, 2 ) )
		    Assert.Equal( TRUE, TestFunc( 1, "2" ) )
		    Assert.Equal( TRUE, TestFunc( 1, "2", 3 ) )
			Assert.Equal( FALSE, TestFunc() )

      Assert.Equal( TRUE, TestFunc4( 1 ) == 1 )
      Assert.Equal( TRUE, TestFunc4( "2" ) == "2" )
      Assert.Equal( TRUE, TestFunc4( 123.456 ) == 123.456 )
      Assert.Equal( TRUE, TestFunc4( 1957.12.20 ) == 1957.12.20 )
      Assert.Equal( TRUE, TestFunc4( TRUE ) == .T. )
      Assert.Equal( TRUE, TestFunc4( FALSE ) == .F. )
      Assert.Equal( TRUE, TestFunc5( , 1 ) == 1 )
      Assert.Equal( TRUE, TestFunc5( , "2" ) == "2" )
      Assert.Equal( TRUE, TestFunc5( , 123.456 ) == 123.456 )
      Assert.Equal( TRUE, TestFunc5( , 1957.12.20 ) == 1957.12.20 )
      Assert.Equal( TRUE, TestFunc5( , TRUE ) == .T. )
      Assert.Equal( TRUE, TestFunc5( , FALSE ) == .F. )
      Assert.Equal( TRUE, TestFunc5() == NIL )
      Assert.Equal( TRUE, TestFunc5( 1 ) == NIL )

        [Fact, Trait("Category", "Clipper")];
        METHOD NumericOverloads() AS VOID
            Assert.Equal("unsigned", TestNumericOverload(1u))
            Assert.Equal("signed", (STRING)_CallClipFunc("TestNumericOverload", -1))
            // USUAL stores a DWORD as INT when it fits, otherwise as FLOAT.
            Assert.Equal("signed", (STRING)_CallClipFunc("TestNumericOverload", 1u))
            FOREACH VAR value IN <USUAL>{1.5, -1.5, UInt32.MaxValue}
                VAR failure := Assert.ThrowsAny<Error>({ => _CallClipFunc("TestNumericOverload", value) })
                Assert.Equal((DWORD)EG_AMBIGUOUSMETHOD, failure:GenCode)
            NEXT
            RETURN

		METHOD MTest( x, y, z ) AS INT CLIPPER
			RETURN pcount()

		STATIC METHOD SMtest( x, y, z ) AS INT CLIPPER
			RETURN pcount()


	END CLASS
END NAMESPACE



FUNCTION TestNumericOverload(value AS INT) AS STRING
    RETURN "signed"

FUNCTION TestNumericOverload(value AS DWORD) AS STRING
    RETURN "unsigned"

STATIC FUNCTION FTest( x, y, z ) AS INT CLIPPER
   RETURN pcount()

STATIC FUNCTION TestFunc( x, y ) AS LOGIC CLIPPER
   RETURN x == 1 .AND. y == "2"


STATIC FUNCTION TestFunc4( x ) AS USUAL CLIPPER
   RETURN  _GetFParam( 1 )

STATIC FUNCTION TestFunc5( x, y ) AS USUAL CLIPPER
   RETURN _GetFParam( 2 )
