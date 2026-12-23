USING System
USING System.Collections.Generic
USING System.Linq
USING System.Text
USING XUnit
BEGIN NAMESPACE XSharp.VFP.Tests

#pragma warnings(1998, off)

	CLASS FoxArrayTests
        PRIVATE STATIC gate := Object{} AS OBJECT
        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro

        [Fact, Trait("Category", "FoxArray")];
		ASYNC METHOD SimpleArrayTests() AS VOID
            LOCAL ARRAY a(1)
            Dimension a(10)
            // You cannot assign an array to an element of a FOX array
            AWAIT Assert.ThrowsAsync<Error>( { => a[1] := {1,2,3} })

            Assert.True( IsNil(a[1]),__LINE__:ToString())
            Assert.True( IsNil(a[2]),__LINE__:ToString())
            FillArray(a)
            Assert.True( a[1] == 1 ,__LINE__:ToString())
            Assert.True( a[2] == 2,__LINE__:ToString())
            a:Redim(5,2)
            Assert.True( a[1,1] == 1 ,__LINE__:ToString())
            Assert.True( a[1,2] == 2,__LINE__:ToString())
            Assert.True( a[2,1] == 3,__LINE__:ToString())
            Assert.True( a[5,2] == 10,__LINE__:ToString())
            // Alen with nArrayAttribute
            Assert.Equal(5U,  ALen(a,1) )
            Assert.Equal(2U,  ALen(a,2) )
            Assert.Equal(10U,  ALen(a) )
            // AElement = returns element number
            Assert.True( AElement(a, 1,1) == 1,__LINE__:ToString())
            Assert.True( AElement(a, 1,2) == 2,__LINE__:ToString())
            Assert.True( AElement(a, 2,1) == 3,__LINE__:ToString())
            Assert.True( AElement(a, 2,2) == 4,__LINE__:ToString())
            Assert.True( AElement(a, 3,1) == 5,__LINE__:ToString())
            Assert.True( AElement(a, 3,2) == 6,__LINE__:ToString())
            Assert.True( AElement(a, 4,1) == 7,__LINE__:ToString())
            Assert.True( AElement(a, 4,2) == 8,__LINE__:ToString())
            Assert.True( AElement(a, 5,1) == 9,__LINE__:ToString())
            Assert.True( AElement(a, 5,2) == 10,__LINE__:ToString())
            // Now delete column 1
            FillArray(a)
            Assert.Equal(1U,  ADel(a, 1, 2) )
            Assert.True( a[ 1,1] == 2)
            Assert.True( a[ 1,2] == NIL)
            Assert.True( a[ 2,1] == 4)
            Assert.True( a[ 2,2] == NIL)
            Assert.True( a[ 3,1] == 6)
            Assert.True( a[ 3,2] == NIL)
            Assert.True( a[ 4,1] == 8)
            Assert.True( a[ 4,2] == NIL)
            Assert.True( a[ 5,1] == 10)
            Assert.True( a[ 5,2] == NIL)
            // Now insert column 1
            FillArray(a)
            Assert.Equal(1U,  AIns(a, 1, 2) )
            Assert.True( a[ 1,1] == NIL)
            Assert.True( a[ 1,2] == 1)
            Assert.True( a[ 2,1] == NIL)
            Assert.True( a[ 2,2] == 3)
            Assert.True( a[ 3,1] == NIL)
            Assert.True( a[ 3,2] == 5)
            Assert.True( a[ 4,1] == NIL)
            Assert.True( a[ 4,2] == 7)
            Assert.True( a[ 5,1] == NIL)
            Assert.True( a[ 5,2] == 9)
            FillArray(a)
            Assert.Equal(1U, AIns(a, 2, 2) )
            Assert.True( a[ 1,1] == 1)
            Assert.True( a[ 1,2] == NIL)
            Assert.True( a[ 2,1] == 3)
            Assert.True( a[ 2,2] == NIL)
            Assert.True( a[ 3,1] == 5)
            Assert.True( a[ 3,2] == NIL)
            Assert.True( a[ 4,1] == 7)
            Assert.True( a[ 4,2] == NIL)
            Assert.True( a[ 5,1] == 9)
            Assert.True( a[ 5,2] == NIL)
            FillArray(a)
            // delete row 1
            Assert.Equal(1U, ADel(a, 1, 1) )
            Assert.True( a[ 1,1] == 3)
            Assert.True( a[ 1,2] == 4)
            Assert.True( a[ 2,1] == 5)
            Assert.True( a[ 2,2] == 6)
            Assert.True( a[ 3,1] == 7)
            Assert.True( a[ 3,2] == 8)
            Assert.True( a[ 4,1] == 9)
            Assert.True( a[ 4,2] == 10)
            Assert.True( a[ 5,1] == NIL)
            Assert.True( a[ 5,2] == NIL)

            FillArray(a)
            // delete row 5
            Assert.Equal(1U, ADel(a, 5, 1) )
            Assert.True( a[ 1,1] == 1)
            Assert.True( a[ 1,2] == 2)
            Assert.True( a[ 2,1] == 3)
            Assert.True( a[ 2,2] == 4)
            Assert.True( a[ 3,1] == 5)
            Assert.True( a[ 3,2] == 6)
            Assert.True( a[ 4,1] == 7)
            Assert.True( a[ 4,2] == 8)
            Assert.True( a[ 5,1] == NIL)
            Assert.True( a[ 5,2] == NIL)

            FillArray(a)
            // delete row 5
            Assert.Equal(1U, AIns(a, 1, 1))
            Assert.True( a[ 1,1] == NIL)
            Assert.True( a[ 1,2] == NIL)
            Assert.True( a[ 2,1] == 1)
            Assert.True( a[ 2,2] == 2)
            Assert.True( a[ 3,1] == 3)
            Assert.True( a[ 3,2] == 4)
            Assert.True( a[ 4,1] == 5)
            Assert.True( a[ 4,2] == 6)
            Assert.True( a[ 5,1] == 7)
            Assert.True( a[ 5,2] == 8)


            FillArray(a)
            // delete row 5
            Assert.Equal(1U, AIns(a, 5, 1))
            Assert.True( a[ 1,1] == 1)
            Assert.True( a[ 1,2] == 2)
            Assert.True( a[ 2,1] == 3)
            Assert.True( a[ 2,2] == 4)
            Assert.True( a[ 3,1] == 5)
            Assert.True( a[ 3,2] == 6)
            Assert.True( a[ 4,1] == 7)
            Assert.True( a[ 4,2] == 8)
            Assert.True( a[ 5,1] == NIL)
            Assert.True( a[ 5,2] == NIL)


       // [Fact, Trait("Category", "FoxArray")];
//		METHOD UsualArrayTests() AS VOID
//            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
//            LOCAL ARRAY a(1)
//            DIMENSION a(10)
//            FillArray(a)
//            LOCAL u := a AS USUAL
//            Assert.True(IsArray(u))
//            Assert.True(u[1] == 1)
//            Assert.True(u[10] == 10)
//            DIMENSION u(5,2)
//            Assert.True(u[1,1] == 1)
//            Assert.True(u[1,2] == 2)
//            Assert.True(u[5,2] == 10)
//            //Assert.True(u[6,2] == 10)

        STATIC METHOD FillArray(a AS __FoxArray) AS VOID
            FOR VAR i := 1 TO ALen(a)
                a[i] := i
            NEXT
        [Fact, Trait("Category", "FoxArray")];
        METHOD AinsTests() AS VOID
            LOCAL ARRAY aOneDim ( 4 )

            aOneDim [1] := 1
            aOneDim [2] := 2
            aOneDim [3] := 3
            aOneDim [4] := 4

            ?

            AIns ( aOneDim , 1 )
            ShowArray ( aOneDim )
            ?

            AIns ( aOneDim , 1 , 1 )
            ShowArray ( aOneDim )
            ?

            AIns ( aOneDim , 1 , 0 )
            ShowArray ( aOneDim )
            ?

            AIns ( aOneDim , 1 )
            ShowArray ( aOneDim )
            ?
            FOR VAR i := 1 TO ALen ( aOneDim )

	            Assert.True(IsNil ( aOneDim[i] ),AsString(aOneDim[i]))
	            Assert.True(IsLogic ( aOneDim[i] ),AsString(aOneDim[i]))
            NEXT

            ? "-------- two-dim array ----"
            ?

            DIMENSION aTwoDim ( 2, 4  )
            FOR VAR i := 1 TO ALen (aTwoDim)
               aTwoDim[i] := i
            ENDFOR
            ShowArray ( aTwoDim )
            ?


            // ----  There are 3 options to get this array content

            /*

            a[1] [1,1] = 1 (N)
            a[2] [1,2] = 2 (N)
            a[3] [1,3] = 3 (N)
            a[4] [1,4] = 4 (N)
            a[5] [2,1] = .F. (Nil)
            a[6] [2,2] = .F. (Nil)
            a[7] [2,3] = .F. (Nil)
            a[8] [2,4] = .F. (Nil)

            */

            AIns ( aTwoDim , 2 , 1  )
            ShowArray ( aTwoDim )
            ?

            AIns ( aTwoDim , 2 , 0  )
            ShowArray ( aTwoDim )
            ?

            AIns ( aTwoDim , 2 )
            ShowArray ( aTwoDim )

            // ? AIns ( aTwoDim , 0 , 2 ) //  Exception: 'nElementNumber' number is out of range
            // ? AIns ( aTwoDim , 0  ) //  Exception: 'nElementNumber' number is out of range
            // ? AIns ( aTwoDim , 3  ) //  Exception: 'nElementNumber' number is out of range
            // ? AIns ( aTwoDim , 2 , 4 ) // Exception 'nInsertType' number is out of range

            // ------------------------

            FOR VAR i := 1 TO ALen (aTwoDim)
               aTwoDim[i] := i
            ENDFOR

            AIns ( aTwoDim , 1 , 2  )

            Assert.True(IsNil(aTwoDim [1,1]))
            Assert.True(IsNil(aTwoDim [2,1]))
            Assert.True(IsLogic(aTwoDim [1,1]))
            Assert.True(IsLogic(aTwoDim [2,1]))
            /*
            a[1] [1,1] = .F. (NIL)
            a[2] [1,2] = 1 (N)
            a[3] [1,3] = 2 (N)
            a[4] [1,4] = 3 (N)
            a[5] [2,1] = .F. (NIL)
            a[6] [2,2] = 5 (N)
            a[7] [2,3] = 6 (N)
            a[8] [2,4] = 7 (N)
            */
            ShowArray ( aTwoDim )
            ?
            AIns ( aTwoDim , 2 , 2  )
            Assert.True(IsNil(aTwoDim [1,2]),__LINE__:ToString())
            Assert.True(IsNil(aTwoDim [2,2]),__LINE__:ToString())
            Assert.True(IsLogic(aTwoDim [1,2]),__LINE__:ToString())
            Assert.True(IsLogic(aTwoDim [2,2]),__LINE__:ToString())

        [Fact, Trait("Category", "FoxArray")];
        METHOD ASubScriptTests() AS VOID
            LOCAL x, y AS DWORD
            LOCAL ARRAY aTest(1)
            DIMENSION aTest(4)

             aTest[1] :=  'E'
             aTest[2] :=  'F'
             aTest[3] :=  'G'
             aTest[4] :=  'H'
            ShowArray(aTest)

            ? aTest [ ASubscript ( aTest , 4 , 1) ] // "H"
            ? aTest [ ASubscript ( aTest , 2 , 1) ] // "F"

            Assert.True( "H" == (STRING) aTest [ASubscript ( aTest , 4 , 1)])
            Assert.True( "F" == (STRING) aTest [ASubscript ( aTest , 2 , 1)])
            // ? aTest [ ASubscript ( aTest , 4 ) ] // Fox and X# compile error - third param is missing

            // ? ASubscript ( aTest , 8 , 1) // throws the exception 'nElementNumber' number is out of range
            // ? ASubscript ( aTest , 4 , 2) // throws the exception "a one-dimensional array has no columns"

            DIMENSION aTest(2,3)

            /*

            now the content OF the ARRAY looks like

            aTest[1] [1,1] = E (C)
            aTest[2] [1,2] = F (C)
            aTest[3] [1,3] = G (C)
            aTest[4] [2,1] = H (C)
            aTest[5] [2,2] = .F. (NIL)
            aTest[6] [2,3] = .F. (NIL)

            */


            x := ASubscript (aTest , 4 , 1 ) // Element 4 , 1 = get the corresponding row subscript
            y := ASubscript (aTest , 4 , 2 ) // Element 4 , 2 = get the corresponding col subscript
            ? "aTest ["+x:Tostring()+"," + y:Tostring()+ "] must show 'H':" , aTest [x,y]

            Assert.True( "H" == (STRING) aTest [x,y])


            x := ASubscript (aTest , 3 , 1 ) // Element 3 , 1 = get the corresponding row subscript
            y := ASubscript (aTest , 3 , 2 ) // Element 3 , 2 = get the corresponding col subscript
            ? "aTest ["+x:Tostring()+"," + y:Tostring()+ "] must show 'G':" , aTest [x,y]
            Assert.True( "G" == (STRING) aTest [x,y])

            x := ASubscript (aTest , 6 , 1 ) // Element 6 , 1 = get the corresponding row subscript
            y := ASubscript (aTest , 6 , 2 ) // Element 6 , 2 = get the corresponding col subscript
            ? "aTest ["+x:Tostring()+"," + y:Tostring()+ "] must show '.F.':" , aTest [x,y]
            Assert.True( .F. == (LOGIC) aTest [x,y])

        [Fact, Trait("Category", "FoxArray")];
		ASYNC METHOD ALenTests() AS VOID
            LOCAL ARRAY arr (1)
			DIMENSION arr(1,1)
            Assert.Equal(1U, ALen(arr,0))
            Assert.Equal(1U, ALen(arr,1))
            Assert.Equal(1U, ALen(arr,2))

			DIMENSION arr(3,1)
            Assert.Equal(3U, ALen(arr,0))
            Assert.Equal(3U, ALen(arr,1))
            Assert.Equal(1U, ALen(arr,2))

			DIMENSION arr(1,3)
            Assert.Equal(3U, ALen(arr,0))
            Assert.Equal(1U, ALen(arr,1))
            Assert.Equal(3U, ALen(arr,2))
            Assert.Throws<ArgumentOutOfRangeException>( { => ALen(arr,3) == 3 })

            DIMENSION arr(4,5)
            Assert.Equal(20U, ALen(arr,0))
            Assert.Equal(4U,  ALen(arr,1))
            Assert.Equal(5U,  ALen(arr,2))

            DIMENSION arr(100)
            Assert.Equal(100U, ALen(arr,0))
            Assert.Equal(100U, ALen(arr,1))
            Assert.Equal(0U,   ALen(arr,2))

        // DIMENSION with sizes that are not DWORD: INT, a function returning LONG, FLOAT, USUAL.
        // Decimals are truncated, like in VFP (DIMENSION a[2.7] gives 2 elements).
        [Fact, Trait("Category", "FoxArray")];
		METHOD DimensionSizeTypesTests() AS VOID
            LOCAL ARRAY arr (1)
            LOCAL nRows := 3 AS INT
            LOCAL nCols := 2 AS INT
            LOCAL fSize := 2.7 AS FLOAT
            LOCAL uSize := 4 AS USUAL
            DIMENSION arr(nRows)
            Assert.Equal(3U, ALen(arr,0))
            DIMENSION arr(nRows, nCols)
            Assert.Equal(3U, ALen(arr,1))
            Assert.Equal(2U, ALen(arr,2))
            DIMENSION arr(GetLong())
            Assert.Equal(5U, ALen(arr,0))
            DIMENSION arr(fSize)
            Assert.Equal(2U, ALen(arr,0))
            DIMENSION arr(uSize, nCols)
            Assert.Equal(4U, ALen(arr,1))
            Assert.Equal(2U, ALen(arr,2))
            arr[4,2] := "kept"
            DIMENSION arr(uSize, 2)
            Assert.Equal("kept", arr[4,2])

        STATIC METHOD GetLong() AS LONG
            RETURN 5
    END CLASS

    CLASS ALinesTests
        [Fact, Trait("Category", "ALines")];
        METHOD BasicParsingTest() AS VOID
            DIMENSION aTest[1]
            LOCAL cText := e"Line1\r\nLine2\r\nLine3\r\nLine4" AS STRING

            VAR nCount := aLines(aTest, cText)

            Assert.Equal(4, (INT)nCount)
            Assert.Equal(4, (INT)ALen(aTest))
            Assert.Equal("Line1", aTest[1])
            Assert.Equal("Line2", aTest[2])
            Assert.Equal("Line3", aTest[3])
            Assert.Equal("Line4", aTest[4])
        END METHOD

        [Fact, Trait("Category", "ALines")];
        METHOD CustomSeparatorTest() AS VOID
            DIMENSION aTest[1]
            VAR nCount := aLines(aTest, "A,B,C", 0, ",")

            Assert.Equal(3, (INT)nCount)
            Assert.Equal("B", aTest[2])
        END METHOD

        [Fact, Trait("Category", "ALines")];
        METHOD MultiSeparatorTest() AS VOID
            DIMENSION aTest[1]
            VAR nCount := aLines(aTest, "One.Two,Three;Four", 0, ".", ",", ";")

            Assert.Equal(4, (INT)nCount)
            Assert.Equal("Two", aTest[2])
            Assert.Equal("Three", aTest[3])
        END METHOD


        [Fact, Trait("Category", "ALines")];
        METHOD FlagTrimTest() AS VOID
            DIMENSION aTest[1]
            VAR cText := "  Item1  ,  Item2  "

            && Without Trim
            aLines(aTest, cText, 0, ",")
            Assert.Equal("  Item1  ", aTest[1])

            && With Trim
            aLines(aTest, cText, 1, ",")
            Assert.Equal("Item1", aTest[1])
            Assert.Equal("Item2", aTest[2])
        END METHOD

        [Fact, Trait("Category", "ALines")];
        METHOD FlagNoEmptyTest() AS VOID
            DIMENSION aTest[1]
            VAR cText := "A,,B,,,C"

            && Without flag (must include empty lines)
            VAR nAll := aLines(aTest, cText, 0, ",")
            Assert.Equal(6, (INT)nAll)

            && With flag (just content)
            VAR nNoEmpty := aLines(aTest, cText, 4, ",")
            Assert.Equal(3, (INT)nNoEmpty)
            Assert.Equal("B", aTest[2])
            Assert.Equal("C", aTest[3])
        END METHOD

        [Fact, Trait("Category", "ALines")];
        METHOD FlagCaseInsensitiveTest() AS VOID
            DIMENSION aTest[1]
            VAR cText := "User<br>Name<BR>Age"

            && No flag (case sensitive) -> do not cut <BR>
            VAR nSensitive := aLines(aTest, cText, 0, "<br>")
            Assert.Equal(2, (INT)nSensitive)

            && With flag (case insensitive) -> cut <BR>
            VAR nInsensitive := aLines(aTest, cText, 8, "<br>")
            Assert.Equal(3, (INT)nInsensitive)
            Assert.Equal("Age", aTest[3])
        END METHOD

        [Fact, Trait("Category", "ALines")];
        METHOD FlagIncludeSeparatorTest() AS VOID
            DIMENSION aTest[1]
            VAR cText := "A,B"

            VAR nCount := aLines(aTest, cText, 16, ",")
            Assert.Equal(3, (INT)nCount)
            Assert.Equal("A", aTest[1])
            Assert.Equal(",", aTest[2])
            Assert.Equal("B", aTest[3])
        END METHOD

        [Fact, Trait("Category", "ALines")];
        METHOD FlagIncludeLastTest() AS VOID
            DIMENSION aTest[1]
            VAR cText := "A,B,"

            && Case 1: without flag (default) -> "A", "B" (ignore last empty)
            VAR nCount1 := aLines(aTest, cText, 0, ",")
            Assert.Equal(2, (INT)nCount1)
            Assert.Equal("B", aTest[2])

            && Case 2: with flag -> "A", "B", "" (include last empty)
            VAR nCount2 := aLines(aTest, cText, 2, ",")
            Assert.Equal(3, (INT)nCount2)
            Assert.Equal("", aTest[3])

        END METHOD


        [Fact, Trait("Category", "FoxArray")];
        METHOD AScanSearchColumnAndFlagsTest() AS VOID
            // Expected values from VFP 9
            LOCAL a := __FoxArray{4, 3} AS __FoxArray
            a[1,1] := "x" ; a[1,2] := "GpGraphics" ; a[1,3] := 1
            a[2,1] := "y" ; a[2,2] := "gpgraphics" ; a[2,3] := 2
            a[3,1] := "z" ; a[3,2] := "GpGraph"    ; a[3,3] := 3
            a[4,1] := "w" ; a[4,2] := 5            ; a[4,3] := 4
            LOCAL lExact := SetExact() AS LOGIC
            SetExact( FALSE )
            TRY
                // flags 0: case-sensitive, SET EXACT (off): "GpG" matches "GpGraphics"
                Assert.Equal( 5U, AScan( a, "gpgraphics", 1, -1, 2, 0 ) )
                Assert.Equal( 2U, AScan( a, "GpGraph", 1, -1, 2, 0 ) )
                Assert.Equal( 2U, AScan( a, "GpG", 1, -1, 2, 0 ) )
                // 1: case-insensitive
                Assert.Equal( 2U, AScan( a, "gpgraphics", 1, -1, 2, 1 ) )
                // 4 alone is ignored; 2+4: EXACT ON
                Assert.Equal( 2U, AScan( a, "GpGraph", 1, -1, 2, 4 ) )
                Assert.Equal( 8U, AScan( a, "GpGraph", 1, -1, 2, 6 ) )
                Assert.Equal( 0U, AScan( a, "GpG", 1, -1, 2, 6 ) )
                Assert.Equal( 8U, AScan( a, "GpGraph", 1, -1, 0, 7 ) )
                // 8: row number
                Assert.Equal( 2U, AScan( a, "gpgraphics", 1, -1, 2, 8 ) )
                Assert.Equal( 1U, AScan( a, "gpgraphics", 1, -1, 2, 9 ) )
                Assert.Equal( 3U, AScan( a, "GpGraph", 1, -1, 2, 14 ) )
                Assert.Equal( 1U, AScan( a, "GpGraph", 1, -1, 0, 8 ) )
                // numbers; with a column, start and count are rows
                Assert.Equal( 4U, AScan( a, 5, 1, -1, 2, 8 ) )
                Assert.Equal( 2U, AScan( a, 2, 1, -1, 3, 8 ) )
                Assert.Equal( 0U, AScan( a, "GpGraph", 4, -1, 2, 8 ) )
                Assert.Equal( 1U, AScan( a, "GpGraph", 1, 2, 2, 8 ) )
            FINALLY
                SetExact( lExact )
            END TRY

        [Fact, Trait("Category", "FoxArray")];
        METHOD ALinesThirdParameterTest() AS VOID
            // VFP 9: a string 3rd parameter is the first parse character (no trim)
            LOCAL a := __FoxArray{1} AS __FoxArray
            Assert.Equal( 3U, ALines( a, "a,b , c", "," ) )
            Assert.Equal( "b ", a[2] )
            Assert.Equal( " c", a[3] )
            Assert.Equal( 3U, ALines( a, "a,b , c", 1, "," ) )
            Assert.Equal( "b", a[2] )
            // lTrim
            Assert.Equal( 3U, ALines( a, "a,b , c", TRUE, "," ) )
            Assert.Equal( "c", a[3] )

    END CLASS
END NAMESPACE
