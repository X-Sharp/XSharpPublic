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

#pragma warnings(165, off)  // unassigned variables

// Array tests are not working correctly yet with the current build
BEGIN NAMESPACE XSharp.RT.Tests


    CLASS ArrayTests

 		[Trait("Category", "Array")];
		[Fact];
        METHOD AsortFuncTest() AS VOID
            LOCAL FUNCTION SortFunc(a AS USUAL,b AS USUAL) AS INT
                IF upper(a) < upper(b)
                    RETURN -1
                ELSEIF upper(a) > upper(b)
                    RETURN 1
                ENDIF
                RETURN 0
            END FUNCTION
            LOCAL testArray AS ARRAY
            testArray  := {"Fred", "Kate", "Fred", "ALVIN", "friend"}
            ASortFunc(testArray, 1,ALen(testArray), SortFunc)
            Assert.Equal(testArray[1],"ALVIN")
            Assert.Equal(testArray[2],"Fred")
            Assert.Equal(testArray[3],"Fred")
            Assert.Equal(testArray[4],"friend")
            Assert.Equal(testArray[5],"Kate")
		RETURN
    [Trait("Category", "Array")];
    [Fact];
     METHOD AsortExTest() AS VOID
         LOCAL testArray AS ARRAY
         testArray  := {"Fred", "Kate", "Fred", "ALVIN", "friend"}
         // Use multi line codeblock feature below
         ASortEx(testArray, 1,ALen(testArray), {|a,b|
             IF upper(a) < upper(b)
                 RETURN -1
             ELSEIF upper(a) > upper(b)
                 RETURN 1
             ENDIF
             RETURN 0
            })
         Assert.Equal(testArray[1],"ALVIN")
         Assert.Equal(testArray[2],"Fred")
         Assert.Equal(testArray[3],"Fred")
         Assert.Equal(testArray[4],"friend")
         Assert.Equal(testArray[5],"Kate")
         RETURN

 		[Trait("Category", "Array")];
		[Fact];
		METHOD ArrayCreateTest() AS VOID
			LOCAL testArray := ArrayNew(2,3) AS ARRAY
			Assert.NotEqual(NULL,testArray)
			Assert.Equal((DWORD)2, ALen(testArray))
			Assert.Equal((DWORD)3,(ALen(testArray[1])))
		RETURN
 		[Trait("Category", "Array")];
		[Fact];
		METHOD ArrayFillTest() AS VOID
			LOCAL testArray := ArrayNew(3) AS ARRAY
			AFill(testArray, 42)
			Assert.Equal( 42 , (INT) testArray[1])
			Assert.Equal( 42 , (INT) testArray[2])
			Assert.Equal( 42 , (INT) testArray[3])
		RETURN
 		[Trait("Category", "Array")];
		[Fact];
		METHOD ArraySwapTest() AS VOID
			LOCAL testArray := {1,2,3} AS ARRAY
			LOCAL newValue := 4 AS INT
			LOCAL oldValue := ArraySwap(testArray, 2,newValue) AS USUAL
			Assert.Equal( 2 , (INT) oldValue)
			Assert.Equal( 4 , (INT) testArray[2])
		RETURN

 		[Trait("Category", "Array")];
		[Fact];
		METHOD ArrayDeleteTest() AS VOID
			LOCAL testArray := {1,2,3} AS ARRAY
			ADel(testArray, 1)
			Assert.Equal( (DWORD)3 , ALen(testArray))
			Assert.Equal( NIL ,  testArray[3])

		RETURN

 		[Trait("Category", "Array")];
		[Fact];
		METHOD ArraySizeTest() AS VOID
			LOCAL values := <OBJECT>{1,2,3} AS OBJECT[]
			LOCAL testArray := ARRAY{values} AS ARRAY
			ASize(testArray, 4)
			Assert.Equal( NIL ,  testArray[4])
			ASize(testArray, 2)
			Assert.Equal((DWORD)2,ALen(testArray))
		RETURN

 		[Trait("Category", "Array")];
		[Fact];
		METHOD ArrayTailTest() AS VOID
			LOCAL values := <OBJECT>{1,2,3} AS OBJECT[]
			LOCAL testArray := ARRAY{values} AS ARRAY
			Assert.Equal( 3 , (INT) ATail(testArray))
		RETURN

 		[Trait("Category", "Array")];
		[Fact];
		METHOD AFillTest() AS VOID
			LOCAL testArray := {}  AS ARRAY
			ASize(testArray, 10)
			AFill(testArray, "",1,9)
			Assert.Equal( "" , testArray[1])
			Assert.Equal( "" , testArray[9])
			Assert.Equal( NIL , testArray[10])
		RETURN


 		[Trait("Category", "Array")];
		[Fact];
		METHOD ArrayDimTest() AS VOID
			LOCAL subArray := {5,4,1,2,3,4,5,6} AS ARRAY
			LOCAL mainArray := ARRAY{} AS ARRAY
			AAdd(mainArray,1)
			AAdd(mainArray,"2")
			AAdd(mainArray,TRUE)
			AAdd(mainArray,"test")
			AAdd(mainArray,subArray)
			VAR u := mainArray[5][2]
			Assert.Equal( 4, (INT) u)
			mainArray[5][2] := "anothertest"
			u := mainArray[5][2]
            Assert.Equal( "anothertest", (STRING) u)
            AAdd(mainArray, 42, 2)
            Assert.Equal((INT) mainArray[1], 1)
            Assert.Equal((INT) mainArray[2],  42)
            Assert.Equal((STRING) mainArray[3],  "2")
		RETURN

 		[Trait("Category", "Array")];
		[Fact];
		METHOD ArraySortTest() AS VOID
			LOCAL a := {1,3,2,5,4,6} AS ARRAY
			ASort(a)
			Assert.Equal( 1, (INT) a[1])
			Assert.Equal( 2, (INT) a[2])
			Assert.Equal( 3, (INT) a[3])
			Assert.Equal( 4, (INT) a[4])
			Assert.Equal( 5, (INT) a[5])
			Assert.Equal( 6, (INT) a[6])
			ASort(a, 1, ALen(a), {|x,y| x > y })
			Assert.Equal( 6,(INT) a[1])
			Assert.Equal( 5,(INT) a[2])
			Assert.Equal( 4,(INT) a[3])
			Assert.Equal( 3, (INT) a[4])
			Assert.Equal( 2, (INT) a[5])
			Assert.Equal( 1, (INT) a[6])
			a := {"Fred", "Kate", "ALVIN", "friend"}

			ASort(a,,, {|x, y| Upper(x) <= Upper(y)})        // {ALVIN, FRED, FRIEND, KATE}
			Assert.Equal( "ALVIN",(STRING) a[1])
			Assert.Equal( "Fred",(STRING) a[2])
			Assert.Equal( "friend",(STRING) a[3])
			Assert.Equal( "Kate" ,(STRING) a[4])

			a := {8,2,1,4,3,0}
			ASort(a , 2 , 4)
			Assert.Equal( 8, (INT) a[1])
			Assert.Equal( 1, (INT) a[2])
			Assert.Equal( 2, (INT) a[3])
			Assert.Equal( 3, (INT) a[4])
			Assert.Equal( 4, (INT) a[5])
			Assert.Equal( 0, (INT) a[6])
			//? a[1],a[2],a[3],a[4],a[5]

			a := {}
			ASort(a)
			ASort(a , 0)
			ASort(a , 10)
			ASort(a , 10 , 10)

			a := {8,2,1,4,3,0}
			ASort(a , 10)
			Assert.Equal( 8, (INT) a[1])
			Assert.Equal( 0, (INT) a[6])
			ASort(a , 10 , 10)
			Assert.Equal( 8, (INT) a[1])
			Assert.Equal( 0, (INT) a[6])

			ASort(a , 0)
			Assert.Equal( 0, (INT) a[1])
			Assert.Equal( 8, (INT) a[6])

			a := {8,2,1,4,3,0,8}
			ASort(a , 0 , 100)
			Assert.Equal( 0, (INT) a[1])
            Assert.Equal( 8, (INT) a[6])
            Assert.Equal( 8, (INT) a[7])

			a := {8,2,1,4,3,0}
			ASort(a , 0 , 100,IntegerSorter{})
			Assert.Equal( 0, (INT) a[1])
			Assert.Equal( 8, (INT) a[6])

			ASort(a , 0 , 100,{|a,b| b < a})
			Assert.Equal( 0, (INT) a[6])
			Assert.Equal( 8, (INT) a[1])

            a := {{ 1,1}, {2,3}, {1,2}, {2,4}}
            ASort(a, 0, 4, {|x,y| IIF (x[1] == y[1], x[2] <= y[2], x[1] < y[1])})

			Assert.Equal( 1, (INT) a[1,2])
			Assert.Equal( 2, (INT) a[2,2])
			Assert.Equal( 3, (INT) a[3,2])
			Assert.Equal( 4, (INT) a[4,2])

            a := {{ 1,1}, {2,3}, {1,2}, {2,4}}
            ASort(a, 0, 4, {|x,y| x[1] <= y[1]})

			Assert.Equal( 1, (INT) a[1,2])
			Assert.Equal( 2, (INT) a[2,2])
			Assert.Equal( 3, (INT) a[3,2])
			Assert.Equal( 4, (INT) a[4,2])



		[Trait("Category", "Array")];
		[Fact];
		METHOD AscanTest() AS VOID
			LOCAL a := {1,3,2,5,4,6} AS ARRAY
			Assert.Equal( 1, (INT) AScan(a, 1))
			Assert.Equal( 3, (INT) AScan(a, 2))
			Assert.Equal( 2, (INT) AScan(a, 3))
			Assert.Equal( 5, (INT) AScan(a, 4))
			Assert.Equal( 4, (INT) AScan(a, 5))
			Assert.Equal( 6, (INT) AScan(a, 6))
			ASort(a)
			Assert.Equal( 1, (INT) AScan(a, 1))
			Assert.Equal( 2, (INT) AScan(a, 2))
			Assert.Equal( 3, (INT) AScan(a, 3))
			Assert.Equal( 4, (INT) AScan(a, 4))
			Assert.Equal( 5, (INT) AScan(a, 5))
			Assert.Equal( 6, (INT) AScan(a, 6))
			a := {"Fred", "Kate", "ALVIN", "friend"}
			Assert.Equal( 3, (INT)  AScan(a, "ALVIN"))
			Assert.Equal( 1, (INT) AScan(a, "Fred"))
			Assert.Equal( 4, (INT) AScan(a, "friend"))
			Assert.Equal( 2, (INT) AScan(a, "Kate"))

			ASort(a,,, {|x, y| Upper(x) <= Upper(y)})        // {ALVIN, FRED, FRIEND, KATE}
			Assert.Equal( 1, (INT) AScan(a, "ALVIN"))
			Assert.Equal( 2, (INT) AScan(a, "Fred"))
			Assert.Equal( 3, (INT) AScan(a, {|e| e == "friend"}))
			Assert.Equal( 4, (INT) AScan(a, {|e| e == "Kate" }))
			Assert.Equal( 2, (INT) AScanBin(a, "Fred"))
			SetExact(FALSE)
			Assert.Equal( 2, (INT) AScanBin(a, "Fre"))
			Assert.Equal( 0, (INT) AScanBinExact(a, "Fre"))

			a := {1, 2, 3, 1}
			Assert.Equal( 1, (INT) AScan(a, 1) )
			Assert.Equal( 3, (INT) AScan(a, 3 , 2 , 2) )
			Assert.Equal( 0, (INT) AScan(a, 3 , 2 , 1) )
			Assert.Equal( 2, (INT) AScan(a, 2 , NIL , NIL) )
			Assert.Equal( 2, (INT) AScan(a, 2 , 1 , NIL) )
			Assert.Equal( 2, (INT) AScan(a, 2 , 2 , NIL) )
			Assert.Equal( 0, (INT) AScan(a, 2 , 3 , NIL) )
			Assert.Equal( 2, (INT) AScan(a, 2 , NIL , 2) )
			Assert.Equal( 0, (INT) AScan(a, 2 , NIL , 1) )
			Assert.Equal( 0, (INT) AScan(a, 2 , NIL , -1) )
			Assert.Equal( 0, (INT) AScan(a, 2 , NIL , -2) )
			Assert.Equal( 2, (INT) AScan(a, 2 , NIL , -3) )
			Assert.Equal( 2, (INT) AScan(a, 2 , 4 , -3) )
			Assert.Equal( 0, (INT) AScan(a, 2 , 4 , -2) )
			Assert.Equal( 0, (INT) AScan(a, 2 , 4 , -1) )
			Assert.Equal( 2, (INT) AScan(a, 2 , 3 , -2) )
			Assert.Equal( 0, (INT) AScan(a, 2 , 3 , -1) )
			Assert.Equal( 0, (INT) AScan(a, 2 , 1 , -1) )

			Assert.Equal( 4, (INT) AScan(a, 1 , 4 , -1) )
			Assert.Equal( 4, (INT) AScan(a, 1 , 4 , -2) )
			Assert.Equal( 4, (INT) AScan(a, 1 , 4 , -3) )
			Assert.Equal( 4, (INT) AScan(a, 1 , 4 , -4) )
			Assert.Equal( 4, (INT) AScan(a, 1 , NIL , -1) )
			Assert.Equal( 4, (INT) AScan(a, 1 , NIL , -4) )
			Assert.Equal( 0, (INT) AScan(a, 1 , 3 , -1) )
			Assert.Equal( 0, (INT) AScan(a, 1 , 3 , -2) )
			Assert.Equal( 1, (INT) AScan(a, 1 , 3 , -3) )
			Assert.Equal( 1, (INT) AScan(a, 1 , 3 , -4) )

			LOCAL aUninitialized AS ARRAY
			Assert.Equal( 0, (INT) AScan(aUninitialized, 123) )
			Assert.Equal( 0, (INT) AScanExact(aUninitialized, 123) )
			Assert.Equal( 0, (INT) AScan(aUninitialized, "asd" , 10 , 20) )
			Assert.True( AEval( aUninitialized , {||TRUE}) == NULL_ARRAY )
			Assert.True( AEvalOld( aUninitialized , {||TRUE}) == NULL_ARRAY )
			Assert.True( ASort( aUninitialized , , {||TRUE}) == NULL_ARRAY )

			aUninitialized := NULL_ARRAY
			Assert.Equal( 0, (INT) AScan(aUninitialized, 123) )
			Assert.Equal( 0, (INT) AScanExact(aUninitialized, "aaa") )


		[Trait("Category", "Array")];
		[Fact];
		METHOD AevalTest() AS VOID
			LOCAL aValues := {1,2,3} AS ARRAY
			LOCAL nCounter  AS LONG
			nCounter := 0
			AEval(aValues, {|x| nCounter++})
			Assert.Equal( 3, nCounter)
			nCounter := 0
			AEval(aValues, {|x| nCounter++}, 2)
			Assert.Equal( 2, nCounter)

			nCounter := 0
			AEval(aValues, {|x| nCounter++}, 2,1)
			Assert.Equal( 1, nCounter)
			nCounter := 0
			// AevalA assigns the return value to the array
			AEvalA(aValues, {|x| nCounter++, x*2})
			Assert.Equal( 3, nCounter)
			Assert.Equal( 2, (INT) aValues[1])
			Assert.Equal( 4, (INT) aValues[2])
			Assert.Equal( 6, (INT) aValues[3])
			// AevalOld passes an extra parameter
			nCounter := 0
			AEvalOld(aValues, {|x, n| nCounter+=n})
			Assert.Equal( 6, nCounter)
		[Trait("Category", "Array")];
		[Fact];
		METHOD ACopyTest() AS VOID
			LOCAL aValues := {1,2,3} AS ARRAY
			LOCAL aDest   := ArrayNew(3) AS ARRAY
			ACopy(aValues, aDest)
			Assert.Equal( 1, (INT) aDest[1])
			Assert.Equal( 2, (INT) aDest[2])
			Assert.Equal( 3, (INT) aDest[3])
			aDest   := ArrayNew(2)
			ACopy(aValues, aDest)
			Assert.Equal( 1, (INT) aDest[1])
			Assert.Equal( 2, (INT) aDest[2])


		[Trait("Category", "Array")];
		[Fact];
		METHOD ACopyTestsNew() AS VOID
			LOCAL aValues AS ARRAY
			LOCAL aDest   AS ARRAY

			aValues := {1,2}

			aDest   := {NIL,NIL,NIL}
			ACopy(aValues, aDest)
			Assert.True( aDest[1] == 1)
			Assert.True( aDest[2] == 2)
			Assert.True( aDest[3] == NIL)

			aDest   := {NIL,NIL,NIL}
			ACopy(aValues, aDest,,,)
			Assert.True( aDest[1] == 1)
			Assert.True( aDest[2] == 2)
			Assert.True( aDest[3] == NIL)

			aDest   := {NIL,NIL,NIL}
			ACopy(aValues, aDest,,,1)
			Assert.True( aDest[1] == 1)
			Assert.True( aDest[2] == 2)
			Assert.True( aDest[3] == NIL)

			aDest   := {NIL,NIL,NIL}
			ACopy(aValues, aDest,,,2)
			Assert.True( aDest[1] == NIL)
			Assert.True( aDest[2] == 1)
			Assert.True( aDest[3] == 2)

			aDest   := {NIL,NIL,NIL}
			ACopy(aValues, aDest,2)
			Assert.True( aDest[1] == 2)
			Assert.True( aDest[2] == NIL)
			Assert.True( aDest[3] == NIL)

			aDest   := {NIL,NIL,NIL}
			ACopy(aValues, aDest,-1)
			Assert.True( aDest[1] == 2)
			Assert.True( aDest[2] == NIL)
			Assert.True( aDest[3] == NIL)

			aDest   := {NIL,NIL,NIL}
			ACopy(aValues, aDest,-2)
			Assert.True( aDest[1] == 2)
			Assert.True( aDest[2] == NIL)
			Assert.True( aDest[3] == NIL)

			aDest   := {NIL,NIL,NIL}
			ACopy(aValues, aDest, ,1)
			Assert.True( aDest[1] == 1)
			Assert.True( aDest[2] == NIL)
			Assert.True( aDest[3] == NIL)

			aDest   := {NIL,NIL,NIL}
			ACopy(aValues, aDest, ,2)
			Assert.True( aDest[1] == 1)
			Assert.True( aDest[2] == 2)
			Assert.True( aDest[3] == NIL)

			aDest   := {NIL,NIL,NIL}
			ACopy(aValues, aDest, ,-1)
			Assert.True( aDest[1] == 1)
			Assert.True( aDest[2] == NIL)
			Assert.True( aDest[3] == NIL)


		[Trait("Category", "Array")];
		[Fact];
		METHOD AInsDelTests() AS VOID
			LOCAL arr := {1,2,3} AS ARRAY

			AIns(arr , 2)
			Assert.True( ALen(arr) == 3)
			Assert.True( arr[1] == 1)
			Assert.True( arr[2] == NIL)
			Assert.True( arr[3] == 2)

			ADel(arr , 2)
			Assert.True( ALen(arr) == 3)
			Assert.True( arr[1] == 1)
			Assert.True( arr[2] == 2)
			Assert.True( arr[3] == NIL)

		[Trait("Category", "Array")];
		[Fact];
		METHOD AFillTests() AS VOID
			LOCAL arr := {1,2,3,4} AS ARRAY

			//#warning AFill(arr , val , , count) is not supported due to AFill() being strongly typed
			AFill(arr , "a" , , 3)
			AFill(arr , "a" , 1 , 3)
			Assert.True( arr[1] == "a")
			Assert.True( arr[2] == "a")
			Assert.True( arr[3] == "a")
			Assert.True( arr[4] == 4)

			AFill(arr)
			Assert.True( arr[1] == NIL)
			Assert.True( arr[2] == NIL)
			Assert.True( arr[3] == NIL)
			Assert.True( arr[4] == NIL)

			AFill(arr , #abc , 3 , 10)
			Assert.True( arr[1] == NIL)
			Assert.True( arr[2] == NIL)
			Assert.True( arr[3] == #abc)
			Assert.True( arr[4] == #abc)

//			AFill(arr , 0 , , 1)
			AFill(arr , 0 , 1 , 1)
			Assert.True( arr[1] == 0)
			Assert.True( arr[2] == NIL)
			Assert.True( arr[3] == #abc)
			Assert.True( arr[4] == #abc)

 		[Trait("Category", "Array")];
		[Fact];
		METHOD ArraySignedUnsignedTest() AS VOID
			LOCAL a AS ARRAY
			a := ArrayNew(10L)
			a := ArrayNew(10U)
			LOCAL n1 AS INT
			LOCAL n2 AS DWORD
			FOR n1 := 1 TO 10
				a[n1] := n1
			NEXT
			FOR n2 := 1 TO 10
				a[n2] := n2
			NEXT
			Assert.Equal(1, (INT) a[1L])
			Assert.Equal(2, (INT) a[2U])

		RETURN

 		[Trait("Category", "ArrayNew")];
		[Fact];
		METHOD ArrayNewTest() AS VOID
			LOCAL a AS ARRAY
			a := ArrayNew(0)
			Assert.Equal(0, (INT) ALen(a))
			a := ArrayNew()
			Assert.Equal(0, (INT) ALen(a))
		RETURN

 		[Trait("Category", "ArrayNew")];
		[Fact];
		METHOD AEvalNullArray() AS VOID
			LOCAL a AS ARRAY
			a := NULL
			AEval(a, {||TRUE})
		RETURN

		[Fact, Trait("Category", "AClone")];
		METHOD AClone_Tests() AS VOID
			Assert.True(ALen(AClone({1}))==1)
			Assert.True(ALen(AClone({1,2}))==2)
			Assert.True(  AClone({1,2})[2] ==2  )
			Assert.True(  AClone({1,{2,3},4})[2,2] == 3  )
			Assert.True(  AClone({1,{},4})[3] == 4  )

			Assert.True(AClone(NULL_ARRAY)==NULL_ARRAY)
			LOCAL aNull := NULL_ARRAY AS ARRAY
			Assert.True(AClone(aNull)==NULL_ARRAY)
			Assert.True(ALen(AClone({}))==0)
			Assert.True(ALen(AClone({{}}))==1)


		[Fact, Trait("Category", "ACloneShallow")];
		METHOD ACloneShallow_Tests() AS VOID
			Assert.True(ALen(ACloneShallow({1}))==1)
			Assert.True(ALen(ACloneShallow({1,2}))==2)
			Assert.True(  ACloneShallow({1,2})[2] ==2  )
			Assert.True(  ACloneShallow({1,{2,3},4})[2,2] == 3  )
			Assert.True(  ACloneShallow({1,{},4})[3] == 4  )

			LOCAL aSub AS ARRAY
			aSub := {1,2}
			Assert.True(  ACloneShallow({1,aSub,3})[2] == aSub  )

			Assert.True(ACloneShallow(NULL_ARRAY)==NULL_ARRAY)
			LOCAL aNull AS ARRAY
			aNull := NULL_ARRAY
			Assert.True(ACloneShallow(aNull)==NULL_ARRAY)
			Assert.True(ALen(ACloneShallow({}))==0)
			Assert.True(ALen(ACloneShallow({{}}))==1)

		[Fact, Trait("Category", "AClone")];
		METHOD ACloneWith_NULL_ARRAY_as_Elements() AS VOID
			Assert.True(  ALen(  AClone({NULL_ARRAY,NULL_ARRAY}) ) == 2  )
			Assert.True(  AClone({NULL_ARRAY})[1] == NULL_ARRAY  )

			Assert.True(  ALen(  ACloneShallow({NULL_ARRAY,NULL_ARRAY}) ) == 2  )
			Assert.True(  ACloneShallow({NULL_ARRAY})[1] == NULL_ARRAY  )

        [Fact, Trait("Category", "Enumerator")];
        METHOD EnumeratorTest AS VOID
            LOCAL a AS ARRAY
            a := ARRAY{ SELF:Enumerator1()}
            Assert.True(ALen(a) == 5)
            Assert.True(a[1] == 1)
            Assert.True(a[2] == 2)
            Assert.True(a[3] == 3)
            Assert.True(a[4] == 4)
            Assert.True(a[5] == 5)
            a := ARRAY{ SELF:Enumerator2()}
            Assert.True(ALen(a) == 5)
            Assert.True(a[1] == 1)
            Assert.True(a[2] == 2)
            Assert.True(a[3] == 3)
            Assert.True(a[4] == 4)
            Assert.True(a[5] == 5)

            a := ARRAY{ SELF:Enumerator3()}
            Assert.True(ALen(a) == 3)
            Assert.True(a[1] IS MyTestClass VAR tc1 .and. tc1:Number == 1)
            Assert.True(a[2] IS MyTestClass VAR tc2 .and. tc2:Number == 2)
            Assert.True(a[3] IS MyTestClass VAR tc3 .and. tc3:Number == 3)

        METHOD Enumerator1() AS IEnumerable<OBJECT>
            VAR oObjects := <OBJECT>{1,2,3,4,5}
            FOREACH VAR o IN oObjects
                YIELD RETURN o
            NEXT
            YIELD BREAK

        METHOD Enumerator2() AS IEnumerable<USUAL>
            VAR oObjects := <USUAL>{1,2,3,4,5}
            FOREACH VAR o IN oObjects
                YIELD RETURN o
            NEXT
            YIELD BREAK
        METHOD Enumerator3() AS IEnumerable<MyTestClass>
            VAR oObjects := <MyTestClass>{MyTestClass{1},MyTestClass{2},MyTestClass{3}}
            FOREACH VAR o IN oObjects
                YIELD RETURN o
            NEXT
            YIELD BREAK
	END CLASS

    [Collection("Runtime dialect")];
    CLASS ArrayDialectTests INHERIT DialectTestBase

        [Fact, Trait("Category", "Hacks")];
        METHOD ArrayVOSpecialHandling() AS VOID
            LOCAL aValues := {1,2,4} AS ARRAY
            RuntimeState.Dialect := XSharpDialect.VO
            VAR oldCheck := EnableArrayIndexCheck(FALSE)
            TRY
                Assert.True( aValues[1,1] == NIL )
            FINALLY
                EnableArrayIndexCheck(oldCheck)
            END TRY

        [Fact, Trait("Category", "Hacks")];
        METHOD ArrayXPPSpecialHandling() AS VOID
            LOCAL aValues := {1,2,4} AS ARRAY
            RuntimeState.Dialect := XSharpDialect.XPP
            Assert.True(  aValues[1,1] == TRUE)
            Assert.True(  aValues[2,2] == TRUE)
            Assert.True(  aValues[3,3] == TRUE)
            aValues := {"a","bb","ccc"}
            Assert.True(  aValues[1,1] == "a")
            Assert.True(  aValues[2,2] == "b")
            Assert.True(  aValues[3,3] == "c")
    END CLASS

    CLASS IntegerSorter
        METHOD Eval(a,b)
            RETURN a <= b

    END CLASS
    CLASS MyTestClass
        PUBLIC Number AS INT
        CONSTRUCTOR (nNumber AS INT)
            SELF:Number := nNumber
    END CLASS
END NAMESPACE // XSharp.Runtime.Tests
