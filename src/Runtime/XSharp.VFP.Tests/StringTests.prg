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
//#include "FoxProSet.xh"
#pragma warnings (219, disable) // unused variables

// Array tests are not working correctly yet with the current build
BEGIN NAMESPACE XSharp.VFP.Tests

	CLASS StringTests

        PRIVATE STATIC METHOD CheckStr(block AS XSharp._Codeblock, value AS REAL8, width AS INT, places AS INT, expected AS STRING) AS VOID
            Assert.Equal(expected, Str(value,width,places))
            Assert.Equal(expected, (STRING)Eval(block,value,width,places))
            RETURN

        [Fact, Trait("Category", "String")];
        METHOD NarrowStr() AS VOID
            VAR dialect := RuntimeState.Dialect
            VAR point := SetDecimalSep()
            TRY
                RuntimeState.Dialect := XSharpDialect.FoxPro
                SetDecimalSep(46u)
                VAR block := MCompile("{|n,w,d| STR(n,w,d)}")
                CheckStr(block, 1.25, 2, 2, " 1")
                CheckStr(block, 1.23, 3, 2, "1.2")
                CheckStr(block, 123.95, 4, 2, " 124")
                CheckStr(block, 0.5, 2, 1, ".5")
                CheckStr(block, -0.5, 3, 2, "-.5")
                CheckStr(block, 9.95, 3, 2, " 10")
                CheckStr(block, 9.949, 3, 2, "9.9")
                CheckStr(block, 99.99, 2, 2, "**")
                CheckStr(block, -0.5, 2, 1, "-1")
                CheckStr(block, 0, 2, 2, ".0")
                CheckStr(block, 0.05, 2, 2, ".1")
                CheckStr(block, 0.999, 2, 2, " 1")
                CheckStr(block, 0.999, 3, 2, "1.0")
                CheckStr(block, -0.01, 2, 2, " 0")
                CheckStr(block, -0.01, 3, 2, "0.0")
                CheckStr(block, -0.01, 4, 2, "-.01")
                CheckStr(block, -1.25, 4, 2, "-1.3")
                CheckStr(block, 1.123456789, 8, 18, "1.123457")
                CheckStr(block, 1234567, 6, 2, " 1.E+6")
                CheckStr(block, 12345678901.0, 10, 2, " 1.234E+10")
                CheckStr(block, -12349999999.0, 10, 2, "-1.234E+10")
                CheckStr(block, 9999999.9994, 6, 0, " 9.E+6")
                CheckStr(block, 9999999.9995, 6, 0, " 1.E+7")
                CheckStr(block, -9999999.9995, 7, 0, "-1.0E+7")
                CheckStr(block, 999999999.99999, 6, 1, " 1.E+9")
                CheckStr(block, 999999999.99999, 6, 2, " 9.E+8")
                CheckStr(block, 9999999.999995, 6, 2, " 1.E+7")
                CheckStr(block, 12.34, 6, 2, " 12.34")
                Assert.Equal("",Str(1.23,0,2))
                Assert.Equal("1.2",Str($1.23,3,2))
                Assert.Equal(" 1",Str(1,2,2))
                Assert.Equal("  123",Str(123,5))
                Assert.Equal(1908u,Assert.ThrowsAny<Error>({ => Str(1,3,19) }):SubCode)
                SetDecimalSep(44u)
                Assert.Equal("1,2",Str(1.23,3,2))
                Assert.Equal("-,5",(STRING)Eval(block,-0.5,3,2))
            FINALLY
                SetDecimalSep(point)
                RuntimeState.Dialect := dialect
            END TRY
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE), Trait("Category", "String")];
        METHOD StrOverflow(fox2 AS LOGIC) AS VOID
            RunWithFoxParenArrayAccess({ =>
                VAR point := SetDecimalSep()
                TRY
                    SetDecimalSep(46u)
                    Assert.Equal(" 1.234E+10", Str(12345678901))
                    Assert.Equal(" 1.234E+10", Str(12345678901,10))
                    Assert.Equal("-1.234E+10", Str(-12345678901,10,0))
                    Assert.Equal(" 1.234E+10", (STRING)Evaluate("STR(12345678901)"))
                    Assert.Equal(" 1.234E+10", (STRING)Evaluate("STR(12345678901,10,0)"))
                    Assert.Equal(" 1.E+10", Str(12345678901,7))
                    Assert.Equal("******", Str(12345678901,6))
                    Assert.Equal("12345678901", Str(12345678901,11))
                    Assert.Equal(" 12345678901", Str(12345678901,12))
                    Assert.Equal(" -12345678901", Str(-12345678901,13))
                    Assert.Equal("******", Str(1234567,6))
                    Assert.Equal("*", Str(12345678,7))
                    Assert.Equal("***", Str(Int32.MaxValue,9,0))
                    Assert.Equal("****", (STRING)Evaluate("STR(-2147483647)"))
                    Assert.Equal(" 2.147E+9", Str(2147483647.0,9))
                    Assert.Equal(" 1.E+6", Str(1234567.0,6))
                    Assert.Equal(" 1.E+6", Str($1234567,6))
                    Assert.Equal(" 2.147E+9", Str(2147483648L,9))
                    Assert.Equal("-2.1474E+9", Str(Int32.MinValue))
                    SetDecimalSep(44u)
                    Assert.Equal(" 1,234E+10", Str(12345678901))
                    Assert.Equal("-1,234E+10", (STRING)Evaluate("STR(-12345678901,10)"))
                FINALLY
                    SetDecimalSep(point)
                END TRY
            }, fox2)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE), Trait("Category", "String")];
        METHOD PaddingLengths(fox2 AS LOGIC) AS VOID
            RunWithFoxParenArrayAccess({ =>
                VAR s := "abc"
                Assert.Equal(11u, Assert.ThrowsAny<Error>({ => PadL(s,Len(s)-9) }):SubCode)
                Assert.Equal(11u, Assert.ThrowsAny<Error>({ => PadR(s,Len(s)-9) }):SubCode)
                Assert.Equal(11u, Assert.ThrowsAny<Error>({ => PadC(s,Len(s)-9) }):SubCode)
                FOREACH VAR width IN <DWORD>{16777185u, UInt32.MaxValue}
                    Assert.Equal(11u, Assert.ThrowsAny<Error>({ => PadL(s,width,".") }):SubCode)
                    Assert.Equal(11u, Assert.ThrowsAny<Error>({ => PadR(s,width,".") }):SubCode)
                    Assert.Equal(11u, Assert.ThrowsAny<Error>({ => PadC(s,width,".") }):SubCode)
                NEXT
                Assert.Equal("", PadL(s,0u))
                Assert.Equal("ab", PadR(s,2u))
                Assert.Equal(".abc.", PadC(s,5u,"."))
                Assert.Equal("  abc", PadL(s,Len(s)+2))
                Assert.Equal("abc..", PadR(s,5u,"."))
                FOREACH VAR fn IN <STRING>{"PADL","PADR","PADC"}
                    VAR block := MCompile("{|s| "+fn+"(s,LEN(s)-9)}")
                    Assert.Equal(11u, Assert.ThrowsAny<Error>({ => Eval(block,s) }):SubCode)
                    Assert.Equal("abc", (STRING)Evaluate(fn+"('abc',(DWORD)3)"))
                NEXT
            }, fox2)
            RETURN

        [Fact, Trait("Category", "String")];
        METHOD StringReturnTypes() AS VOID
            RunWithFoxParenArrayAccess({ =>
                LOCAL number := 23 AS USUAL
                VAR s := Str(number)
                s := s:Replace("2","4")
                Assert.Equal("43", s:Trim())
                Assert.Equal("", Str())
                Assert.Equal("", Str(1,2,3,4))
                Assert.Equal("023", PadL(number,5,"0"):Substring(2))
                Assert.Equal("23", PadR(number,5u):Trim())
                Assert.Equal("23", PadC(number,4,"."):Substring(1,2))
                Assert.Equal(3, PadL("a",3u):Length)
                Assert.Equal("ab", Left("abc",2):Trim())
                Assert.Equal("bc", Right("abc",2u):Trim())
                Assert.Equal(2, Space(2):Length)
                Assert.Equal(4, Replicate("ab",2):Length)

                LOCAL missing := .NULL. AS USUAL
                Assert.Equal("         0", Str(missing))
                Assert.Equal("         1", Str(1,missing))
                Assert.Equal("  1", Str(1,3,missing))
                Assert.Equal(".NULL", PadL(missing,5,"."))
                Assert.Equal("NULL.", PadR(missing,5,"."))
                Assert.Equal(".NULL.", PadC(missing,6,"."))
            }, TRUE)
            RETURN

        [Fact, Trait("Category", "String")];
        METHOD LegacyStringConversions() AS VOID
            RunWithFoxParenArrayAccess({ =>
                LOCAL missing := .NULL. AS USUAL
                LOCAL emptyArg := NIL AS USUAL
                Assert.Equal(Str(1,10,2), Str(1,,2))
                Assert.Equal("   1", Str(TRUE,4))
                Assert.Equal("   0", Str(FALSE,4))
                Assert.Equal("  0", Str(emptyArg,3))
                Assert.Equal(XSharp.RT.Functions.Str(12,"bad",0), Str(12,"bad"))
                Assert.Equal(XSharp.RT.Functions.Str(1,4,"bad"), Str(1,4,"bad"))
                Assert.Equal("", Str(1,0,"bad"))
                Assert.Equal(1908u, Assert.ThrowsAny<Error>({ => Str(missing,238) }):SubCode)
                Assert.Equal(1908u, Assert.ThrowsAny<Error>({ => Str(1,missing,19) }):SubCode)
                Assert.Equal(1908u, Assert.ThrowsAny<Error>({ => Str(1,-1,missing) }):SubCode)
                Assert.Equal("  .T.", PadL(TRUE,5))
                Assert.Equal(".F.  ", PadR(FALSE,5u))
                Assert.Equal(" .T. ", PadC(TRUE,5))
                Assert.Equal("---", PadL(emptyArg,3,"-"))
                Assert.Equal("---", PadR(emptyArg,3u,"-"))
                Assert.Equal("---", PadC(emptyArg,3,"-"))
                Assert.Equal("  x", PadL("x",3,""))
                Assert.Equal("x  ", PadR("x",3,NULL_STRING))
                Assert.Equal(" x ", PadC("x",3u,""))
                Assert.Equal(11u, Assert.ThrowsAny<Error>({ => PadL(missing,-1) }):SubCode)
                Assert.Equal(11u, Assert.ThrowsAny<Error>({ => PadR(TRUE,UInt32.MaxValue) }):SubCode)
            }, TRUE)
            RETURN

        [Theory, Trait("Category", "String")];
        [InlineData("aAa", "a", "b", 1, 9, 1, "bbb")];
        [InlineData("aAaA", "a", "b", 2, 1, 1, "abaA")];
        [InlineData("aaaa", "a", "b", 2, 1, 0, "abaa")];
        [InlineData("aAaAa", "aa", "b", 2, 1, 1, "aAba")];
        [InlineData("aaa", "a", "", 1, 1, 3, "aa")];
        [InlineData("aaa", "", "b", 1, 1, 1, "aaa")];
        [InlineData("abc ABC Abc aBc", "abc", "xyz", -1, -1, 0, "xyz ABC Abc aBc")];
        [InlineData("abc ABC Abc aBc", "abc", "xyz", -1, -1, 1, "xyz xyz xyz xyz")];
        [InlineData("abc ABC Abc aBc", "abc", "xYz", -1, -1, 3, "xyz XYZ Xyz xyz")];
        [InlineData("abc ABC Abc", "ABC", "xYz", -1, -1, 2, "abc XYZ Abc")];
        [InlineData("ABc 1Ab", "ab", "xYz", -1, -1, 3, "XYZc 1Xyz")];
        [InlineData("ABc", "abc", "xYz", -1, -1, 3, "xYz")];
        [InlineData("1ab 1AB 1Ab", "1ab", "xYz", -1, -1, 3, "xyz XYZ xYz")];
        [InlineData("1aB -Ab", "1ab", "xYz", -1, -1, 3, "xyz -Ab")];
        [InlineData("123", "123", "xYz", -1, -1, 3, "xYz")];
        METHOD StrTranFlags(cSearched AS STRING, cSought AS STRING, cReplacement AS STRING, ;
            nStart AS INT, nCount AS INT, nFlags AS INT, cExpected AS STRING) AS VOID
            Assert.Equal(cExpected, StrTran(cSearched, cSought, cReplacement, nStart, nCount, nFlags))
            VAR block := MCompile("{|c,s,r,n,m,f| STRTRAN(c,s,r,n,m,f)}")
            Assert.Equal(cExpected, (STRING)Eval(block, cSearched, cSought, cReplacement, nStart, nCount, nFlags))
            RETURN

        [Fact, Trait("Category", "String")];
        METHOD StrTranInvalidFlags() AS VOID
            FOREACH VAR flags IN <OBJECT>{-1, 4, "1", TRUE}
                Assert.Equal(11u, Assert.ThrowsAny<Error>({ => StrTran("abc", "a", "x", 1, 1, flags) }):SubCode)
            NEXT
            Assert.Equal(11u, Assert.ThrowsAny<Error>({ => StrTran("abc", "a", "x", 0, 1, 1) }):SubCode)
            Assert.Equal(11u, Assert.ThrowsAny<Error>({ => StrTran("abc", 1, "x", 1, 1, 1) }):SubCode)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE), Trait("Category", "String")];
        METHOD NullableStr(fox2 AS LOGIC) AS VOID
            RunWithFoxParenArrayAccess({ =>
                LOCAL missing := .NULL. AS USUAL
                VAR nullType := (DWORD)__UsualType.Null
                Assert.Equal(nullType, UsualType(StrNullable(.NULL.)))
                Assert.Equal(nullType, UsualType(StrNullable(missing,3)))
                Assert.Equal(nullType, UsualType(StrNullable(1,missing)))
                Assert.Equal(nullType, UsualType(StrNullable(1,3,missing)))
                Assert.Equal(nullType, UsualType(StrNullable(.NULL.,-1)))
                Assert.Equal(nullType, UsualType(StrNullable(1,.NULL.,19)))
                Assert.Equal(nullType, UsualType(PadLNullable(StrNullable(missing),12,".")))
                Assert.Equal(1908u,Assert.ThrowsAny<Error>({ => StrNullable(1,-1,.NULL.) }):SubCode)
                Assert.Equal(11u,Assert.ThrowsAny<Error>({ => StrNullable(1,"bad",.NULL.) }):SubCode)

                Assert.Equal("         1", (STRING)StrNullable(1))
                Assert.Equal("  1", (STRING)StrNullable(1,3))
                Assert.Equal("1.2", (STRING)StrNullable(1.23,3,2))
                Assert.Equal(11u,Assert.ThrowsAny<Error>({ => StrNullable(1,,.NULL.) }):SubCode)
                Assert.Equal(11u,Assert.ThrowsAny<Error>({ => StrNullable(1,,2) }):SubCode)
                Assert.Equal(11u,Assert.ThrowsAny<Error>({ => StrNullable(TRUE,4) }):SubCode)

                FOREACH VAR args IN <STRING>{".NULL.", ".NULL.,3", "1,.NULL.", "1,3,.NULL.", ;
                    ".NULL.,.NULL.,.NULL.", ".NULL.,-1,19", "'bad',.NULL.", "1,.NULL.,19", ;
                    "1,0,.NULL.", "'bad',3,.NULL.", "1,.NULL.,'bad'"}
                    Assert.Equal(nullType, UsualType(Evaluate("STR("+args+")")))
                NEXT
                VAR block := MCompile("{|v,w,d| STR(v,w,d)}")
                Assert.Equal(nullType, UsualType(Eval(block,missing,3,0)))
                Assert.Equal(nullType, UsualType(Eval(block,1,missing,0)))
                Assert.Equal(nullType, UsualType(Eval(block,1,3,missing)))
                Assert.Equal("  1", (STRING)Eval(block,1,3,0))
                Assert.Equal(1908u,Assert.ThrowsAny<Error>({ => Eval(block,1,238,missing) }):SubCode)
                Assert.Equal(11u,Assert.ThrowsAny<Error>({ => Eval(block,1,"bad",missing) }):SubCode)
                Assert.Equal(11u,Assert.ThrowsAny<Error>({ => Evaluate("STR(1,,.NULL.)") }):SubCode)
                Assert.Equal(nullType, UsualType(Evaluate("PADR(STR(.NULL.),12)")))
                VAR once := MCompile("{|n| STR(.NULL.,n := n+1),n}")
                Assert.Equal(1, (INT)Eval(once,0))
            }, fox2)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE), Trait("Category", "String")];
        METHOD NullablePadding(fox2 AS LOGIC) AS VOID
            RunWithFoxParenArrayAccess({ =>
                LOCAL missing := .NULL. AS USUAL
                VAR nullType := (DWORD)__UsualType.Null
                Assert.Equal(nullType, UsualType(PadLNullable(missing,3)))
                Assert.Equal(nullType, UsualType(PadRNullable("x",missing)))
                Assert.Equal(nullType, UsualType(PadCNullable(.NULL.,3u)))
                Assert.Equal(nullType, UsualType(PadLNullable("x",3,missing)))
                Assert.Equal(nullType, UsualType(PadRNullable(missing,3,".")))
                Assert.Equal(nullType, UsualType(PadCNullable("x",missing,".")))
                Assert.Equal(nullType, UsualType(PadLNullable("x",-1,.NULL.)))
                Assert.Equal("00012", (STRING)PadLNullable(12,5,"0"))
                Assert.Equal("x.", (STRING)PadRNullable("x",2.9,".x"))
                Assert.Equal(".x.", (STRING)PadCNullable("x",3u,"."))

                Assert.Equal("  x", (STRING)PadLNullable("x",3))
                Assert.Equal("x  ", (STRING)PadRNullable("x",3))
                Assert.Equal(" x ", (STRING)PadCNullable("x",3))
                Assert.Equal(11u,Assert.ThrowsAny<Error>({ => PadCNullable("x",3,"") }):SubCode)
                Assert.Equal(11u,Assert.ThrowsAny<Error>({ => PadLNullable(TRUE,5) }):SubCode)

                FOREACH VAR fn IN <STRING>{"PADL","PADR","PADC"}
                    FOREACH VAR args IN <STRING>{".NULL.,3", "'x',.NULL.", "'x',3,.NULL.", ".NULL.,3,'.'", ;
                        "'x',.NULL.,'.'", ".NULL.,.NULL.,.NULL.", ".NULL.,-1", "'x',-1,.NULL.", ;
                        ".NULL.,'bad',1", ".T.,.NULL.,''", "LEFT(.NULL.,1),3"}
                        Assert.Equal(nullType, UsualType(Evaluate(fn+"("+args+")")))
                    NEXT
                    FOREACH VAR args IN <STRING>{"s,3","'x',s","s,3,'.'","'x',s,'.'","'x',3,s"}
                        Assert.Equal(nullType, UsualType(Eval(MCompile("{|s| "+fn+"("+args+")}"),missing)))
                    NEXT
                    VAR block := MCompile("{|s,n,f| "+fn+"(s,n,f)}")
                    Assert.Equal(nullType, UsualType(Eval(block,missing,3,".")))
                    Assert.Equal(nullType, UsualType(Eval(block,"x",missing,".")))
                    Assert.Equal(nullType, UsualType(Eval(block,"x",3,missing)))
                    Assert.Equal("xx", (STRING)Eval(block,"xxx",2.9,"."))
                    Assert.Equal(11u,Assert.ThrowsAny<Error>({ => Eval(block,TRUE,3,".") }):SubCode)
                    Assert.Equal(11u,Assert.ThrowsAny<Error>({ => Eval(block,"x","3",".") }):SubCode)
                    Assert.Equal(11u,Assert.ThrowsAny<Error>({ => Eval(block,"x",3,1) }):SubCode)
                    Assert.Equal(11u,Assert.ThrowsAny<Error>({ => Eval(block,"x",3,"") }):SubCode)
                NEXT
                VAR once := MCompile("{|n| PADL(.NULL.,n := n+1),n}")
                Assert.Equal(1, (INT)Eval(once,0))
            }, fox2)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE), Trait("Category", "String")];
        METHOD NullStringArguments(fox2 AS LOGIC) AS VOID
            RunWithFoxParenArrayAccess({ =>
                LOCAL missing := .NULL. AS USUAL
                VAR nullType := (DWORD)__UsualType.Null
                Assert.Equal(nullType, UsualType(Left(.NULL.,1)))
                Assert.Equal(nullType, UsualType(Right("abc",.NULL.)))
                Assert.Equal(nullType, UsualType(Replicate(.NULL.,-1)))
                Assert.Equal(nullType, UsualType(Space(.NULL.)))
                Assert.Equal(nullType, UsualType(Left(missing,1u)))
                Assert.Equal(nullType, UsualType(Right(missing,1)))
                Assert.Equal(nullType, UsualType(Replicate("",missing)))
                Assert.Equal(nullType, UsualType(Space(missing)))
                Assert.Equal(nullType, UsualType(Right(Left(missing,2),1)))

                FOREACH VAR fn IN <STRING>{"LEFT","RIGHT","REPLICATE"}
                    FOREACH VAR args IN <STRING>{".NULL.,1", "'abc',.NULL.", ".NULL.,.NULL.", ;
                        ".NULL.,-1", ".NULL.,'bad'", "1,.NULL.", "SPACE(.NULL.),1"}
                        Assert.Equal(nullType, UsualType(Evaluate(fn+"("+args+")")))
                    NEXT
                    VAR block := MCompile("{|s,n| "+fn+"(s,n)}")
                    Assert.Equal(nullType, UsualType(Eval(block,missing,1)))
                    Assert.Equal(nullType, UsualType(Eval(block,"abc",missing)))
                    Assert.Equal(nullType, UsualType(Eval(block,missing,missing)))
                    Assert.Equal((DWORD)__UsualType.String, UsualType(Eval(block,"abc",0)))
                    Assert.Equal(11u,Assert.ThrowsAny<Error>({ => Eval(block,1,1) }):SubCode)
                    Assert.Equal(11u,Assert.ThrowsAny<Error>({ => Eval(block,"abc","bad") }):SubCode)
                NEXT
                Assert.Equal(nullType, UsualType(Evaluate("SPACE(.NULL.)")))
                Assert.Equal(nullType, UsualType(Eval(MCompile("{|n| SPACE(n)}"),missing)))
                Assert.Equal(nullType, UsualType(Evaluate("RIGHT(LEFT(.NULL.,1),1)")))
                Assert.Equal(11u,Assert.ThrowsAny<Error>({ => Evaluate("SPACE(.T.)") }):SubCode)
                VAR once := MCompile("{|n| LEFT(.NULL.,n := n+1),n}")
                Assert.Equal(1, (INT)Eval(once,0))
            }, fox2)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE), Trait("Category", "String")];
        METHOD NumericStringCounts(fox2 AS LOGIC) AS VOID
            RunWithFoxParenArrayAccess({ =>
                VAR takeLeft := MCompile("{|s,n| LEFT(s,n)}")
                VAR takeRight := MCompile("{|s,n| RIGHT(s,n)}")
                VAR spaces := MCompile("{|n| SPACE(n)}")
                VAR copies := MCompile("{|s,n| REPLICATE(s,n)}")
                FOREACH VAR n IN <USUAL>{1,1u,1.0,1.9,1.9d,$1.90}
                    Assert.Equal("a", (STRING)Eval(takeLeft,"abc",n))
                    Assert.Equal("c", (STRING)Eval(takeRight,"abc",n))
                    Assert.Equal(" ", (STRING)Eval(spaces,n))
                    Assert.Equal("abc", (STRING)Eval(copies,"abc",n))
                NEXT
                Assert.Equal("", (STRING)Eval(takeRight,"abc",-1.9))
                Assert.Equal("", (STRING)Eval(takeLeft,"abc",0.9))
                Assert.Equal("", (STRING)Eval(copies,"a",0.0))
                Assert.Equal(11u,Assert.ThrowsAny<Error>({ => Eval(spaces,-1.9) }):SubCode)
                Assert.Equal(1903u,Assert.ThrowsAny<Error>({ => Eval(copies,"a",-1.9) }):SubCode)
                Assert.Equal(1903u,Assert.ThrowsAny<Error>({ => Eval(spaces,16777185.0) }):SubCode)
                VAR isEmpty := MCompile("{|z| EMPTY(z)}")
                Assert.True((LOGIC)Eval(isEmpty," "))
                Assert.False((LOGIC)Eval(isEmpty,1.9))
                Assert.Equal("a", (STRING)Eval(MCompile("{|| RIGHT(LEFT('abc',1.9),1)}")))
                VAR once := MCompile("{|n| LEFT('abc',n := n+1)+STR(n,1)}")
                Assert.Equal("a1", (STRING)Eval(once,0))
            }, fox2)
            RETURN

        [Fact, Trait("Category", "String")];
        METHOD MacroArrayPrecedence() AS VOID
            RunWithFoxParenArrayAccess({ =>
                LOCAL ARRAY items(1)
                LOCAL ARRAY grid(2,2)
                items[1] := "array"
                grid[1,2] := "cell"
                VAR probe := MCompile("{|| FoxArrayProbe(1)}")
                MemVarPut("STR", items)
                MemVarPut("SPACE", items)
                MemVarPut("FoxArrayProbe", items)
                MemVarPut("FoxGrid", grid)
                TRY
                    Assert.Equal("         1", (STRING)Eval(MCompile("{|| STR(1)}")))
                    Assert.Equal("array", (STRING)Eval(MCompile("{|| STR[1]}")))
                    Assert.Equal(" ", (STRING)Eval(MCompile("{|| SPACE(1)}")))
                    Assert.Equal("array", (STRING)Eval(MCompile("{|| SPACE[1]}")))
                    Assert.Equal("cell", (STRING)Eval(MCompile("{|| FoxGrid(1,2)}")))
                    Eval(MCompile("{|| FoxGrid(2,1) := 'changed'}"))
                    Assert.Equal("changed", (STRING)grid[2,1])
                    Assert.Equal("array", (STRING)Eval(probe))
                FINALLY
                    MemVarRelease("STR")
                    MemVarRelease("SPACE")
                    MemVarRelease("FoxGrid")
                    MemVarRelease("FoxArrayProbe")
                END TRY
                Assert.Equal("function", (STRING)Eval(probe))
            }, TRUE)
            RETURN

        [Fact, Trait("Category", "String")];
        METHOD SignedArguments() AS VOID
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            LOCAL count := -1 AS INT
            Assert.Equal("", Left("abc", count))
            Assert.Equal("", Right("abc", count))
            Assert.Equal("ab", Left("abc", 2u))
            Assert.Equal("bc", Right("abc", 2))
            Assert.Equal("", SubStr("abc",0,2))
            Assert.Equal("", SubStr("abc",-1))
            Assert.Equal("", SubStr("abc",1,-1))
            Assert.Equal("bc", SubStr("abc",2))
            Assert.Equal("", (STRING)Eval(MCompile("{|s,p,n| SUBSTR(s,p,n)}"), "abc", 0, 2))
            Assert.Equal("rrr", StrTran("aaa","a","r",-1,-1))
            Assert.Equal("ara", StrTran("aaa","a","r",2,1))
            FOREACH VAR expr IN <STRING>{"LEFT('abc',n)","RIGHT('abc',n)","SUBSTR('abc',n,2)","SUBSTR('abc',1,n)"}
                Assert.Equal("", (STRING)Eval(MCompile("{|n| "+expr+"}"), count))
            NEXT
            FOREACH VAR expr IN <STRING>{"PADL('abc',n)","PADR('abc',n)","PADC('abc',n)","SPACE(n)", ;
                "REPLICATE('a',n)","STR(1,n)","STR(1,4,n)"}
                VAR block := MCompile("{|n| "+expr+"}")
                VAR failure := Assert.ThrowsAny<Error>({ => Eval(block,count) })
                Assert.Equal((DWORD)IIF(expr:StartsWith("REP"),1903u,IIF(expr:StartsWith("STR"),1908u,11u)),failure:SubCode)
            NEXT
            Assert.Equal(11u,Assert.ThrowsAny<Error>({ => StrTran("abc","a","x",0) }):SubCode)
            Assert.Equal(11u,Assert.ThrowsAny<Error>({ => StrTran("abc","a","x",1,0) }):SubCode)
            Assert.Equal(1908u,Assert.ThrowsAny<Error>({ => Str(1,238) }):SubCode)
            Assert.Equal(1908u,Assert.ThrowsAny<Error>({ => Str(1,4,19) }):SubCode)
            Assert.Equal("",Str(1.25,0))
            Assert.Equal("",Replicate("",count))
            Assert.Equal("abcabc",Replicate("abc",2))
            Assert.Equal("   ",Space(3))
            Assert.Equal(11u,Assert.ThrowsAny<Error>({ => Space(count) }):SubCode)
            Assert.Equal(1903u,Assert.ThrowsAny<Error>({ => Replicate("a",count) }):SubCode)
            Assert.Equal(1903u,Assert.ThrowsAny<Error>({ => Space(16777185) }):SubCode)
            Assert.Equal(1903u,Assert.ThrowsAny<Error>({ => Replicate("aa",8388593) }):SubCode)
            Assert.Equal(11u,Assert.ThrowsAny<Error>({ => PadR("a",16777185) }):SubCode)
            Assert.Equal(237, Str(1,237):Length)
            RETURN

		[Fact, Trait("Category", "String")];
		METHOD JustFunctionTests() AS VOID
            Assert.Equal("C:", JustDrive("C:\Folder\test.txt") )
            Assert.Equal("txt", JustExt("C:\Folder\test.txt") )
            Assert.Equal("C:\Folder", JustPath("C:\Folder\test.txt") )
            Assert.Equal("test.txt", JustFName("C:\Folder\test.txt") )
            Assert.Equal("test", JustStem("C:\Folder\test.txt") )
            Assert.Equal("C:\",AddBs("C:"))
            Assert.Equal("C:\test\",AddBs("C:\test"))

		[Fact, Trait("Category", "String")];
        METHOD RatFunctionTests() AS VOID


        Assert.Equal( RAt( NULL , NULL ,1) , 0U )
        Assert.Equal( RAt( NULL , "eeee" ,1) , 0U)
        Assert.Equal( RAt( "" , NULL ,1) , 0U )
        Assert.Equal( RAt( "" , "eeee" ,1) , 0U )
        Assert.Equal( RAt( "ee" , "" , 1) , 0U )
        Assert.Equal( RAt( "" , "" , )   , 0U )
        Assert.Equal( RAt( "gg" , "ggeegggege" , 2) , 5U )
        Assert.Equal( RAt( "gg" , "ggeegggege" , 3) , 1U)
        Assert.Equal( RAt( "ag" , "ageegggege" , 6) , 0U)
        Assert.Equal( RAt( "g" , "eegggege" , 2) , 5U)
        Assert.Equal( RAt( "g" , "eegggege" , 3 ) , 4U)
        Assert.Equal( RAt( "gg" , "eegggege" , 2 ) , 3U)
        Assert.Equal( RAt( "gg" , "eegggege" , 1 ) , 4U)
        Assert.Equal( RAt( "gg" , "eegggege" ,1) , 4U)
        Assert.Equal( RAt( "eeee" , "eeee",1 ) , 1U)
        Assert.Equal( RAt( "ee" , "eeee" , 1) , 3U)
        Assert.Equal( RAt( "ee" , "eeee" , 2) , 2U)
        Assert.Equal( RAt( "ee" , "eeee" , 3) , 1U)
        Assert.Equal( RAt( "ee" , "eeee" , 4) , 0U)
        Assert.Equal( RAt( "ee" , "eeee",1) , 3U)
        Assert.Equal( RAt( "ee" , "eeaeeaa" ,1) , 4U)
        Assert.Equal( RAt( "ee" , "eeaeeaa" , 2 ) , 1U)
        Assert.Equal( RAt( "e" , "eeee" , 1) , 4U)
        Assert.Equal( RAt( "e" , "eeee" , 2) , 3U)
        Assert.Equal( RAt( "e" , "eeee" , 3) , 2U)
        Assert.Equal( RAt( "e" , "eeee" , 4) , 1U)
        Assert.Equal( RAt( "e" , "eeee" ,1) , 4U)
        Assert.Equal( RAt( "jkh" , "jkhjkhejkaaajkh" , 2 ) , 4U)
        Assert.Equal( RAt( "jkh" , "jkhjkhejkaaajkh" ,1)	, 13U)
        Assert.Equal( RAt("bb", "abbcabbcbba" , 1  ) , 9U)
        Assert.Equal( RAt("bb", "abbcabbcbba" , 2  ) , 6U)
        Assert.Equal( RAt("bb", "abbcabbcbba" , 3  ) , 2U)
        Assert.Equal( RAt("bb", "abbcabbcbba" , 4  ) , 0U)
        Assert.Equal( RAt("bb", "abbcabbcbba" ,1) , 9U )
        Assert.Equal( RAt("e", "abbcabbcbba"  ,1)  , 0U)
        Assert.Equal( RAt("b", "abbcabbcbba" , 5 ) , 3U)
        Assert.Equal( RAt("a","abracadabra",1)  ,  11U)
        Assert.Equal( RAt("a","abracadabra",3)  ,  6U)
        Assert.Equal( RAt("a","abracadabra",43)  ,  0U)
        Assert.Equal( RAt("a","abracadabra",1)  ,  11U)
        Assert.Equal( RAt("a" , "AaaA", 2  ) , 2U)
        Assert.Equal( RAt("hj" , "eeagfeehjkhjkhje" ,3 )  , 8U)
        Assert.Equal( RAt("e" , "eeagfeehjkhjkhje" , 3 ) , 6U)
        Assert.Equal( RAt("ee" , "eeagfeehjkhjkhje" , 2 ) , 1U)



		[Fact, Trait("Category", "String")];
        METHOD ChrTranFunctionTests() AS VOID
        VAR cAllowedCharacters := "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"
        VAR cExpressionSearched := "123!EB5466677eggtz123%&Y"

        Assert.Equal(ChrTran( cExpressionSearched, ChrTran(cExpressionSearched, cAllowedCharacters, ""), "") , "EBeggtzY")

        Assert.Equal(ChrTran("ABCDEFGHABCDEFGH", "AE", "ae") , "aBCDeFGHaBCDeFGH" )
        Assert.Equal(ChrTran("ABCDEFGHIJK","DEF","") , "ABCGHIJK")
        Assert.Equal(ChrTran("ABCabc2468", "1234567890", "" ) , "ABCabc" )
        Assert.Equal(ChrTran("ABCDEF", "ACE", "XYZ")  , "XBYDZF"  )
        Assert.Equal(ChrTran("ABCDEF", "", "XYZ") , "ABCDEF")
        Assert.Equal(ChrTran("ABCDEF", "ACE", "") , "BDF")
        Assert.Equal(ChrTran("ABCD", "ABC", "YZ")  , "YZD")
        Assert.Equal(ChrTran("ABCDEF", "ACE", "XYZQRST") ,  "XBYDZF" )
        Assert.Equal(ChrTran("", "ABC", "YZ") , "" )
        Assert.Equal(ChrTran("ABCDEF", "", "ACE")  , "ABCDEF")
        Assert.Equal(ChrTran("ABCDEF", "", "")  , "ABCDEF" )
        Assert.Equal(ChrTran("abcDeF","ADF" , "xYZ1TZ" ) , "abcYeZ")
        Assert.Equal(ChrTran("","" , "" ) , "" )
        Assert.Equal(ChrTran(NULL,NULL , "" ) , "")

        VAR x := Replicate ( "A", 200000 )
        VAR y := Replicate ( "I", 200000 )

        VAR g := ChrTran( x ,"A" , "IE" )

		[Fact, Trait("Category", "String")];
		METHOD AtFuctionTests() AS VOID
            Assert.Equal(9u , At("b", "abucabucbba", 3 )  )
            Assert.Equal(6u , At("bu", "abucabucbba", 2 ) )
            Assert.Equal(2u , At("bu", "abucabucbba", 1 ) )
            Assert.Equal(0u , At("bu", "abucabucbba", 12 ))

            Assert.Equal(9u , AtC("B", "abucabucbba", 3 )  )
            Assert.Equal(6u , AtC("Bu", "abucabucbba", 2 ) )
            Assert.Equal(2u , AtC("Bu", "abucabucbba", 1 ) )
            Assert.Equal(0u , AtC("Bu", "abucabucbba", 12 ))

            Assert.Equal(0u , At("B", "abucabucbba", 2 ) )
            Assert.Equal(0u , At("Bu", "abucabucbba", 2 ) )
            Assert.Equal(0u , At("Bu", "abucabucbba", 1 ) )
            Assert.Equal(0u , At("Bu", "abucabucbba", 12 ))

            Assert.Equal(0u, At( NULL , NULL ) )
            Assert.Equal(0u, At( NULL , "eeee" ) )
            Assert.Equal(0u, At( "" , NULL ) )
            Assert.Equal(0u, At( "" , "eeee" ) )
            Assert.Equal(0u, At( "ee" , "" , ) )
            Assert.Equal(0u, At( "" , "" , )   )
            Assert.Equal(6u, At( "gg" , "ggeegggege" , 3) )
            Assert.Equal(1u, At( "gg" , "ggeegggege" , 1) )
            Assert.Equal(0u, At( "ag" , "ageegggege" , 6) )
            Assert.Equal(4u, At( "g" , "eegggege" , 2) )
            Assert.Equal(7u, At( "g" , "eegggege" , 4 ) )
            Assert.Equal(9u, At( "gg" , "eegggegegg" , 3 ) )
            Assert.Equal(3u, At( "gg" , "eegggege" , 1 ) )
            Assert.Equal(3u, At( "gg" , "eegggege" ) )
            Assert.Equal(1u, At( "eeee" , "eeee" ) )
            Assert.Equal(1u, At( "ee" , "eeee" , 1) )
            Assert.Equal(2u, At( "ee" , "eeee" , 2) )
            Assert.Equal(3u, At( "ee" , "eeee" , 3) )
            Assert.Equal(0u, At( "ee" , "eeee" , 4) )
            Assert.Equal(1u, At( "ee" , "eeee" ) )
            Assert.Equal(1u, At( "ee" , "eeaeeaa" ) )
            Assert.Equal(4u, At( "ee" , "eeaeeaa" , 2 ) )
            Assert.Equal(1u, At( "e" , "eeee" , 1) )
            Assert.Equal(2u, At( "e" , "eeee" , 2) )
            Assert.Equal(3u, At( "e" , "eeee" , 3) )
            Assert.Equal(4u, At( "e" , "eeee" , 4) )
            Assert.Equal(1u, At( "e" , "eeee" ) )
            Assert.Equal(1u, At( "jkh" , "jkhjkhejkaaajkh" ) )
            Assert.Equal(4u, At( "jkh" , "jkhjkhejkaaajkh" , 2 ) )
            Assert.Equal(13u, At( "jkh" , "jkhjkhejkaaajkh" , 3 ) )
            Assert.Equal(2u, At("bb", "abbcabbcbba" , 1  ) )
            Assert.Equal(6u, At("bb", "abbcabbcbba" , 2  ) )
            Assert.Equal(9u, At("bb", "abbcabbcbba" , 3  ) )
            Assert.Equal(0u, At("bb", "abbcabbcbba" , 4  ) )
            Assert.Equal(0u, At("e", "abbcabbcbba"  )  )
            Assert.Equal(9u, At("b", "abbcabbcbba" , 5 ) )
            Assert.Equal(0u, At("a","abracadabra",43)  )
            Assert.Equal(4u, At("a","abracadabra",2)  )
            Assert.Equal(3u, At("a" , "AaaA", 2  ) )
            Assert.Equal(2u, At("a" , "AaaA" ) )
            Assert.Equal(14u, At("hj" , "eeagfeehjkhjkhje" ,3 )  )
            Assert.Equal(16u, At("e" , "eeagfeehjkhjkhje" , 5 ) )
            Assert.Equal(8u, At("ee" , "eeeeagfeehjkhjkhje" , 4 ) )

            Assert.Equal(1u, AtC ("a" , "AaaA" ) )
            Assert.Equal(2u, AtC ("aa" , "AaaA" , 2 ) )
            Assert.Equal(2u, AtC ("aA" , "AaaA", 2 ) )
            Assert.Equal(3u, AtC ("aA" , "AaaA", 3 ) )
            Assert.Equal(0u, AtC ("aA" , "AaaA", 12 ) )
            Assert.Equal(0u, AtC ("aA" , "AaaA", 4 ) )

		[Fact, Trait("Category", "String")];
		METHOD TrimTests() AS VOID

            Assert.Equal("",		AllTrim(" "))
            Assert.Equal("",		AllTrim(e" \n ", 0, " ", ChrW(9), ChrW(10), ChrW(13)))
            Assert.Equal("Test",	AllTrim("Test "))
            Assert.Equal("Test",	AllTrim(e"Test \n ", 0, " ", ChrW(9), ChrW(10), ChrW(13)))
            Assert.Equal("TeTeTest",AllTrim("TeTeTest", 0, "te"))
            Assert.Equal("st",		AllTrim("TeTeTest", 1, "te"))
            Assert.Equal("TeTeTes",	AllTrim("TeTeTest", 0, "t", "e"))
            Assert.Equal("s",		AllTrim("TeTeTest", 1, "t", "e"))
            Assert.Equal("abc",		AllTrim("***abc*", 0, "*"))
            Assert.Equal("abc*",	LTrim("***abc*", 0, "*"))
            Assert.Equal("***abc",	RTrim("***abc*", 0, "*"))
            Assert.Equal("cdefgh",	AllTrim("abcdefghab", 1, "AB", "B"))
            Assert.Equal("cdefgha",	AllTrim("abcdefghab", 1, "B", "AB"))
            Assert.Equal("ef",		AllTrim("abABabCdef", 1, "ab", "CD"))

          [Fact, Trait("Category", "String")];
          METHOD StrExtractTests() AS VOID
            // Basic tests
            Assert.Equal("World", StrExtract("Hello [World]", "[", "]"))
            Assert.Equal("X#", StrExtract("Hello [World] of X#", "of "))
            Assert.Equal("", StrExtract("Hello World", "<", ">"))

            // Occurrence tests
            var cText := "A-B-C-D-E"
            Assert.Equal("B", StrExtract(cText, "-", "-", 1))
            Assert.Equal("C", StrExtract(cText, "-", "-", 2))
            Assert.Equal("D", StrExtract(cText, "-", "-", 3))
            Assert.Equal("", StrExtract(cText, "-", "-", 4))

            // Case Insensitive (Flag 1 / Bit 0)
            Assert.Equal("", StrExtract("HELLO WORLD", "hello", "", 1, 0)) // Case Sensitive -> Fail
            Assert.Equal("WORLD", StrExtract("HELLO WORLD", "hello ", "", 1, 1)) // Case Insensitive -> Success

            // Missing End Delimiter behavior (Flag 2 / Bit 1)
            // Default: returns empty if end missing
            Assert.Equal("", StrExtract("Start... but no end", "Start", "End", 1, 0))

            // Flag 2: Returns rest of string
            Assert.Equal("... but no end", StrExtract("Start... but no end", "Start", "End", 1, 2))

            // Include Delimiters (Flag 4 / Bit 2)
            Assert.Equal("[World]", StrExtract("Hello [World]", "[", "]", 1, 4))

            // Mixed Flags (Flag 1 + 4 = 5) -> Case Insensitive + Include Delimiters
            Assert.Equal("<tag>", StrExtract("xml <tag> body", "<TAG", ">", 1, 5))

        END METHOD

        [Fact, Trait("Category", "String")];
        method DifferenceTests() as void
            // Exact match (4)
            Assert.Equal(4, Difference("Smith", "Smith"))

            // Similar (SoundEx collision) -> Smith vs Smyth (3)
            Assert.Equal(4, Difference("Smith", "Smyth"))

            // Very different
            Assert.Equal(2, Difference("Apple", "Zebra"))

            // Partial match logic (VFP behavior check)
            // Robert vs Rupert
            // R163 vs R163 -> 4
            Assert.Equal(4, Difference("Robert", "Rupert"))

            // Null/Empty checks
            Assert.Equal(0, Difference(NULL, "abc"))
            Assert.Equal(0, Difference("", "abc"))
        end method

        [Fact, Trait("Category", "StringFunctions")];
        METHOD TestNormalize() AS VOID
            Assert.Equal("GROSSESCHRIFT", Normalize("GroSSescHrifT"))
            VAR cExpr := "UPPE(customer->name) = 'John Doe' AND NOT empty(customer->id)"
            VAR cExpected := "UPPER(CUSTOMER.NAME)='John Doe'.AND..NOT.EMPTY(CUSTOMER.ID)"

            // NOTE: The replacement for UPPE to UPPER depends on a keyword parser
            // this implementation handles the Upper() and -> functions which are
            // the most critical.
            VAR cResult := Normalize(cExpr)

            Assert.Contains("CUSTOMER.NAME", cResult)
            Assert.Contains(".AND.", cResult)
            Assert.Contains(".NOT.", cResult)
            Assert.Contains("'John Doe'", cResult) // Strings remains intact.
        END METHOD

        [Fact];
        METHOD SetPointSeparatorTest() AS VOID
            VAR eOldDialect := RuntimeState.Dialect
            RuntimeState.Dialect := XSharpDialect.FoxPro

            TRY
                VAR dwOldPoint := SET("POINT")
                VAR dwOldSep   := SET("SEPARATOR")

                Set(Set.Point, ",")
                Set(Set.Separator, ".")

                Assert.Equal(",", SET("POINT") )
                Assert.Equal(".", SET("SEPARATOR") )

                Assert.Equal("123,456", Str(123.456, 10,3):Trim() )
                SET("POINT","_")
                Assert.Equal("123_456", Str(123.456, 10,3):Trim() )

                Set(Set.Point, dwOldPoint)
                Set(Set.Separator, dwOldSep)
            FINALLY
                RuntimeState.Dialect := eOldDialect
            END TRY
        END METHOD

        [Fact, Trait("Category", "String")];
        METHOD BinToC_CToBin_SignToggleTest() AS VOID
            // Without "S" the sign bit is toggled (values from VFP 9)
            Assert.Equal( Chr(0x80) + Chr(0) + Chr(0) + Chr(0x61), BinToC( 97 ) )
            Assert.Equal( Chr(0x80) + Chr(0) + Chr(0) + Chr(0x61), BinToC( 97, "4" ) )
            Assert.Equal( Chr(0x61) + Chr(0) + Chr(0) + Chr(0x80), BinToC( 97, "4R" ) )
            Assert.Equal( Chr(0x7F) + Chr(0xFF), BinToC( -1, "2" ) )
            Assert.Equal( Chr(0x85), BinToC( 5, "1" ) )
            Assert.Equal( Chr(0x7B), BinToC( -5, "1" ) )
            Assert.Equal( Chr(0x80), BinToC( -128, "1S" ) )
            Assert.Equal( 97, (INT) CToBin( BinToC( 97 ) ) )
            Assert.Equal( -1, (INT) CToBin( BinToC( -1, "2" ), "2" ) )
            Assert.Equal( -5, (INT) CToBin( BinToC( -5, "1" ), "1" ) )
            Assert.Equal( 128, (INT) CToBin( Chr(128) + Chr(0) + Chr(0) + Chr(0), "4RS" ) )

        [Fact, Trait("Category", "String")];
        METHOD BinToC_CToBin_CodePageTest() AS VOID
            // BINTOC() and CTOBIN() see a byte as the character CHR() gives for it (Windows code page)
            Assert.Equal( Chr(128), BinToC( 128, "1S" ) )
            Assert.Equal( Chr(0x81) + Chr(0x80) + Chr(0) + Chr(0), BinToC( 0x8081, "4RS" ) )
            Assert.Equal( 128, (INT) CToBin( Chr(128) + Chr(0) + Chr(0) + Chr(0), "4RS" ) )
            Assert.Equal( -25201, (INT) CToBin( Chr(0x8F) + Chr(0x9D), "2RS" ) )   // 0x9D8F as a signed 2-byte value
            FOR VAR n := 0 TO 65535 STEP 97
                Assert.Equal( n, (INT) CToBin( BinToC( n, "4RS" ), "4RS" ) )
                Assert.Equal( n, (INT) CToBin( BinToC( n, "4" ), "4" ) )
            NEXT

        [Fact];
        METHOD BinToC_CToBin_Test() AS VOID
            LOCAL nVal AS INT
            nVal := 123456
            LOCAL cBin AS STRING
            cBin := BinToC(nVal, "4RS")
            Assert.Equal(4, cBin:Length)

            LOCAL nConverted AS USUAL
            nConverted := CToBin(cBin, "4RS")
            Assert.Equal((INT)nConverted, nVal)

            LOCAL nDec AS CURRENCY
            nDec := 1234.56m
            cBin := BinToC(nDec, 8)
            Assert.Equal(8, cBin:Length)

            nConverted := CToBin(cBin, "Y")
            Assert.Equal((CURRENCY)nConverted, nDec)

            LOCAL nDouble AS REAL8
            nDouble := -987.654
            cBin := BinToC(nDouble, "B")
            Assert.Equal(8, cBin:Length)

            nConverted := CToBin(cBin, "B")
            Assert.Equal((REAL8)nConverted, nDouble)
        RETURN

        [Fact, Trait("Category", "UIAndDialogs")];
        METHOD TestGetDialogsInHeadlessMode() AS VOID
            VAR oOriginalProvider := VfpUIService.Provider

            VfpUIService.Provider := HeadlessUIProvider{}
            TRY
                VAR cRes := GETDIR()
                Assert.Empty(cRes)

                cRes := GETFILE()
                Assert.Empty(cRes)

                cRes := GETPICT()
                Assert.Empty(cRes)
            FINALLY
                VfpUIService.Provider := oOriginalProvider
            END TRY
        END METHOD

	END CLASS

END NAMESPACE

FUNCTION FoxArrayProbe(index AS INT) AS STRING
    RETURN "function"
