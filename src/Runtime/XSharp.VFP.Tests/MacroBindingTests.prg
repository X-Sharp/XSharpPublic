//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.IO
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests

    CLASS MacroBindingTests
        [Theory, InlineData(FALSE), InlineData(TRUE), Trait("Category", "Macro")];
        METHOD ModOverloads(fox2 AS LOGIC) AS VOID
            RunWithFoxParenArrayAccess({ =>
                Assert.Equal(1, (INT)Evaluate("MOD(-5,3)"))
                Assert.Equal(-1, (INT)Evaluate("MOD(5,-3)"))
                Assert.Equal(-2, (INT)Evaluate("MOD(-5,-3)"))
                Assert.Equal(0, (INT)Evaluate("MOD(-6,3)"))
                Assert.Equal(1, (INT)Evaluate("MOD((INT)-5,(INT64)3)"))
                Assert.Equal(1, (INT)Evaluate("MOD((REAL8)-5,3)"))
                Assert.Equal(4, (INT)Evaluate("MOD(-12345678901,7)"))
                Assert.Equal(9999999995L, (INT64)Evaluate("MOD(-5,10000000000)"))
                Assert.Equal(0, (INT)Evaluate("MOD(-2147483648,-1)"))
                Assert.Equal(0.0, (REAL8)Evaluate("MOD(0.3,0.1)"), 12)
                VAR fraction := Evaluate("MOD(-5.5,3)")
                Assert.Equal((DWORD)__UsualType.Float, UsualType(fraction))
                Assert.Equal(0.5, (REAL8)fraction, 12)
                VAR amount := Evaluate("MOD(-$5.5,2)")
                Assert.Equal((DWORD)__UsualType.Currency, UsualType(amount))
                Assert.Equal(0.5m, (DECIMAL)(CURRENCY)amount)
                amount := Evaluate("MOD(-5,$3)")
                Assert.Equal((DWORD)__UsualType.Currency, UsualType(amount))
                Assert.Equal(1m, (DECIMAL)(CURRENCY)amount)
                VAR block := MCompile("{|a,b| MOD(a,b)}")
                Assert.Equal(1, (INT)Eval(block,-5,3))
                Assert.Equal(0.5, (REAL8)Eval(block,-5.5,3), 12)
                Assert.Equal(0, (INT)Eval(block,Int64.MinValue,-1))
                Assert.Equal(1, (INT)Eval(MCompile("{|a| MOD(a,3)}"),-5))
                Assert.Equal(2, (INT)Eval(MCompile("{|n| MOD(n := n+1,3)+n}"),0))
                Assert.Equal(2, (INT)Evaluate("ABS(MOD(1,-3))"))
            }, fox2)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE), Trait("Category", "Macro")];
        METHOD ModErrors(fox2 AS LOGIC) AS VOID
            RunWithFoxParenArrayAccess({ =>
                Assert.True(IsNull(Evaluate("MOD(.NULL.,3)")))
                Assert.True(IsNull(Evaluate("MOD(3,.NULL.)")))
                FOREACH VAR expr IN <STRING>{"MOD(3,0)", "MOD(.NULL.,0)", "MOD(3.5,0)"}
                    Assert.Throws<DivideByZeroException>({ => (REAL8)Evaluate(expr) })
                NEXT
                FOREACH VAR expr IN <STRING>{"MOD('bad',2)", "MOD(3,.T.)"}
                    Assert.Equal((DWORD)EG_ARG, Assert.Throws<Error>({ => (REAL8)Evaluate(expr) }):Gencode)
                NEXT
                FOREACH VAR expr IN <STRING>{"MOD()", "MOD(1)", "MOD(1,2,3)"}
                    VAR failure := Assert.Throws<XSharp.MacroCompiler.CompilationError>({ => MCompile(expr) })
                    Assert.Equal(XSharp.MacroCompiler.ErrorCode.NoSuitableOverload, failure:Code)
                    failure := Assert.Throws<XSharp.MacroCompiler.CompilationError>({ => MCompile("XSharp.VFP.Functions." + expr) })
                    Assert.Equal(XSharp.MacroCompiler.ErrorCode.ArgumentsNotMatch, failure:Code)
                NEXT
            }, fox2)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE), Trait("Category", "Macro")];
        METHOD RuntimeOverloads(fox2 AS LOGIC) AS VOID
            RunWithFoxParenArrayAccess({ =>
                Assert.Equal((STRING)Version(), (STRING)Evaluate("VERSION()"))
                Assert.Equal(2, (INT)Evaluate("VERSION(2)"))
                Assert.Equal(Date(2024,1,1), (DATE)Evaluate("DATE(2024,1,1)"))
                Assert.Equal(Transform(1,"99"), (STRING)Evaluate("TRANSFORM(1,'99')"))
                Assert.Equal("a", (STRING)Evaluate("LEFT('abc',1)"))
                Assert.Equal("", (STRING)Evaluate("LEFT('abc',-1)"))
                Assert.Equal("ab", (STRING)Evaluate("LEFT('abc',(DWORD)2)"))
                Assert.Equal("ab", (STRING)Evaluate("LEFT('abc',(INT64)2)"))
                Assert.Equal("  ", (STRING)Evaluate("SPACE((DWORD)2)"))
                Assert.Equal(Transform("ab","@!"), (STRING)Evaluate("TRANSFORM('ab','@!')"))
                VAR failure := Assert.Throws<XSharp.MacroCompiler.CompilationError>({ => MCompile("LEFT('abc',1,2)") })
                Assert.Equal(XSharp.MacroCompiler.ErrorCode.NoSuitableOverload, failure:Code)
            }, fox2)
            RETURN

        STATIC METHOD Choose(first AS INT, second AS INT64) AS INT => 1
        STATIC METHOD Choose(first AS INT64, second AS INT) AS INT => 2

        [Fact, Trait("Category", "Macro")];
        METHOD AmbiguousOverloads() AS VOID
            RunWithFoxParenArrayAccess({ =>
                VAR previous := RuntimeState.MacroResolver
                VAR expression := "XSharp.VFP.Tests.MacroBindingTests.Choose(1,1)"
                TRY
                    RuntimeState.MacroResolver := { lhs, rhs, types => 0 }
                    VAR failure := Assert.Throws<XSharp.MacroCompiler.CompilationError>({ => MCompile(expression) })
                    Assert.Equal(XSharp.MacroCompiler.ErrorCode.AmbiguousCall, failure:Code)
                    RuntimeState.MacroResolver := { lhs, rhs, types =>
                        Assert.Equal(TYPEOF(MacroBindingTests), lhs:DeclaringType)
                        Assert.Equal(TYPEOF(MacroBindingTests), rhs:DeclaringType)
                        RETURN IIF(((System.Reflection.MethodInfo)lhs):GetParameters()[1]:ParameterType == TYPEOF(INT), 1, 2)
                    }
                    Assert.Equal(1, (INT)Evaluate("MOD(-5,3)"))
                    Assert.Equal(1, (INT)Evaluate(expression))
                FINALLY
                    RuntimeState.MacroResolver := previous
                END TRY
            }, TRUE)
            RETURN

        [Fact, Trait("Category", "Macro")];
        METHOD QualifiedCallsStayIsolated() AS VOID
            RunWithFoxParenArrayAccess({ =>
                FOR VAR i := 1 TO 3
                    Assert.True(IsNull(Evaluate("MOD(.NULL.,3)")))
                    VAR failure := Assert.Throws<XSharp.MacroCompiler.CompilationError>({ => MCompile("XSharp.Core.Functions.MOD(.NULL.,3)") })
                    Assert.Equal(XSharp.MacroCompiler.ErrorCode.NoSuitableOverload, failure:Code)
                    Assert.Equal(-2, (INT)Evaluate("XSharp.Core.Functions.MOD(-5,3)"))
                    Assert.Equal(-2, (INT)Evaluate("XSharp.RT.Functions.MOD(-5,3)"))
                    Assert.Equal(1, (INT)Evaluate("XSharp.VFP.Functions.MOD(-5,3)"))
                NEXT
            }, TRUE)
            RETURN

        [Fact, Trait("Category", "Macro")];
        METHOD VoKeepsTypedRemainder() AS VOID
            VAR previous := RuntimeState.Dialect
            TRY
                RuntimeState.Dialect := XSharpDialect.VO
                Assert.Equal(-2, (INT)MExec(MCompile("MOD(-5,3)")))
            FINALLY
                RuntimeState.Dialect := previous
            END TRY
            RETURN

        [Fact, Trait("Category", "Macro")];
        METHOD FileHandleOverloads() AS VOID
            RunWithFoxParenArrayAccess({ =>
                VAR fileName := Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())
                LOCAL handle := -1 AS INT64
                TRY
                    VAR openFile := MCompile("{|path| FOPEN((STRING)path)}")
                    VAR missing := Eval(openFile,fileName)
                    Assert.True(IsNumeric(missing))
                    Assert.Equal(-1L, (INT64)missing)
                    VAR created := Eval(MCompile("{|path| FCREATE((STRING)path)}"),fileName)
                    handle := (INT64)created
                    Assert.True(IsNumeric(created))
                    Assert.True(handle > 0)
                    Assert.True(FClose(handle))
                    handle := -1
                    VAR opened := Eval(openFile,fileName)
                    handle := (INT64)opened
                    Assert.True(IsNumeric(opened))
                    Assert.True(handle > 0)
                FINALLY
                    IF handle > 0
                        FClose(handle)
                    ENDIF
                    File.Delete(fileName)
                END TRY
            }, TRUE)
            RETURN
    END CLASS
END NAMESPACE
