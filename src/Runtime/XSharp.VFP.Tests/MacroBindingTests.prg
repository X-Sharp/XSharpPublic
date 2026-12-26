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
        METHOD NullableFunctions(fox2 AS LOGIC) AS VOID
            RunWithFoxParenArrayAccess({ =>
                VAR compiler := (XSharp.Runtime.MacroCompiler)RuntimeState.MacroCompiler
                VAR options := compiler:Options
                VAR previous := options:FoxNullableFunctions
                TRY
                    options:FoxNullableFunctions := TRUE
                    VAR nullable := MCompile("{|n| STR(n)}")
                    VAR nullType := (DWORD)__UsualType.Null
                    options:FoxNullableFunctions := FALSE
                    VAR legacy := MCompile("{|n| STR(n)}")
                    FOREACH VAR enabled IN <LOGIC>{FALSE,TRUE,FALSE}
                        options:FoxNullableFunctions := enabled
                        FOREACH VAR fn IN <STRING>{"sTr","PadL","PADR","padc"}
                            VAR args := IIF(fn == "sTr","(.NULL.)","(.NULL.,5,'.')")
                            Assert.Equal(enabled, UsualType(Evaluate(fn+args)) == nullType)
                            Assert.Equal(nullType, UsualType(Evaluate(fn+"Nullable"+args)))
                            Assert.Equal((DWORD)__UsualType.String, UsualType(Evaluate("XSharp.VFP.Functions."+fn+args)))
                        NEXT
                        Assert.Equal(enabled, UsualType(Evaluate("PADL(STR(.NULL.),12)")) == nullType)
                        IF enabled
                            Assert.Equal(11u,Assert.ThrowsAny<Error>({ => Evaluate("STR(1,,2)") }):SubCode)
                            Assert.Equal(11u,Assert.ThrowsAny<Error>({ => Evaluate("PADL(.T.,5)") }):SubCode)
                            Assert.Equal(11u,Assert.ThrowsAny<Error>({ => Evaluate("PADC('x',3,'')") }):SubCode)
                        ELSE
                            Assert.Equal(Str(1,10,2), (STRING)Evaluate("STR(1,,2)"))
                            Assert.Equal("  .T.", (STRING)Evaluate("PADL(.T.,5)"))
                            Assert.Equal(" x ", (STRING)Evaluate("PADC('x',3,'')"))
                            Assert.Equal(1908u,Assert.ThrowsAny<Error>({ => Evaluate("STR(.NULL.,238)") }):SubCode)
                        ENDIF
                        Assert.Equal("  1", (STRING)Evaluate("STR(1,3)"))
                        Assert.Equal("..x", (STRING)Evaluate("PADL('x',3,'.')"))
                        Assert.Equal(nullType, UsualType(Eval(nullable,.NULL.)))
                        Assert.Equal("         0", (STRING)Eval(legacy,.NULL.))
                        Assert.Equal(enabled, Convert.IsDBNull(compiler:Compile("STR(.NULL.)"):EvalBlock()))
                        Assert.Throws<XSharp.MacroCompiler.CompilationError>({ => MCompile("PADL('a',2,'x',4)") })
                    NEXT
                FINALLY
                    options:FoxNullableFunctions := previous
                END TRY
            }, fox2)
            RETURN

        [Fact, Trait("Category", "Macro")];
        METHOD NullableFunctionDefaults() AS VOID
            VAR options := XSharp.MacroCompiler.MacroOptions.Default
            Assert.False(options:FoxNullableFunctions)
            Assert.False(XSharp.MacroCompiler.MacroOptions.VisualObjects:FoxNullableFunctions)
            Assert.True(XSharp.MacroCompiler.MacroOptions.FoxPro:FoxNullableFunctions)
            options:Dialect := XSharpDialect.FoxPro
            Assert.True(options:FoxNullableFunctions)
            options:FoxNullableFunctions := FALSE
            RunWithFoxParenArrayAccess({ =>
                VAR direct := XSharp.MacroCompiler.Compilation.Create<USUAL>(options)
                VAR fox := XSharp.MacroCompiler.Compilation.Create<USUAL>(XSharp.MacroCompiler.MacroOptions.FoxPro)
                VAR source := "STR(.NULL.)"
                VAR args := USUAL[]{0}
                Assert.Equal("         0", (STRING)direct:Compile(source):Macro:Invoke(args))
                Assert.True(UsualType(fox:Compile(source):Macro:Invoke(args)) == (DWORD)__UsualType.Null)
                Assert.False(UsualType(direct:Compile(source):Macro:Invoke(args)) == (DWORD)__UsualType.Null)
                VAR voOptions := XSharp.MacroCompiler.MacroOptions.VisualObjects
                voOptions:FoxNullableFunctions := TRUE
                VAR vo := XSharp.MacroCompiler.Compilation.Create<USUAL>(voOptions)
                Assert.Equal((DWORD)__UsualType.String, UsualType(vo:Compile("{|v| STR(v)}"):Macro:Invoke(<USUAL>{.NULL.})))
                options:ParseMode := XSharp.MacroCompiler.ParseMode.Statements
                VAR script := XSharp.MacroCompiler.Compilation.Create<USUAL>(options)
                Assert.False(UsualType(script:Compile("RETURN STR(.NULL.)"):Macro:Invoke(args)) == (DWORD)__UsualType.Null)
                options:FoxNullableFunctions := TRUE
                Assert.True(UsualType(script:Compile("RETURN STR(.NULL.)"):Macro:Invoke(args)) == (DWORD)__UsualType.Null)
            }, TRUE)
            RETURN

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
