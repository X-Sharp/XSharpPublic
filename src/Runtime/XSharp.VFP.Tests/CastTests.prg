//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests

    CLASS CastTests
        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro

        [Fact, Trait("Category", "Cast")];
        METHOD Cast_MacroExpression() AS VOID
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            Assert.Equal("N", (STRING) Evaluate("VARTYPE(CAST('123' AS Integer))"))
            Assert.Equal("12  ", (STRING) Evaluate("Cast(Cast('12' AS I NULL) AS c(2+2) NOT NULL)"))
            Assert.Equal("abc", (STRING) Evaluate("Cast('abcde' AS VarChar((INT) Len('abc')))"))
            VAR number := (FLOAT) Evaluate("Cast(3.14 AS Numeric(2*4,1+1))")
            Assert.Equal(8, (INT) number:Digits)
            Assert.Equal(2, (INT) number:Decimals)
            Assert.Equal(42, (INT) Evaluate("CAST('42' AS (Upper('i')) NOT NULL)"))

        [Fact, Trait("Category", "Cast")];
        METHOD Cast_ExpressionArguments() AS VOID
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            LOCAL width := 3 AS INT
            Assert.Equal("12  ", (STRING) CAST(CAST("12" AS (Upper("i"))) AS C(width + 1) NOT NULL))
            Assert.Equal("abc", (STRING) CAST("abcde" AS VarChar((INT) Len("abc"))))
            VAR number := (FLOAT) CAST(3.14 AS Numeric(width * 2, Max(1, 2)) NULL)
            Assert.Equal(6, (INT) number:Digits)
            Assert.Equal(2, (INT) number:Decimals)
            Assert.Equal("C", VarType(VarType(CAST(42 AS I)), TRUE))

        [Fact, Trait("Category", "Cast")];
        METHOD VarType_DeferredMacro() AS VOID
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            Assert.Equal("U", (STRING) Evaluate("VARTYPE(unknownCastVariable)"))
            Assert.Equal("U", (STRING) Evaluate("VarType(unknownCastVariable, .T.)"))
            // Field access reports EDB_FIELDNAME, which the existing VARTYPE helper propagates.
            VAR failure := Assert.Throws<XSharp.Error>({ => (STRING) Evaluate("VarType(unknownCastAlias->id)") })
            Assert.Equal((DWORD) EDB_FIELDNAME, failure:SubCode)
            Assert.Equal("U", (STRING) Evaluate("VarType(CAST(unknownCastVariable AS C(4)))"))
            Assert.Equal("C", (STRING) Evaluate("VarType(VarType(unknownCastVariable))"))
            VAR block := MCompile("{|value, kind| VarType(CAST(value AS (kind)))}")
            Assert.Equal("N", (STRING) Eval(block, "123", "I"))
            Assert.Equal("C", (STRING) Eval(block, 123, "C"))
            Assert.Equal(2, (INT) Eval(MCompile("{|n| VARTYPE(++n), n}"), 1))

        [Theory];
        [InlineData("CAST(1 AS")];
        [InlineData("CAST(1 AS unknownType)")];
        [InlineData("CAST(1 AS CURR)")];
        [InlineData("CAST(1 AS NUME)")];
        [InlineData("CAST(1 AS C())")];
        [InlineData("CAST(1 AS N(5,))")];
        [InlineData("CAST(1 AS N(5,2,1))")];
        [InlineData("CAST(1 AS I NOT)")];
        [InlineData("CAST(1 AS I NULL NULL)")];
        [InlineData("CAST(1 AS ('C')(5))")];
        [InlineData("CAST(1,2 AS I)")];
        [InlineData("CAST( AS I)")];
        [InlineData("VarType()")];
        [InlineData("VarType(1, .T., .F.)")];
        METHOD Cast_RejectInvalidMacro(source AS STRING) AS VOID
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            Assert.Throws<XSharp.MacroCompiler.CompilationError>({ => MCompile(source) })

        [Fact, Trait("Category", "Cast")];
        METHOD VarType_OnlyValueIsDeferred() AS VOID
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            LOCAL count := 0 AS INT
            Assert.Equal("N", VarType(++count))
            Assert.Equal(1, count)
            Assert.Throws<XSharp.Error>({ => (STRING) Evaluate("VARTYPE(1, unknownCastFlag)") })
            Assert.Throws<XSharp.Error>({ => (STRING) Evaluate("@@VarType(unknownCastVariable)") })
            Assert.Throws<XSharp.Error>({ => VarType(CAST(1 AS ("BadType"))) })
            Assert.Throws<XSharp.Error>({ => (STRING) Evaluate("VarType(CAST(1 AS ('BadType')))") })

        [Fact, Trait("Category", "Cast")];
        METHOD Cast_QualifiedCalls() AS VOID
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            VAR receiver := CastReceiver{}
            Assert.Equal(12, receiver:VarType(receiver:Cast(5)))
            VAR block := MCompile("{|obj| obj:VarType(obj:Cast(5))}")
            Assert.Equal(12, (INT) Eval(block, receiver))
            Assert.Equal(5, INT(_CAST, 5))
            Assert.Equal(5, (INT) Evaluate("INT(_CAST, 5)"))

        [Fact, Trait("Category", "Cast")];
        METHOD Cast_CompiledAndMacroTargets() AS VOID
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            LOCAL sample := "123" AS USUAL
            CheckCastTarget("w", sample, CAST(sample AS w))
            CheckCastTarget("Blob", sample, CAST(sample AS Blob))
            CheckCastTarget("q", sample, CAST(sample AS q))
            CheckCastTarget("VarBinary", sample, CAST(sample AS VarBinary))
            CheckCastTarget("c", sample, CAST(sample AS c))
            CheckCastTarget("Char", sample, CAST(sample AS Char))
            CheckCastTarget("Character", sample, CAST(sample AS Character))
            CheckCastTarget("m", sample, CAST(sample AS m))
            CheckCastTarget("Memo", sample, CAST(sample AS Memo))
            CheckCastTarget("v", sample, CAST(sample AS v))
            CheckCastTarget("VarChar", sample, CAST(sample AS VarChar))
            CheckCastTarget("I", sample, CAST(sample AS I))
            CheckCastTarget("Int", sample, CAST(sample AS Int))
            CheckCastTarget("INTEGER", sample, CAST(sample AS INTEGER))
            CheckCastTarget("b", sample, CAST(sample AS b))
            CheckCastTarget("Double", sample, CAST(sample AS Double))
            CheckCastTarget("f", sample, CAST(sample AS f))
            CheckCastTarget("Float", sample, CAST(sample AS Float))
            CheckCastTarget("N", sample, CAST(sample AS N))
            CheckCastTarget("Num", sample, CAST(sample AS Num))
            CheckCastTarget("Numeric", sample, CAST(sample AS Numeric))

            sample := 1
            CheckCastTarget("Y", sample, CAST(sample AS Y))
            CheckCastTarget("Currency", sample, CAST(sample AS Currency))
            CheckCastTarget("g", sample, CAST(sample AS g))
            CheckCastTarget("General", sample, CAST(sample AS General))
            CheckCastTarget("L", sample, CAST(sample AS L))
            CheckCastTarget("Logical", sample, CAST(sample AS Logical))

            sample := DateTime{2024, 2, 29, 12, 30, 0}
            CheckCastTarget("d", sample, CAST(sample AS d))
            CheckCastTarget("Date", sample, CAST(sample AS Date))
            CheckCastTarget("t", sample, CAST(sample AS t))
            CheckCastTarget("DateTime", sample, CAST(sample AS DateTime))

        PRIVATE STATIC METHOD CheckCastTarget(target AS STRING, sample AS USUAL, compiled AS USUAL) AS VOID
            VAR block := MCompile("{|x| CAST(x AS " + target + ")}")
            Assert.Equal((OBJECT) compiled, (OBJECT) Eval(block, sample))

        // Full type names must route to the same handler as the single-letter codes
        [Fact, Trait("Category", "Cast")];
        METHOD Cast_FullTypeNames() AS VOID
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            Assert.Equal("N", VarType(CAST("123" AS Integer)))
            Assert.Equal("N", VarType(CAST("123" AS Int)))
            Assert.Equal("N", VarType(CAST("123" AS Num)))       // Num alias
            Assert.Equal("N", VarType(CAST("123" AS Numeric)))
            Assert.Equal("C", VarType(CAST(65 AS Character)))
            Assert.Equal("C", VarType(CAST(65 AS Char)))
            Assert.Equal("Y", VarType(CAST(1 AS Currency)))
            Assert.Equal("L", VarType(CAST(1 AS Logical)))

        // Type name is case-insensitive
        [Fact, Trait("Category", "Cast")];
        METHOD Cast_CaseInsensitive() AS VOID
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            Assert.Equal("N", VarType(CAST("123" AS n)))
            Assert.Equal("N", VarType(CAST("123" AS integer)))

        // numeric -> character: default width is 1 (VFP), explicit width honored
        [Fact, Trait("Category", "Cast")];
        METHOD Cast_CharacterWidth() AS VOID
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            Assert.Equal("6", (STRING) CAST(65 AS C))            // "65" truncated to default width 1
            Assert.True(Len(CAST(65 AS C)) == 1)
            Assert.True(Len(CAST(65 AS C(20))) == 20)
            Assert.Equal("65", AllTrim(CAST(65 AS C(20))))

        // width + precision
        [Fact, Trait("Category", "Cast")];
        METHOD Cast_NumericPrecision() AS VOID
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            Assert.Equal("N", VarType(CAST(3.14159 AS Numeric(8,2))))

        // NULL / NOT NULL clause must be accepted (and ignored at expression level)
        [Fact, Trait("Category", "Cast")];
        METHOD Cast_NullClause() AS VOID
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            Assert.Equal("N", VarType(CAST("123" AS Integer NULL)))
            Assert.Equal("N", VarType(CAST("123" AS Integer NOT NULL)))
            Assert.Equal("C", VarType(CAST(65 AS Char(10) NOT NULL)))

        // dynamic type: CAST(x AS (expr)) where expr yields the type name at runtime
        [Fact, Trait("Category", "Cast")];
        METHOD Cast_DynamicType() AS VOID
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            LOCAL cTipo := "N" AS STRING
            Assert.Equal("N", VarType(CAST(65 AS (cTipo))))
            Assert.Equal("N", VarType(CAST(65 AS (cTipo) NOT NULL)))

    END CLASS

    CLASS CastReceiver
        METHOD Cast(value AS INT) AS INT
            RETURN value + 1
        METHOD VarType(value AS INT) AS INT
            RETURN value * 2
    END CLASS

END NAMESPACE
