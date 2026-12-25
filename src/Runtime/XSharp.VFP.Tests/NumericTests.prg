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


// Array tests are not working correctly yet with the current build
BEGIN NAMESPACE XSharp.VFP.Tests

	CLASS NumericTests
		STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro

        PRIVATE STATIC METHOD VerifyCurrencyRounding(sample AS DECIMAL, down AS DECIMAL, up AS DECIMAL) AS VOID
            VAR amount := (CURRENCY)sample
            Assert.Equal((DWORD)__UsualType.Currency, UsualType(Floor(amount)))
            Assert.Equal((DWORD)__UsualType.Currency, UsualType(Ceiling(amount)))
            Assert.Equal(down, (DECIMAL)(CURRENCY)Floor(amount))
            Assert.Equal(up, (DECIMAL)(CURRENCY)Ceiling(amount))
            Assert.Equal(down, (DECIMAL)(CURRENCY)Eval(MCompile("{|x| FLOOR(x)}"), amount))
            Assert.Equal(up, (DECIMAL)(CURRENCY)Eval(MCompile("{|x| CEILING(x)}"), amount))
            RETURN

        [Fact, Trait("Category", "Numeric")];
        METHOD IntegerTruncation() AS VOID
            Assert.Equal(3000000000L, (INT64)Int(3000000000.50))
            Assert.Equal(29, (INT)Int(0.29 * 100))
            Assert.Equal(-3, (INT)Int(-0.3 / 0.1))
            Assert.Equal(2, (INT)Int(2.999999999999999))
            Assert.Equal(-2, (INT)Int(-2.9999999999999996))
            Assert.Equal(28, (INT)Int(28.999999999999996))
            Assert.Equal(1, (INT)Int(0.9999999999999999))
            Assert.Equal(0, (INT)Int(0.9999999999999998))
            Assert.Equal(29, (INT)Int(0.29000000000 * 100))
            Assert.Equal(28, (INT)Int(0.290000000000 * 100))
            Assert.Equal(57000000000L, (INT64)Int(0.57 * 100000000000L))
            Assert.Equal(56999999999L, (INT64)Int(0.570 * 100000000000L))
            Assert.Equal(4, (INT)MExec(MCompile("INT(_CAST, 4)")))
            Assert.Equal(3000000000L, (INT64)MExec(MCompile("INT(3000000000.50)")))
            Assert.Equal(29, (INT)MExec(MCompile("INT(0.29 * 100)")))
            Assert.Equal(-3, (INT)MExec(MCompile("INT(-0.3 / 0.1)")))
            Assert.Equal(2, (INT)MExec(MCompile("INT(2.999999999999999)")))
            Assert.Equal(-2, (INT)Eval(MCompile("{|x| INT(x)}"), -2.99))
            RETURN

        [Fact, Trait("Category", "Numeric")];
        METHOD SignedLimits() AS VOID
            VAR low := System.Int32.MinValue
            Assert.Equal(2147483648L, (INT64)Abs(low))
            Assert.Equal(2147483648L, (INT64)Abs(-2147483648))
            Assert.Equal(2147483648L, (INT64)Eval(MCompile("{|x| ABS(x)}"), low))
            Assert.Equal(2147483647, (INT)Abs(low + 1))
            Assert.Equal(0, (INT)Abs(0))
            LOCAL value := low AS USUAL
            Assert.Equal(-2147483649L, (INT64)(value - 1))
            Assert.Equal(2147483648L, (INT64)(value * -1))
            value := System.Int32.MaxValue
            Assert.Equal(2147483648L, (INT64)(value + 1))
            Assert.Equal(2147483649L, (INT64)Abs(-2147483649L))
            RETURN

        [Fact, Trait("Category", "Numeric")];
        METHOD CurrencyRounding() AS VOID
            VerifyCurrencyRounding(-2.25m, -2m, -3m)
            VerifyCurrencyRounding(-0.0001m, 0m, -1m)
            VerifyCurrencyRounding(-2m, -2m, -2m)
            VerifyCurrencyRounding(0m, 0m, 0m)
            VerifyCurrencyRounding(2.25m, 2m, 3m)
            Assert.Equal(-3, (INT)Floor(-2.25))
            Assert.Equal(-2, (INT)Ceiling(-2.25))
            RETURN

        PRIVATE STATIC METHOD VerifyMod(nDividend AS USUAL, nDivisor AS USUAL, nExpected AS REAL8) AS VOID
            Assert.Equal(nExpected, (REAL8) Mod(nDividend, nDivisor), 8)
            RETURN

        [Fact, Trait("Category", "Numeric")];
        METHOD ModHasSignOfDivisor() AS VOID
            VerifyMod(3, 2, 1)
            VerifyMod(-3, 2, 1)
            VerifyMod(3, -2, -1)
            VerifyMod(-3, -2, -1)
            VerifyMod(-1, 3, 2)
            VerifyMod(-4, 2, 0)
            VerifyMod(4, -2, 0)
            VerifyMod(-12345678901, 7, 4)
            VerifyMod(Int32.MinValue, -1, 0)
            VerifyMod(-5.5, 2, 0.5)
            VerifyMod(5.5, -2, -0.5)
            VerifyMod(-5, 1.5, 1)
            VerifyMod(5, 10000000000, 5)
            VerifyMod(-5, 10000000000, 9999999995)

            LOCAL nTyped := -1 AS INT
            LOCAL nCount := 3 AS INT
            Assert.Equal(2, (INT) Mod(nTyped, nCount))
            Assert.Equal(2, (INT) Mod(-1, 3))
            RETURN

        [Fact, Trait("Category", "Numeric")];
        METHOD ModWithDecimals() AS VOID
            // A binary remainder would return almost 0.1 here
            VerifyMod(0.3, 0.1, 0)
            VerifyMod(1, 0.1, 0)
            VerifyMod(-5.01, 2.00, 0.99)
            VerifyMod(1.25, -0.2, -0.15)
            VerifyMod(-10.123, 3, 1.877)
            // More than 15 digits
            VerifyMod((FLOAT) 9007199254740991, 2, 1)
            RETURN

        [Fact, Trait("Category", "Numeric")];
        METHOD ModResultType() AS VOID
            Assert.Equal((DWORD)__UsualType.Long, UsualType(Mod(-3, 2)))
            Assert.Equal((DWORD)__UsualType.Float, UsualType(Mod(5.5, 2)))
            Assert.Equal((DWORD)__UsualType.Currency, UsualType(Mod(-$5.5, 2)))
            Assert.Equal((DWORD)__UsualType.Currency, UsualType(Mod(-5, $3)))
            Assert.Equal((DWORD)__UsualType.Float, UsualType(Mod(5.5, $2)))
            VerifyMod(-$5.5, 2, 0.5)
            VerifyMod(-5, $3, 1)
            VerifyMod(-$1.2345, 0.01, 0.0055)
            RETURN

        [Fact, Trait("Category", "Numeric")];
        METHOD ModWithZeroNullAndWrongTypes() AS VOID
            Assert.Throws<DivideByZeroException>({ => (REAL8) Mod(3, 0) })
            Assert.Throws<DivideByZeroException>({ => (REAL8) Mod(3.5, 0) })
            Assert.Throws<DivideByZeroException>({ => (REAL8) Mod($3, 0) })
            Assert.Throws<DivideByZeroException>({ => (REAL8) Mod(.NULL., 0) })
            Assert.True(IsNull(Mod(.NULL., 2)))
            Assert.True(IsNull(Mod(3, .NULL.)))
            Assert.Equal((DWORD) EG_ARG, Assert.Throws<XSharp.Error>({ => (REAL8) Mod("a", 2) }):Gencode)
            Assert.Equal((DWORD) EG_ARG, Assert.Throws<XSharp.Error>({ => (REAL8) Mod(3, .T.) }):Gencode)
            Assert.Equal((DWORD) EG_ARG, Assert.Throws<XSharp.Error>({ => (REAL8) Mod("a", .NULL.) }):Gencode)
            RETURN

		[Fact, Trait("Category", "Numeric")];
		METHOD ConversionTests() AS VOID
            LOCAL c1 AS CURRENCY
            LOCAL c2 AS CURRENCY
            LOCAL f1 AS FLOAT
            LOCAL f2 AS FLOAT
            c1 := $1.2345
            c2 := NToM(1.2345444)
            Assert.True( c1  == c2 )
            f1 := 1.2345
            f2 := MToN($1.2345)
            Assert.True( f1  == f2 )
            Assert.Equal(1, Sign(1.2345))
            Assert.Equal(-1, Sign(-1.2345))
            Assert.Equal(0, Sign(0.0))

            c1 := $123.45
            c1 := - c1
            Assert.True(c1 == - $123.45)
            Assert.True(c1 == $0 - $123.45)
            Assert.True(c1 + $123.45 == $0.0)

            Assert.True(Integer(c1) == -123)
            Assert.True(Integer(-c1) == 123)
            Assert.True(Integer($10.25) == 10)

            LOCAL u := Val("$12345") AS USUAL
            Assert.Equal((DWORD) __UsualType.Currency, UsualType(u))


		[Fact, Trait("Category", "Numeric")];
		METHOD BitTests() AS VOID
            Assert.Equal(0h0000,      BitAnd(0h, 0hFFFF) )
            Assert.Equal(6,           (int) BitAnd(318, 7.5) )
            Assert.Equal(160,         BitAnd(-838, 0x06AC, 873445) )
            Assert.Equal(0h0000,      BitAnd(0h, 0hFFFF) )
            Assert.Equal(0h01234567,  BitAnd(0h01234567, 0h89abcdef) )
            Assert.Equal(319,         (int) BitOr(318, 7.5) )
            Assert.Equal(-1,          BitOr(-838, 0x06AC, 873445) )
            Assert.Equal(0hffff,      BitOr(0h, 0hFFFF) )
            Assert.Equal(0h89abcdef,  BitOr(0h01234567, 0h89abcdef) )
            Assert.Equal(313,         (int) BitXOr(318, 7.5) )
            Assert.Equal(-873997,     BitXOr(-838, 0x06AC, 873445) )
            Assert.Equal(0hffff,      BitXOr(0h, 0hFFFF) )
            Assert.Equal(0h88888888,  BitXOr(0h01234567, 0h89abcdef) )

            Assert.Equal(-2,          BitNot(0x01) )
            Assert.Equal(0h,          BitNot(0h) )
            Assert.Equal(0h7fff,      BitNot(0hffff, 7) )
            Assert.Equal(0h7ff8,      BitNot(0hffff, 7, 4) )

            Assert.Equal(11239297,    BitClear(0x00abff81, 15) )
            Assert.Equal(0h,          BitClear(0h) )
            Assert.Equal(0h0000,      BitClear(0hffff) )
            Assert.Equal(0hfeff,      BitClear(0hffff, 0) )
            Assert.Equal(0h00ff,      BitClear(0hffff, 0, 8) )

            Assert.Equal(-2136211583, BitSet(0x00abff81, 31) )
            Assert.Equal(0h,          BitSet(0h) )
            Assert.Equal(0hffff,      BitSet(0h0000) )
            Assert.Equal(0h0400,      BitSet(0h0000, 2) )
            Assert.Equal(0hfc03,      BitSet(0h0000, 2, 8) )

            Assert.Equal(536870911,   BitRShift(0xFFFFFFFFL, 3) )
            Assert.Equal(-8,          BitLShift(536870911, 3) )

            Assert.True(  BitTest(-1, 0) )
            Assert.False( BitTest(-2, 0) )
            Assert.False( BitTest(0hfffffffff7ffff, 35) )

		[Fact, Trait("Category", "Numeric")];
		METHOD BitTestsOutsideLongRange() AS VOID
            // Numbers are truncated and only their low 32 bits are used. Expected values come from VFP 9.
            LOCAL uMask := 0xFF000000 AS USUAL
            LOCAL uAll := 0xFFFFFFFF AS USUAL
            LOCAL uARGB := 4278222079.0 AS USUAL
            LOCAL uBig := 0x1FFFFFFFF AS USUAL
            LOCAL uNeg := -3000000000.0 AS USUAL
            LOCAL uHigh := 0x80000000 AS USUAL
            Assert.Equal(-16776961,   (INT) BitOr(uMask, 255) )
            Assert.Equal(255,         (INT) BitAnd(uAll, 0xFF) )
            Assert.Equal(255,         (INT) BitAnd(uARGB, 0xFF) )
            Assert.Equal(255,         (INT) BitAnd(uBig, 0xFF) )
            Assert.Equal(0,           (INT) BitAnd(uNeg, 0xFF) )
            Assert.Equal(16711935,    (INT) BitXor(0xFF00FF00, uAll) )
            Assert.Equal(3,           (INT) BitAnd(3.7, 7) )
            Assert.Equal(255,         BitRShift(uARGB, 24) )
            Assert.Equal(255,         BitRShift(-16777216, 24) )
            Assert.Equal(0,           (INT) BitNot(uAll) )
            Assert.True(  BitTest(uHigh, 31) )
            Assert.Equal(-2,          (INT) BitClear(uAll, 0) )


	END CLASS

END NAMESPACE
