// R939 - Numbers and macros in an #if expression
// - an unsigned number such as 4U had the value 0
// - the minus sign in front of a number was ignored
// - a macro such as __XSHARP__ gave a syntax error, a macro that is not defined too

#define USESMACRO __XSHARP__
#define MINUSFIVE -5

GLOBAL nWrong := 0 AS INT

FUNCTION Start() AS VOID
    LOCAL nOk := 0 AS INT
#if 4U + 1 == 5
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if 4U == 4
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if 4U > 3
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if 4U != 5U
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if 4U
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if 0x10U == 16
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if 4L + 1 == 5
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if - 5 < 0
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if -5 < 0
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if - 5 == 0 - 5
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if 1 - 5 < 0
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if - 5.5 < 0
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if - 5.5 == 0 - 5.5
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if 5.5M > 5
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if 5.5M + 1 == 6.5
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if -(2 + 3) == -5
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if +5 == 5
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if - -5 == 5
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if ~0 == -1
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if __XSHARP__
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if __DIALECT_CORE__
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if (__XSHARP__)
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if __XSHARP__ .AND. TRUE
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if __LINE__ > 5
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if .NOT. __DIALECT_VO__
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if .NOT. __VO1__
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if __VO2__ == FALSE
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if USESMACRO
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if .NOT. NOTDEFINED
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if MINUSFIVE < 0
    nOk += 1
#else
    Wrong(__LINE__)
#endif
#if 4U == 5
    Wrong(__LINE__)
#else
    nOk += 1
#endif
#if 0U
    Wrong(__LINE__)
#else
    nOk += 1
#endif
#if 4U == 5U
    Wrong(__LINE__)
#else
    nOk += 1
#endif
#if - 5 == 5
    Wrong(__LINE__)
#else
    nOk += 1
#endif
#if - 5.5 == 5
    Wrong(__LINE__)
#else
    nOk += 1
#endif
#if __DIALECT_VO__
    Wrong(__LINE__)
#else
    nOk += 1
#endif
#if __VO1__
    Wrong(__LINE__)
#else
    nOk += 1
#endif
#if .NOT. __XSHARP__
    Wrong(__LINE__)
#else
    nOk += 1
#endif
#if NOTDEFINED
    Wrong(__LINE__)
#else
    nOk += 1
#endif
    xAssert(nWrong == 0)
    xAssert(nOk == 39)
    RETURN

FUNCTION Wrong(nLine AS INT) AS VOID
    ? "Wrong result of the #if before line", nLine
    nWrong += 1
    RETURN

PROC xAssert(l AS LOGIC) AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
    RETURN
