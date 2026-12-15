USING System
USING System.Collections.Generic
USING System.Linq
USING System.Text
USING XUnit

BEGIN NAMESPACE XSharp.Core.Tests
[Collection("Runtime settings")];
CLASS CodeTests
    [Fact, Trait("Category", "String")];
    METHOD ChrAscTests() as void
        LOCAL i AS DWORD
        LOCAL cTemp AS STRING
        LOCAL nTemp AS DWORD
        VAR oldAnsi := SetAnsi()
        TRY
            FOREACH VAR ansi IN <LOGIC>{FALSE, TRUE}
                SetAnsi(ansi)
                FOR i := 1 UPTO 255
                    Assert.Equal(i, Asc(Chr(i)))
                NEXT
            NEXT
        FINALLY
            SetAnsi(oldAnsi)
        END TRY

        FOR i := 1 UPTO 0xFFFF
            cTemp := ChrW(i)
            nTemp := AscW(cTemp)
            Assert.Equal(i, nTemp)
        NEXT
        FOR i := 1 UPTO 255
            cTemp := ChrA(i)
            nTemp := AscA(cTemp)
            Assert.Equal(i, nTemp)
        NEXT


END CLASS
END NAMESPACE
