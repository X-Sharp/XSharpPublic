// ErrorFunctionsTests.prg
// MESSAGE() and ON(): VFP signatures; the runtime does not keep an error state or ON commands yet

USING System
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests

    CLASS ErrorFunctionsTests

        [Fact, Trait("Category", "ErrorFunctions")];
        METHOD MessageTest AS VOID
            Assert.Equal( "", Message() )
            Assert.Equal( "", Message( 1 ) )

        [Fact, Trait("Category", "ErrorFunctions")];
        METHOD OnTest AS VOID
            Assert.Equal( "", On( "ERROR" ) )
            Assert.Equal( "", On( "KEY", "F2" ) )
            Assert.Equal( "", AllTrim( On( "error" ) ) )

    END CLASS
END NAMESPACE
