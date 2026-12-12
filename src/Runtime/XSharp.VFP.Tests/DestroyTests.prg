// DestroyTests.prg
// Tests for the call of Destroy() by the finalizer of XSharp.VFP.Custom

USING System
USING System.Runtime.CompilerServices
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests

    // Guinea pig class: its Destroy() records the call, then fails
    CLASS DestroyProbe INHERIT XSharp.VFP.Custom
        STATIC PUBLIC DestroyCount AS LONG

        OVERRIDE METHOD Destroy() AS USUAL
            System.Threading.Interlocked.Increment( REF DestroyCount )
            THROW Exception{ "Destroy failed" }
    END CLASS

    CLASS DestroyTests

        [MethodImpl(MethodImplOptions.NoInlining)];
        PRIVATE STATIC METHOD CreateAndForget( nCount AS LONG ) AS VOID
            FOR VAR i := 1 TO nCount
                VAR o := DestroyProbe{}
                o:Name := "probe" + i:ToString()
            NEXT

        [Fact, Trait("Category", "OOP")];
        METHOD DestroyIsCalledByTheFinalizer() AS VOID
            // An exception in Destroy() runs on the finalizer thread: it must not end the process
            DestroyProbe.DestroyCount := 0
            CreateAndForget( 3 )
            GC.Collect()
            GC.WaitForPendingFinalizers()
            GC.Collect()
            Assert.True( DestroyProbe.DestroyCount >= 1, "Destroy() was not called" )

    END CLASS

END NAMESPACE
