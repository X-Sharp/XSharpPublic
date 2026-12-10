// TestNativeMethods.prg
// Tests for the native VFP methods exported as overrides (13_NATIVE_METHODS_EVENTS_PLAN, phase A)

USING System
USING Microsoft.VisualStudio.TestTools.UnitTesting
USING VFPXPorterLib

BEGIN NAMESPACE VFPXPorterTest

    [TestClass];
    CLASS TestNativeMethods

        [TestMethod];
        METHOD CustomVirtualMethods() AS VOID
            // XSharp.VFP.Custom calls Init() from its constructor and Destroy() from its destructor
            VAR methods := XPorterCtrlForm.GetRuntimeVirtualMethods( "Custom" )
            Assert.AreEqual( 3, methods:Count )
            Assert.IsTrue( methods:Contains( "init" ), "case-insensitive" )
            Assert.IsTrue( methods:Contains( "Destroy" ) )
            Assert.IsTrue( methods:Contains( "Error" ) )

        [TestMethod];
        METHOD OtherBaseClassesUnchanged() AS VOID
            // Forms, controls and ReportListener keep the vfp<Event> wiring until phases B and C
            FOREACH VAR baseClass IN <STRING>{ "form", "commandbutton", "reportlistener", "dataenvironment", "", NULL }
                Assert.AreEqual( 0, XPorterCtrlForm.GetRuntimeVirtualMethods( baseClass ):Count, baseClass )
            NEXT

    END CLASS

END NAMESPACE
