// TestNativeMethods.prg
// Tests for the native VFP methods exported as overrides (13_NATIVE_METHODS_EVENTS_PLAN, phases A and B)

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
        METHOD ReportListenerVirtualMethods() AS VOID
            // XSharp.VFP.UI.ReportListener inherits XSharp.VFP.Custom and declares the VFP events as virtual CLIPPER methods
            VAR methods := XPorterCtrlForm.GetRuntimeVirtualMethods( "ReportListener" )
            FOREACH VAR name IN <STRING>{ "Init", "Destroy", "Error", "LoadReport", "BeforeReport", "AfterReport", "BeforeBand", ;
                "AfterBand", "EvaluateContents", "AdjustObjectSize", "Render", "UnloadReport", "DoStatus" }
                Assert.IsTrue( methods:Contains( name ), name )
            NEXT
            Assert.AreEqual( "() AS USUAL CLIPPER", XPorterCtrlForm.GetRuntimeVirtualSignature( "reportlistener", "beforeband" ) )
            Assert.AreEqual( "() AS USUAL", XPorterCtrlForm.GetRuntimeVirtualSignature( "reportlistener", "Destroy" ) )
            Assert.IsNull( XPorterCtrlForm.GetRuntimeVirtualSignature( "custom", "BeforeReport" ), "only for ReportListener" )

        [TestMethod];
        METHOD ReportListenerNativeProperties() AS VOID
            // Native properties an exported class may override for its _access/_assign methods
            VAR props := XPorterCtrlForm.GetRuntimeNativeProperties( "reportlistener" )
            Assert.IsNotNull( props )
            Assert.AreEqual( "USUAL", props["quietmode"] )
            Assert.AreEqual( "LONG", props["PageNo"] )
            Assert.IsTrue( props:ContainsKey( "OutputType" ) )
            Assert.IsNull( XPorterCtrlForm.GetRuntimeNativeProperties( "custom" ) )

        [TestMethod];
        METHOD OtherBaseClassesUnchanged() AS VOID
            // Forms and controls keep the vfp<Event> wiring
            FOREACH VAR baseClass IN <STRING>{ "form", "commandbutton", "dataenvironment", "", NULL }
                Assert.AreEqual( 0, XPorterCtrlForm.GetRuntimeVirtualMethods( baseClass ):Count, baseClass )
            NEXT

    END CLASS

END NAMESPACE
