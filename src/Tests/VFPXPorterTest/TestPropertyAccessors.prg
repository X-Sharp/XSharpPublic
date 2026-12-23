// TestPropertyAccessors.prg
// Tests for user-defined VFP properties exported as X# properties with their _access/_assign methods

USING System
USING System.Collections.Generic
USING Microsoft.VisualStudio.TestTools.UnitTesting
USING VFPXPorterLib

BEGIN NAMESPACE VFPXPorterTest

    [TestClass];
    CLASS TestPropertyAccessors

        [TestMethod];
        METHOD SplitAndRename() AS VOID
            Assert.IsTrue( PropertyAccessors.SplitAccessorName( "AppName_Assign", OUT VAR propName, OUT VAR isAssign ) )
            Assert.AreEqual( "AppName", propName )
            Assert.IsTrue( isAssign )
            Assert.IsTrue( PropertyAccessors.SplitAccessorName( "gdippoint_access", OUT propName, OUT isAssign ) )
            Assert.AreEqual( "gdippoint", propName )
            Assert.IsFalse( isAssign )
            Assert.IsFalse( PropertyAccessors.SplitAccessorName( "_assign", OUT propName, OUT isAssign ), "no property name" )
            Assert.IsFalse( PropertyAccessors.SplitAccessorName( "Refresh", OUT propName, OUT isAssign ) )
            Assert.AreEqual( "appname_vfpassign", PropertyAccessors.RenamedAccessor( "appname_assign" ) )
            Assert.AreEqual( "appname_vfpaccess", PropertyAccessors.RenamedAccessor( "appname_ACCESS" ) )
            Assert.IsNull( PropertyAccessors.RenamedAccessor( "Init" ) )

        [TestMethod];
        METHOD CollectAccessors() AS VOID
            VAR accessors := PropertyAccessors.CollectAccessors( <STRING>{ "a_access", "A_Assign", "b_assign", "Init", "c_access" } )
            Assert.AreEqual( 3, accessors:Count )
            Assert.AreEqual( 3, accessors["a"], "access + assign" )
            Assert.AreEqual( 2, accessors["B"], "assign only" )
            Assert.AreEqual( 1, accessors["c"], "access only" )

        [TestMethod];
        METHOD Declarations() AS VOID
            Assert.AreEqual( "PROTECTED __n AS LONG" + Environment.NewLine + "Public PROPERTY n AS LONG GET SELF:__n SET SELF:__n := value // help", ;
                PropertyAccessors.PropertyDeclaration( "Public", "n", "LONG", FALSE, FALSE, "help" ) )
            Assert.AreEqual( "PROTECTED __n AS USUAL" + Environment.NewLine + "Protected PROPERTY n AS USUAL GET SELF:n_vfpaccess() SET SELF:n_vfpassign( value )", ;
                PropertyAccessors.PropertyDeclaration( "Protected", "n", "USUAL", TRUE, TRUE, NULL ) )
            Assert.AreEqual( "Public PROPERTY q AS USUAL GET SUPER:q SET SELF:q_vfpassign( value )", ;
                PropertyAccessors.OverrideDeclaration( "Public", "q", "USUAL", FALSE, TRUE ) )
            Assert.AreEqual( "Public PROPERTY q AS USUAL GET SELF:q_vfpaccess() SET SUPER:q := value", ;
                PropertyAccessors.OverrideDeclaration( "Public", "q", "USUAL", TRUE, FALSE ) )

        [TestMethod];
        METHOD ArrayPropertyIsFoxArray() AS VOID
            // VFP array property: a USUAL holding a FoxArray (DIMENSION this.Prop[n] and ALEN() need it)
            Assert.AreEqual( "__FoxArray{1, 0}", UserDefinition.FoxArrayCreation( "[1,0]" ) )
            Assert.AreEqual( "__FoxArray{3, 0}", UserDefinition.FoxArrayCreation( "[3]" ) )
            Assert.AreEqual( "__FoxArray{2, 6}", UserDefinition.FoxArrayCreation( "(2, 6)" ) )
            Assert.AreEqual( "__FoxArray{1, 0}", UserDefinition.FoxArrayCreation( "" ) )
            VAR userDef := UserDefinition{ "^aimagecopies[1,6] Collection of values" }
            Assert.AreEqual( UserDefinition.ItemKind.FieldArray, userDef:Kind )
            Assert.AreEqual( "Public aimagecopies := __FoxArray{1, 6} AS USUAL // Collection of values", userDef:Declaration )

        [TestMethod];
        METHOD RedirectToStorage() AS VOID
            // Inside AppName_assign, This.AppName is the storage (no recursion)
            Assert.AreEqual( "	SELF:__AppName = m.vNewVal", PropertyAccessors.RedirectToStorage( "	thisObject.AppName = m.vNewVal", "AppName" ) )
            Assert.AreEqual( "RETURN SELF:__appname", PropertyAccessors.RedirectToStorage( "RETURN This.AppName", "appname" ) )
            Assert.AreEqual( "x = this:appname2", PropertyAccessors.RedirectToStorage( "x = this:appname2", "appname" ), "other property" )
            Assert.AreEqual( "thisObject.appname()", PropertyAccessors.RedirectToStorage( "thisObject.appname()", "appname" ), "method call" )
            Assert.AreEqual( "m.appname = 1", PropertyAccessors.RedirectToStorage( "m.appname = 1", "appname" ), "not This" )

        [TestMethod];
        METHOD RedirectDefaults() AS VOID
            // VFP does not call _assign for class defaults: they go to the storage
            VAR stored := HashSet<STRING>{ <STRING>{ "appname", "quietmode" }, StringComparer.OrdinalIgnoreCase }
            VAR code := "SELF:Name := " + e"\"x\"" + Environment.NewLine + ;
                "	SELF:AppName := 'a'" + Environment.NewLine + ;
                "SELF:quietmode := .T." + Environment.NewLine + ;
                "SELF:Command1:appname := 2" + Environment.NewLine
            VAR expected := "SELF:Name := " + e"\"x\"" + Environment.NewLine + ;
                "	SELF:__AppName := 'a'" + Environment.NewLine + ;
                "SELF:__quietmode := .T." + Environment.NewLine + ;
                "SELF:Command1:appname := 2" + Environment.NewLine
            Assert.AreEqual( expected, PropertyAccessors.RedirectDefaults( code, stored ) )
            Assert.AreEqual( code, PropertyAccessors.RedirectDefaults( code, HashSet<STRING>{} ) )

        [TestMethod];
        METHOD VfpValueToLiteral() AS VOID
            // VFP stores property defaults as text: anything not a number/logical/date/expression is a string
            Assert.AreEqual( e"\"GDI+ FFC Library\"", PropertyAccessors.VfpValueToLiteral( "GDI+ FFC Library" ) )
            Assert.AreEqual( e"\"\"", PropertyAccessors.VfpValueToLiteral( "Nil" ), "empty value" )
            Assert.AreEqual( e"\"\"", PropertyAccessors.VfpValueToLiteral( "  " ) )
            FOREACH VAR kept IN <STRING>{ ".T.", ".f.", ".NULL.", "-16777216", "3.5", "0x1F", "('')", "(inlist(_VFP.StartMode,0,4))", "{^2026-01-01}" }
                Assert.AreEqual( kept, PropertyAccessors.VfpValueToLiteral( kept ), kept )
            NEXT
            // Already a VFP string literal: kept (ThermCaption = [m.cMessage + ...] is used with EVALUATE())
            FOREACH VAR literal IN <STRING>{ "[m.cMessage + " + e"\" \"" + "]", e"\"abc\"", "'abc'" }
                Assert.AreEqual( literal, PropertyAccessors.VfpValueToLiteral( literal ), literal )
            NEXT
            Assert.AreEqual( e"\"[a] + [b]\"", PropertyAccessors.VfpValueToLiteral( "[a] + [b]" ), "not one literal" )
            Assert.AreEqual( e"'say \"hi\"'", PropertyAccessors.VfpValueToLiteral( e"say \"hi\"" ) )
            Assert.AreEqual( e"e\"it's \\\"x\\\"\"", PropertyAccessors.VfpValueToLiteral( e"it's \"x\"" ) )
            Assert.AreEqual( e"e\"C:\\\\temp\"", PropertyAccessors.VfpValueToLiteral( "C:\temp" ) )

    END CLASS

END NAMESPACE
