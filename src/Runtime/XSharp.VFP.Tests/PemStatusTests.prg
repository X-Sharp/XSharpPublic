// PemStatusTests.prg
// Tests for PEMSTATUS()

USING System
USING System.Collections.Generic
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests

    // Guinea pig classes
    CLASS PemBase INHERIT XSharp.VFP.Custom
        PUBLIC MyField AS INT
        PROTECTED ProtField AS INT
        PRIVATE HiddenField AS INT
        PROPERTY ReadOnlyProp AS STRING GET "x"
        EVENT MyEvent AS EventHandler

        VIRTUAL METHOD MyMethod() AS VOID
            // use the members, to avoid warnings
            SELF:HiddenField := SELF:ProtField + SELF:HiddenField
            MyEvent?.Invoke(SELF, EventArgs.Empty)
    END CLASS

    CLASS PemChild INHERIT PemBase
        PROPERTY ChildProp AS LONG AUTO

        OVERRIDE METHOD MyMethod() AS VOID
            SUPER:MyMethod()
    END CLASS

    CLASS PemStatusTests

        [Fact, Trait("Category", "PemStatus")];
        METHOD DefinedTest AS VOID
            VAR o := PemChild{}
            Assert.True( (LOGIC) PemStatus( o, "myfield", 5 ) )         // case insensitive
            Assert.True( (LOGIC) PemStatus( o, "ProtField", 5 ) )       // protected is defined
            Assert.False( (LOGIC) PemStatus( o, "HiddenField", 5 ) )    // hidden is not
            Assert.True( (LOGIC) PemStatus( o, "MyMethod", 5 ) )
            Assert.True( (LOGIC) PemStatus( o, "Name", 5 ) )            // native
            Assert.True( (LOGIC) PemStatus( o, "Init", 5 ) )            // native event
            Assert.False( (LOGIC) PemStatus( o, "NoSuchMember", 5 ) )
            Assert.False( (LOGIC) PemStatus( o, "", 5 ) )

        [Fact, Trait("Category", "PemStatus")];
        METHOD TypeTest AS VOID
            VAR o := PemChild{}
            Assert.Equal( "Property", (STRING) PemStatus( o, "MyField", 3 ) )
            Assert.Equal( "Property", (STRING) PemStatus( o, "ChildProp", 3 ) )
            Assert.Equal( "Method", (STRING) PemStatus( o, "MyMethod", 3 ) )
            Assert.Equal( "Event", (STRING) PemStatus( o, "MyEvent", 3 ) )
            Assert.Equal( "", (STRING) PemStatus( o, "NoSuchMember", 3 ) )

        [Fact, Trait("Category", "PemStatus")];
        METHOD ReadOnlyAndProtectedTest AS VOID
            VAR o := PemChild{}
            Assert.True( (LOGIC) PemStatus( o, "ReadOnlyProp", 1 ) )
            Assert.False( (LOGIC) PemStatus( o, "ChildProp", 1 ) )
            Assert.False( (LOGIC) PemStatus( o, "MyField", 1 ) )
            Assert.True( (LOGIC) PemStatus( o, "ProtField", 2 ) )
            Assert.False( (LOGIC) PemStatus( o, "MyField", 2 ) )

        [Fact, Trait("Category", "PemStatus")];
        METHOD UserDefinedAndInheritedTest AS VOID
            VAR o := PemChild{}
            Assert.True( (LOGIC) PemStatus( o, "MyField", 4 ) )
            Assert.True( (LOGIC) PemStatus( o, "MyMethod", 4 ) )
            Assert.False( (LOGIC) PemStatus( o, "Name", 4 ) )           // native property
            Assert.False( (LOGIC) PemStatus( o, "Init", 4 ) )           // native event, even if overridden
            Assert.True( (LOGIC) PemStatus( o, "MyField", 6 ) )         // declared in PemBase
            Assert.False( (LOGIC) PemStatus( o, "ChildProp", 6 ) )      // declared in PemChild
            Assert.False( (LOGIC) PemStatus( o, "Name", 6 ) )           // native
            Assert.False( (LOGIC) PemStatus( o, "MyField", 0 ) )        // changed: not tracked

        [Fact, Trait("Category", "PemStatus")];
        METHOD AddedMembersTest AS VOID
            VAR o := PemChild{}
            o:AddProperty( "Extra", 42 )
            Assert.True( (LOGIC) PemStatus( o, "extra", 5 ) )
            Assert.True( (LOGIC) PemStatus( o, "Extra", 4 ) )
            Assert.Equal( "Property", (STRING) PemStatus( o, "Extra", 3 ) )
            o:AddObject( "Child1", "XSharp.VFP.Custom" )
            Assert.True( (LOGIC) PemStatus( o, "Child1", 5 ) )
            Assert.Equal( "Object", (STRING) PemStatus( o, "Child1", 3 ) )

        [Fact, Trait("Category", "PemStatus")];
        METHOD ClassNameTest AS VOID
            Assert.True( (LOGIC) PemStatus( "PemChild", "ChildProp", 5 ) )
            Assert.True( (LOGIC) PemStatus( "XSharp.VFP.Tests.PemBase", "MyField", 5 ) )
            Assert.Equal( "Method", (STRING) PemStatus( "pemchild", "MyMethod", 3 ) )
            Assert.False( (LOGIC) PemStatus( "NoSuchClass", "MyField", 5 ) )

        [Fact, Trait("Category", "PemStatus")];
        METHOD InvalidAttributeTest AS VOID
            VAR o := PemChild{}
            LOCAL lThrown := FALSE AS LOGIC
            TRY
                PemStatus( o, "MyField", 7 )
            CATCH e AS ArgumentOutOfRangeException
                lThrown := e:ParamName == "nAttribute"
            END TRY
            Assert.True( lThrown )

    END CLASS
END NAMESPACE
