//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//


using System
using XUnit

begin namespace XSharp.VFP.Tests
    class OOPTests
        static constructor
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
        end constructor

        [Fact, Trait("Category", "OOP")];
        method NumericPropertyIsUsableInArithmetic as void
            local oCircle := Circle{} as Circle
            oCircle:Ratio := 5
            Assert.Equal(31.4, (real8)oCircle:Perimeter(), 2)
        end method

        [Fact, Trait("Category", "OOP")];
        method NumericPropertyRoundTripsThroughLateBoundAccess as void
            local oCircle := Circle{} as Usual
            oCircle:Ratio := 5
            Assert.Equal(10, (int)(oCircle:Ratio * 2))
        end method

        [Fact, Trait("Category", "OOP")];
        method NoDefaultSetsFlagUntilChecked as void
            local oTester := NoDefaultTester{} as NoDefaultTester
            Assert.False(oTester:CheckNoDefault())
            oTester:Render()
            Assert.True(oTester:CheckNoDefault())
            // The check resets the flag
            Assert.False(oTester:CheckNoDefault())
        end method

        // STORE uValue TO (cName) is compiled to __FoxStoreTo(cName, uValue): the name is evaluated at run time,
        // with access to the caller's THIS and LOCALs, like in VFP
        [Fact, Trait("Category", "OOP")];
        method StoreToNameExpression as void
            local oTester := StoreToTester{} as StoreToTester
            Assert.Equal(3, (int) oTester:StoreToThis("nVal", 3))
            local lnLocal := 1 as usual
            __FoxStoreTo("lnLocal", 5)
            Assert.Equal(5, (int) lnLocal)
            __FoxStoreTo("m.lnLocal", 6)
            Assert.Equal(6, (int) lnLocal)
            local loObj := oTester as usual
            Assert.NotNull(loObj)          // used by name only, in __FoxStoreTo
            __FoxStoreTo("loObj.nVal", 7)
            Assert.Equal(7, (int) oTester:nVal)
            __FoxStoreTo("loObj.oChild.nVal", 8)
            Assert.Equal(8, (int) oTester:oChild:nVal)
            Assert.ThrowsAny<Exception>( { => __FoxStoreTo("loObj.nNoSuch", 9) })
        end method

        // oObj.Name(n) on a property added at run time (ADDPROPERTY), as in VFP:
        // a Collection gives Item(n), an array gives its element
        [Fact, Trait("Category", "OOP")];
        method DynamicPropertyCalledWithIndex as void
            local oTester := DynPropTester{} as DynPropTester
            oTester:Fill()
            // typed receiver: compiled to a late-bound call that ends in NoMethod()
            Assert.Equal("second", (string) oTester:TypedItem(2))
            Assert.Equal("arr2", (string) oTester:TypedArray(2))
            // late-bound receiver: compiled to __IVarGetOrSend()
            local oLate := oTester as usual
            Assert.Equal("second", (string) oLate.oItems(2))
            Assert.Equal("first", (string) oLate.oKeys("k1"))
            Assert.Equal("arr2", (string) oLate.aValues(2))
            // a property that is neither an array nor an object cannot be indexed
            Assert.ThrowsAny<Exception>( { => oLate.nScalar(1) })
            // a method that does not exist still fails
            Assert.ThrowsAny<Exception>( { => oTester:TypedNoSuch() })
            Assert.ThrowsAny<Exception>( { => oLate.NoSuch(1) })
        end method

        // oObj.Method(uArg) and oObj.Method[uArg] on a late-bound object: the arguments can have any type
        [Fact, Trait("Category", "OOP")];
        method LateBoundCallArgumentTypes as void
            local oCol := XSharp.VFP.Collection{} as XSharp.VFP.Collection
            oCol:Add("first", "k1")
            oCol:Add("second", "k2")
            local uCol := oCol as usual
            Assert.Equal("second", (string) __IVarGetOrSend(uCol, "Item", (usual) "k2"))
            Assert.Equal("second", (string) __IVarGetOrSend(uCol, "Item", (usual) 2))
            Assert.Equal("second", (string) __IVarGetOrSend(uCol, "Item", 2))
            local uTester := ArgumentTypeTester{} as usual
            Assert.True(__IVarGetOrSend(uTester, "One", (usual) 2.5) == 2.5)
            Assert.Equal("1-z", (string) __IVarGetOrSend(uTester, "Two", (usual) 1, (usual) "z"))
            Assert.Equal(6, (long) __IVarGetOrSend(uTester, "Three", (usual) 1, (usual) 2, (usual) 3))
            // a property with a .NET collection
            Assert.Equal("one", (string) __IVarGetOrSend(uTester, "Names", (usual) "n1"))
        end method

        // The expected values come from VFP 9
        [Theory, Trait("Category", "OOP")];
        [InlineData("Custom",       "Custom",       "Custom",       "")];
        [InlineData("NamesChild",   "Nameschild",   "Custom",       "Custom")];
        [InlineData("NamesGrandChild", "Namesgrandchild", "Custom", "Nameschild")];
        [InlineData("CusTom",       "Custom",       "Custom",       "")];
        [InlineData("NAMESCHILD",   "Nameschild",   "Custom",       "Custom")];
        [InlineData("Names_Child2nd", "Names_child2nd", "Custom",   "Custom")];
        [InlineData("_namesChild",  "_nameschild",  "Custom",       "Custom")];
        [InlineData("Collection",   "Collection",   "Collection",   "")];
        [InlineData("NamesCollection", "Namescollection", "Collection", "Collection")];
        method ClassNameProperties(cCreate as string, cName as string, cBaseClass as string, cParentClass as string) as void
            local uObject as usual
            uObject := CreateObject(cCreate)
            Assert.Equal(cName, (string) uObject.Class)
            Assert.Equal(cName, (string) uObject.Name)
            Assert.Equal(cBaseClass, (string) uObject.BaseClass)
            Assert.Equal(cParentClass, (string) uObject.ParentClass)
            Assert.Equal("", (string) uObject.Comment)
            // The class library is only filled for a class that is not a base class
            Assert.Equal(cParentClass == "", (string) uObject.ClassLibrary == "")
        end method

        [Fact, Trait("Category", "OOP")];
        method CustomDefaultValues as void
            local uObject as usual
            uObject := CreateObject("Custom")
            Assert.Equal(17, (long) uObject.Height)
            Assert.Equal(100, (long) uObject.Width)
            Assert.Equal(0, (long) uObject.Top)
            // a name given in the class or in AddObject() wins
            Assert.Equal("given", (string) CreateObject("NamesGiven").Name)
            uObject.AddObject("oChild", "NamesChild")
            Assert.Equal("OCHILD", (string) uObject.oChild.Name)
            Assert.Equal("Nameschild", (string) uObject.oChild.Class)
        end method
    end class

    class NamesChild inherit Custom
    end class
    class NamesGrandChild inherit NamesChild
    end class
    class Names_Child2nd inherit Custom
    end class
    class _namesChild inherit Custom
    end class
    class NamesCollection inherit XSharp.VFP.Collection
    end class
    define class NamesGiven as Custom
        Name = "given"
    enddefine

    class StoreToTester inherit Custom
        public nVal := 0 as usual
        public oChild as usual
        constructor()
            super()
            oChild := CreateObject("Custom")
            oChild:AddProperty("nVal", 0)
            return

        method StoreToThis(cName as string, uValue as usual) as usual
            __FoxStoreTo("THIS." + cName, uValue)
            return self:nVal
    end class

    class DynPropTester inherit Custom
        method Fill() as void
            local oItems, oKeys as usual
            oItems := CreateObject("Collection")
            oItems.Add("first")
            oItems.Add("second")
            self:AddProperty("oItems", oItems)
            oKeys := CreateObject("Collection")
            oKeys.Add("first", "k1")
            oKeys.Add("second", "k2")
            self:AddProperty("oKeys", oKeys)
            local aValues[3]
            aValues[2] := "arr2"
            self:AddProperty("aValues", aValues)
            self:AddProperty("nScalar", 5)
            return

        // As exported from VFP: thisObject.oItems(n) on a typed receiver
        method TypedItem(n as long) as usual
            var thisObject := self
            return thisObject.oItems(n)

        method TypedArray(n as long) as usual
            return this.aValues(n)

        method TypedNoSuch() as usual
            return this.NoSuch(1)
    end class

    class ArgumentTypeTester
        public Names := System.Collections.Generic.Dictionary<string, string>{} as System.Collections.Generic.Dictionary<string, string>
        constructor()
            self:Names:Add("n1", "one")
            return
        method One(uValue as usual) as usual
            return uValue
        method Two(uValue1 as usual, uValue2 as usual) as string
            return AsString(uValue1) + "-" + AsString(uValue2)
        method Three(n1 as long, n2 as long, n3 as long) as long
            return n1 + n2 + n3
    end class

    class NoDefaultTester inherit Custom
        // As exported from VFP: NODEFAULT without SELF
        method Render() as void
            NODEFAULT()
            return

        method CheckNoDefault() as logic
            return self:__CheckNoDefault()
    end class

    define class Circle as Custom
        ratio = 0

        procedure Perimeter()
            return 2 * 3.14 * this.ratio
        endproc
    enddefine
end namespace
