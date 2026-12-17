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
