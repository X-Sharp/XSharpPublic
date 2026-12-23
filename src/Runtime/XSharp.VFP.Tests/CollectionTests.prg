//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//


using System
using System.Collections.Generic
using XUnit

// The expected values were checked against Visual FoxPro 9
begin namespace XSharp.VFP.Tests
    class CollectionTests
        static constructor
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
        end constructor

        static method Keyed() as XSharp.VFP.Collection
            var oColl := XSharp.VFP.Collection{}
            oColl:Add("vB", "kB")
            oColl:Add("vA", "kA")
            oColl:Add("vC", "kC")
            return oColl

        static method EachOf(oColl as XSharp.VFP.Collection) as string
            var cResult := ""
            foreach var oItem in oColl
                cResult += (string) oItem + ","
            next
            return cResult

        [Fact, Trait("Category", "Collection")];
        method KeyedItemsKeepTheirOrder as void
            var oColl := Keyed()
            Assert.Equal(3, oColl:Count)
            // by position, in the order they were added (not sorted on the key)
            Assert.Equal("vB", (string) oColl:Item(1))
            Assert.Equal("vA", (string) oColl:Item(2))
            Assert.Equal("vC", (string) oColl:Item(3))
            Assert.Equal("vA", (string) oColl:Item("kA"))
            Assert.Equal("vB,vA,vC,", EachOf(oColl))
        end method

        [Fact, Trait("Category", "Collection")];
        method KeysAreCaseSensitiveAndMustExist as void
            var oColl := Keyed()
            Assert.ThrowsAny<Exception>( { => oColl:Item("ka") })
            Assert.ThrowsAny<Exception>( { => oColl:Item(9) })
            Assert.ThrowsAny<Exception>( { => oColl:Item(0) })
            Assert.ThrowsAny<Exception>( { => oColl:Add("vB2", "kB") })     // duplicate key
            Assert.ThrowsAny<Exception>( { => oColl:Add("vNoKey") })        // key required
        end method

        [Fact, Trait("Category", "Collection")];
        method KeySortOnlyChangesForEach as void
            var oColl := Keyed()
            oColl:KeySort := 1
            Assert.Equal("vC,vA,vB,", EachOf(oColl))
            Assert.Equal("vB", (string) oColl:Item(1))
            oColl:KeySort := 2
            Assert.Equal("vA,vB,vC,", EachOf(oColl))
            Assert.Equal("vB", (string) oColl:Item(1))
            oColl:KeySort := 3
            Assert.Equal("vC,vB,vA,", EachOf(oColl))
            Assert.Equal("vB", (string) oColl:Item(1))
        end method

        [Fact, Trait("Category", "Collection")];
        method AddBeforeAndAfterIndexOrKey as void
            var oColl := Keyed()
            oColl:Add("vD", "kD", 2)
            Assert.Equal("vB,vD,vA,vC,", EachOf(oColl))
            oColl:Add("vE", "kE", "kA")
            Assert.Equal("vB,vD,vE,vA,vC,", EachOf(oColl))
            oColl:Add("vF", "kF", NIL, "kB")
            Assert.Equal("vB,vF,vD,vE,vA,vC,", EachOf(oColl))
            oColl:Add("vG", "kG", NIL, 1)
            Assert.Equal("vB,vG,vF,vD,vE,vA,vC,", EachOf(oColl))
            Assert.ThrowsAny<Exception>( { => oColl:Add("vH", "kH", 99) })
            Assert.ThrowsAny<Exception>( { => oColl:Add("vH", "kH", 1, 1) })
        end method

        [Fact, Trait("Category", "Collection")];
        method RemoveByIndexKeyAndAll as void
            var oColl := Keyed()
            Assert.True(oColl:Remove(2))
            Assert.Equal("vB,vC,", EachOf(oColl))
            Assert.True(oColl:Remove("kC"))
            Assert.Equal("vB,", EachOf(oColl))
            Assert.ThrowsAny<Exception>( { => oColl:Remove("kX") })
            Assert.ThrowsAny<Exception>( { => oColl:Remove(0) })
            Assert.True(oColl:Remove(-1))
            Assert.Equal(0, oColl:Count)
            // empty again: may be used without keys now
            oColl:Add("noKeyNow")
            Assert.Equal(1, oColl:Count)
        end method

        [Fact, Trait("Category", "Collection")];
        method GetKeyByIndexOrKey as void
            var oColl := Keyed()
            Assert.Equal("kB", (string) oColl:GetKey(1))
            Assert.Equal(3, (int) oColl:GetKey("kC"))
            Assert.Equal(0, (int) oColl:GetKey("kX"))
            Assert.Equal("", (string) oColl:GetKey(5))
            var oEmpty := XSharp.VFP.Collection{}
            Assert.Equal(0, (int) oEmpty:GetKey("x"))
            Assert.Equal("", (string) oEmpty:GetKey(1))
        end method

        [Fact, Trait("Category", "Collection")];
        method CollectionWithoutKeys as void
            var oColl := XSharp.VFP.Collection{}
            oColl:Add("u1")
            oColl:Add("u2")
            oColl:Add("u0", "", 1)
            Assert.Equal("u0,u1,u2,", EachOf(oColl))
            Assert.Equal("", (string) oColl:GetKey(1))
            Assert.ThrowsAny<Exception>( { => oColl:Item("x") })
            Assert.ThrowsAny<Exception>( { => oColl:Add("x", "kx") })
            oColl:KeySort := 1
            Assert.Equal("u2,u1,u0,", EachOf(oColl))
            oColl:KeySort := 2
            Assert.Equal("u0,u1,u2,", EachOf(oColl))
            oColl:KeySort := 3
            Assert.Equal("u2,u1,u0,", EachOf(oColl))
            Assert.True(oColl:Remove(1))
            Assert.Equal(2, oColl:Count)
            Assert.Equal("u1", (string) oColl:Item(1))
        end method

        [Fact, Trait("Category", "Collection")];
        method NumericValuesAndLateBoundIndex as void
            var oColl := XSharp.VFP.Collection{}
            oColl:Add(10, "n1")
            oColl:Add(20, "n2")
            Assert.Equal(20, (int) oColl:Item("n2"))
            Assert.Equal(20, (int) oColl:Item(2))
            Assert.Equal(10, (int) oColl:Item(1.0))
        end method
    end class
end namespace
