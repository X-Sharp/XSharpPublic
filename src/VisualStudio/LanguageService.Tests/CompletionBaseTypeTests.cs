//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using XSharpModel;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// The parent type of a member list (CompletionHelpers.ParentTypeOf). A class whose named base type is not found
    /// gets the System.Object members, as C# lists them on an error base type.
    /// </summary>
    public class CompletionBaseTypeTests
    {
        private readonly RenameFixture _f = new RenameFixture();
        private readonly List<string> _lookups = new List<string>();

        private IXTypeSymbol Find(string name)
        {
            _lookups.Add(name);
            return _f.FindType(name);
        }

        [Fact]
        public void MissingBase_OfAClass_FallsBackToObject()
        {
            var obj = _f.Type("System.Object");
            Assert.Same(obj, CompletionHelpers.ParentTypeOf(Kind.Class, "Custom", Find, out var baseType));
            Assert.Equal("Custom", baseType);
            Assert.Equal(new[] { "Custom", "System.Object" }, _lookups);
        }

        [Fact]
        public void FoundBase_IsKept()
        {
            _f.Type("System.Object");
            var custom = _f.Type("Custom");
            Assert.Same(custom, CompletionHelpers.ParentTypeOf(Kind.Class, "Custom", Find, out _));
            Assert.Equal(new[] { "Custom" }, _lookups);
        }

        [Fact]
        public void NoBase_ByKind()
        {
            var obj = _f.Type("System.Object");
            var en = _f.Type("System.Enum");
            Assert.Same(obj, CompletionHelpers.ParentTypeOf(Kind.Class, "", Find, out var classBase));
            Assert.Equal("System.Object", classBase);
            Assert.Same(en, CompletionHelpers.ParentTypeOf(Kind.Enum, null, Find, out var enumBase));
            Assert.Equal("System.Enum", enumBase);
        }

        [Fact]
        public void MissingBase_OfAnInterface_HasNoFallback()
        {
            _f.Type("System.Object");
            Assert.Null(CompletionHelpers.ParentTypeOf(Kind.Interface, "IMissing", Find, out _));
            Assert.Equal(new[] { "IMissing" }, _lookups);
        }

        [Fact]
        public void ObjectNotFound_IsLookedUpOnce()
        {
            Assert.Null(CompletionHelpers.ParentTypeOf(Kind.Class, "", Find, out _));
            Assert.Equal(new[] { "System.Object" }, _lookups);
        }
    }
}
