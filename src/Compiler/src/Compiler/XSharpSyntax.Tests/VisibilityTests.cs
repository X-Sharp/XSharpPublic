//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Linq;
using Xunit;

namespace XSharp.Syntax.Tests
{
    public class VisibilityTests
    {
        [Fact]
        public void NoPublicXSharpSyntaxTypes()
        {
            var asm = typeof(XSharp.Syntax.XsSyntaxTree).Assembly;
            var leaked = asm.GetExportedTypes().Where(t => t.Namespace != null && t.Namespace.StartsWith("XSharp.Syntax", StringComparison.Ordinal)).Select(t => t.FullName).ToList();
            Assert.Empty(leaked);
        }
    }
}
