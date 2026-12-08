//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using XSharp.Syntax.Diff;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    public class IdeLookupTests
    {
        private static IdeFile Sample()
        {
            var f = new IdeFile { Path = "corpus/x/a.prg" };
            f.Entities.Add(new IdeEntity { ParentPath = "C", Kind = "Method", Name = "Foo", Span = new IdeSpan { StartLine = 1 } });
            f.Entities.Add(new IdeEntity { ParentPath = "C", Kind = "Method", Name = "Foo", Span = new IdeSpan { StartLine = 5 } });
            f.Blocks.Add(new IdeBlock { Keyword = "IF", Token = new IdeToken { Start = 100, Line = 2 } });
            f.Blocks.Add(new IdeBlock { Keyword = "IF", Token = new IdeToken { Start = 100, Line = 7 } });
            f.LocalsByEntity["C|Method|Foo|1"] = new System.Collections.Generic.List<IdeLocal>
            {
                new IdeLocal { Name = "x", Span = new IdeSpan { StartLine = 6 } },
                new IdeLocal { Name = "y", Span = new IdeSpan { StartLine = 7 } },
                new IdeLocal { Name = "x", Span = new IdeSpan { StartLine = 8 } },
            };
            return f;
        }

        [Fact]
        public void IdeLookup_Entity_ByOccurrence()
        {
            var f = Sample();
            Assert.Same(f.Entities[0], IdeLookup.Entity(f, "C|Method|Foo|0"));
            Assert.Same(f.Entities[1], IdeLookup.Entity(f, "C|Method|Foo|1"));
            Assert.Null(IdeLookup.Entity(f, "C|Method|Foo|2"));
        }

        [Fact]
        public void IdeLookup_Block_WithAndWithoutOccurrence()
        {
            var f = Sample();
            Assert.Same(f.Blocks[0], IdeLookup.Block(f, "block|100"));
            Assert.Same(f.Blocks[0], IdeLookup.Block(f, "block|100|0"));
            Assert.Same(f.Blocks[1], IdeLookup.Block(f, "block|100|1"));
            Assert.Null(IdeLookup.Block(f, "block|100|2"));
            Assert.Null(IdeLookup.Block(f, "block|abc"));
        }

        [Fact]
        public void IdeLookup_Local_ByNameAndOccurrence()
        {
            var f = Sample();
            Assert.Same(f.LocalsByEntity["C|Method|Foo|1"][0], IdeLookup.Local(f, "C|Method|Foo|1|local|x|0"));
            Assert.Same(f.LocalsByEntity["C|Method|Foo|1"][2], IdeLookup.Local(f, "C|Method|Foo|1|local|x|1"));
            Assert.Same(f.LocalsByEntity["C|Method|Foo|1"][1], IdeLookup.Local(f, "C|Method|Foo|1|local|y|0"));
            Assert.Null(IdeLookup.Local(f, "C|Method|Foo|1|local|x|2"));
            Assert.Null(IdeLookup.Local(f, "C|Method|Foo|0|local|x|0"));
        }

        [Fact]
        public void IdeLookup_NullKey_IsNull()
        {
            var f = Sample();
            Assert.Null(IdeLookup.Entity(f, null));
            Assert.Null(IdeLookup.Block(f, null));
            Assert.Null(IdeLookup.Local(f, null));
        }

        [Fact]
        public void IdeLookup_EntityKeyOf_Locals_IsFirstFourParts()
        {
            Assert.Equal("C|Method|Foo|1", IdeLookup.EntityKeyOf(new IdeDiff { Area = IdeArea.Locals, Key = "C|Method|Foo|1|local|x|0" }));
            Assert.Equal("C|Method|Foo|1", IdeLookup.EntityKeyOf(new IdeDiff { Area = IdeArea.Entities, Key = "C|Method|Foo|1" }));
            Assert.Null(IdeLookup.EntityKeyOf(new IdeDiff { Area = IdeArea.Blocks, Key = "block|100" }));
            Assert.Equal("Method", IdeLookup.KindOf(new IdeDiff { Area = IdeArea.Entities, Key = "C|Method|Foo|1" }));
            Assert.Null(IdeLookup.KindOf(new IdeDiff { Area = IdeArea.Blocks, Key = "block|100" }));
        }
    }
}
