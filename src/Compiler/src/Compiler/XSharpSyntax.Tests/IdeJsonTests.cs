using System;
using System.IO;
using System.Collections.Generic;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    public class IdeJsonTests
    {
        private static readonly string BS = ((char)92).ToString();
        // path with backslash, quote, non-ASCII, < > & ', a control character, a tab and U+2028
        private static readonly string Tricky = "a" + BS + "b \"q\" ä<>&'" + (char)1 + (char)9 + (char)0x2028 + ".prg";
        private static readonly string TrickyJson = "\"path\": \"a" + BS + BS + "b " + BS + "\"q" + BS + "\" ä<>&'" + BS + "u0001" + BS + "t" + (char)0x2028 + ".prg\"";

        private static IdeSpan Span(int s) => new IdeSpan { StartLine = s, StartColumn = s + 1, EndLine = s + 2, EndColumn = s + 3, Start = s + 4, Stop = s + 5 };
        private static IdeToken Tok(string t, int s) => new IdeToken { Type = t, Start = s, Line = s / 10 };

        private static IdeFile Full()
        {
            var f = new IdeFile { Path = Tricky, Dialect = "VO", Crash = "boom\r\nline" };
            f.Entities.Add(new IdeEntity
            {
                Kind = "Method", Name = "Foo", ParentPath = "Outer/Inner", Namespace = "N", Modifiers = { "Public", "Static" },
                TypeName = "INT", BaseTypeName = "B", Interfaces = { "I1", "I2" }, TypeParameters = { "T" }, Constraints = { "WHERE T IS X" },
                CallingConvention = "Clipper", IsExtension = true, IsPartial = true, ClassType = "c", SubType = "s", Value = "v",
                Parameters = { new IdeParameter { Name = "p", TypeName = "t", ParamKind = "Ref", DefaultValue = "1", Span = Span(1) } },
                CustomAttributes = "[A]", SingleLine = true, XmlComments = "/// x", StartOfXmlComments = 7, SourceCode = "a\nb",
                BlockTokens = { Tok("IF", 5), Tok("ENDIF", 50) }, Span = Span(2)
            });
            f.Entities.Add(new IdeEntity { Kind = "Function", Name = "G" });
            f.Blocks.Add(new IdeBlock
            {
                Keyword = "DO WHILE", Token = Tok("DO", 1), Closed = true, CanJump = true,
                Children = { new IdeBlockChild { Keyword = "ELSE", Token = Tok("ELSE", 2) }, new IdeBlockChild { Keyword = "X" } }
            });
            f.Blocks.Add(new IdeBlock { Keyword = "IF" });
            f.LocalsByEntity["b|Function|G|0"] = new List<IdeLocal> { new IdeLocal { Name = "l", TypeName = "t", LocalKind = "Var", IsArray = true, Expression = "e", Span = Span(3) } };
            f.LocalsByEntity["a|Method|Foo|0"] = new List<IdeLocal>();
            f.Unsupported.Add(new IdeUnsupported { Construct = "C", Start = 1, Stop = 2 });
            return f;
        }

        private static string Write(IdeFile f)
        {
            var sw = new StringWriter();
            IdeJson.Write(f, sw);
            return sw.ToString();
        }

        [Fact]
        public void RoundTrip_AllFields()
        {
            string first = Write(Full());
            var back = IdeJsonReader.Read(new StringReader(first));
            string second = Write(back);
            Assert.Equal(first, second);
            Assert.Equal("Outer/Inner", back.Entities[0].ParentPath);
            Assert.Equal(2, back.Entities[0].BlockTokens.Count);
            Assert.Equal(Tricky, back.Path);
            Assert.Null(back.Entities[1].TypeName);
        }

        [Fact]
        public void Write_Format()
        {
            string s = Write(new IdeFile { Path = "p" });
            Assert.Equal("{\n  \"path\": \"p\",\n  \"entities\": [],\n  \"blocks\": [],\n  \"localsByEntity\": {},\n  \"unsupported\": []\n}\n", s);
            string full = Write(Full());
            Assert.DoesNotContain("\r", full);
            Assert.True(full.IndexOf("\"a|Method|Foo|0\"", StringComparison.Ordinal) < full.IndexOf("\"b|Function|G|0\"", StringComparison.Ordinal));
            Assert.Contains("\"a|Method|Foo|0\": []", full);
            Assert.Contains(TrickyJson, full);
        }

        [Fact]
        public void Read_SchemaSample()
        {
            string path = Path.Combine(AppContext.BaseDirectory, "IdeFixtures", "schema-sample.json");
            IdeFile f;
            using (var r = new StreamReader(path)) f = IdeJsonReader.Read(r);
            Assert.Equal("Foo", f.Entities[0].Name);
            Assert.Equal("Ref", f.Entities[0].Parameters[0].ParamKind);
            Assert.Equal("ELSE", f.Blocks[0].Children[0].Keyword);
            Assert.True(f.LocalsByEntity.ContainsKey("Outer/Inner|Method|Foo|0"));
            Assert.Equal("LinqQuery", f.Unsupported[0].Construct);
            // the sample is in canonical form, so writing it reproduces it
            Assert.Equal(File.ReadAllText(path), Write(f));
        }

        [Fact]
        public void Write_EmptyStringsSameAsNull()
        {
            var withNull = new IdeFile { Path = "p" };
            withNull.Entities.Add(new IdeEntity { Kind = "Function", Name = "F" });
            var withEmpty = new IdeFile { Path = "p", Dialect = "", Crash = "" };
            withEmpty.Entities.Add(new IdeEntity
            {
                Kind = "Function", Name = "F", ParentPath = "", Namespace = "", TypeName = "", BaseTypeName = "", CallingConvention = "",
                ClassType = "", SubType = "", Value = "", CustomAttributes = "", XmlComments = "", SourceCode = ""
            });
            string s = Write(withEmpty);
            Assert.Equal(Write(withNull), s);
            Assert.DoesNotContain("\"\"", s);
        }

        [Fact]
        public void Read_MinimalFile_ListsAreEmptyNotNull()
        {
            var f = IdeJsonReader.Read(new StringReader("{\"path\":\"p\"}"));
            Assert.Equal("p", f.Path);
            Assert.NotNull(f.Entities); Assert.Empty(f.Entities);
            Assert.NotNull(f.Blocks); Assert.Empty(f.Blocks);
            Assert.NotNull(f.LocalsByEntity); Assert.Empty(f.LocalsByEntity);
            Assert.NotNull(f.Unsupported); Assert.Empty(f.Unsupported);
            Assert.Null(f.Dialect);
        }
    }

    public class IdeKeysTests
    {
        [Fact]
        public void EntityKey_Format()
        {
            Assert.Equal("Outer/Inner|Method|Foo|1", IdeKeys.EntityKey(new IdeEntity { ParentPath = "Outer/Inner", Kind = "Method", Name = "Foo" }, 1));
            Assert.Equal("|Function|F|0", IdeKeys.EntityKey(new IdeEntity { Kind = "Function", Name = "F" }, 0));
        }
    }
}
