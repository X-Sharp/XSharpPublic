using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Text;

namespace XSharp.Syntax.Ide
{
    /// <summary>
    /// Deterministic JSON for <see cref="IdeFile"/>. The writer is hand-written so that its output can be reproduced
    /// byte for byte by a second writer; the exact rules are in ide-schema.md. The reader is IdeJsonReader
    /// (XSharpSyntax.Shared), outside this assembly, so that the VS integration does not load System.Text.Json.
    /// </summary>
    public static class IdeJson
    {
        public static void Write(IdeFile f, TextWriter w)
        {
            Write(f, w, false);
        }

        /// <summary>
        /// <paramref name="markEmpty"/>: an empty string member is written as <c>""</c> instead of being left out like null, so that
        /// the text tells null from empty. Not the schema's output: only for FragmentBuilder.Verify (review M-7).
        /// </summary>
        internal static void Write(IdeFile f, TextWriter w, bool markEmpty)
        {
            var sb = new StringBuilder(4096);
            new Emitter(sb, markEmpty).File(f);
            sb.Append('\n');
            w.Write(sb.ToString());
        }

        private sealed class Emitter
        {
            private readonly StringBuilder sb;
            private readonly bool markEmpty;
            private int indent;
            private bool first;     // no member written yet in the current object

            public Emitter(StringBuilder sb, bool markEmpty) { this.sb = sb; this.markEmpty = markEmpty; }

            private void NewLine() { sb.Append('\n'); sb.Append(' ', indent * 2); }

            private void Object(Action body)
            {
                bool saved = first;
                sb.Append('{'); indent++; first = true;
                body();
                indent--;
                if (!first) NewLine();
                sb.Append('}');
                first = saved;
            }

            private void Name(string name)
            {
                if (!first) sb.Append(',');
                first = false;
                NewLine();
                Str(name);
                sb.Append(": ");
            }

            private void Str(string s)
            {
                sb.Append('"');
                foreach (char c in s)
                {
                    switch (c)
                    {
                        case '"': sb.Append("\\\""); break;
                        case '\\': sb.Append("\\\\"); break;
                        case '\b': sb.Append("\\b"); break;
                        case '\f': sb.Append("\\f"); break;
                        case '\n': sb.Append("\\n"); break;
                        case '\r': sb.Append("\\r"); break;
                        case '\t': sb.Append("\\t"); break;
                        default:
                            if (c < 0x20) sb.Append("\\u").Append(((int)c).ToString("x4", CultureInfo.InvariantCulture));
                            else sb.Append(c);
                            break;
                    }
                }
                sb.Append('"');
            }

            private void S(string name, string v) { if (!string.IsNullOrEmpty(v) || (markEmpty && v != null)) { Name(name); Str(v); } }
            private void I(string name, int v) { Name(name); sb.Append(v.ToString(CultureInfo.InvariantCulture)); }
            private void B(string name, bool v) { Name(name); sb.Append(v ? "true" : "false"); }

            private void Array<T>(List<T> items, Action<T> item)
            {
                if (items == null || items.Count == 0) { sb.Append("[]"); return; }
                sb.Append('['); indent++;
                bool firstItem = true;
                foreach (var x in items)
                {
                    if (!firstItem) sb.Append(',');
                    firstItem = false;
                    NewLine();
                    item(x);
                }
                indent--; NewLine(); sb.Append(']');
            }

            private void List<T>(string name, List<T> items, Action<T> item) { Name(name); Array(items, item); }
            private void Strings(string name, List<string> items) { List(name, items, Str); }

            public void File(IdeFile f)
            {
                Object(() =>
                {
                    S("path", f.Path);
                    S("dialect", f.Dialect);
                    S("crash", f.Crash);
                    List("entities", f.Entities, Entity);
                    List("blocks", f.Blocks, Block);
                    Name("localsByEntity");
                    var d = f.LocalsByEntity;
                    if (d == null || d.Count == 0) sb.Append("{}");
                    else
                    {
                        var keys = new List<string>(d.Keys);
                        keys.Sort(StringComparer.Ordinal);
                        Object(() =>
                        {
                            foreach (var k in keys) { Name(k); Array(d[k], Local); }
                        });
                    }
                    List("unsupported", f.Unsupported, Unsupported);
                });
            }

            private void Span(string name, IdeSpan s)
            {
                if (s == null) return;
                Name(name);
                Object(() =>
                {
                    I("startLine", s.StartLine); I("startColumn", s.StartColumn);
                    I("endLine", s.EndLine); I("endColumn", s.EndColumn);
                    I("start", s.Start); I("stop", s.Stop);
                });
            }

            private void TokenValue(IdeToken t)
            {
                Object(() => { S("type", t.Type); I("start", t.Start); I("line", t.Line); });
            }

            private void Token(string name, IdeToken t)
            {
                if (t == null) return;
                Name(name);
                TokenValue(t);
            }

            private void Entity(IdeEntity e)
            {
                Object(() =>
                {
                    S("kind", e.Kind); S("name", e.Name); S("parentPath", e.ParentPath); S("namespace", e.Namespace);
                    Strings("modifiers", e.Modifiers);
                    S("typeName", e.TypeName); S("baseTypeName", e.BaseTypeName);
                    Strings("interfaces", e.Interfaces); Strings("typeParameters", e.TypeParameters); Strings("constraints", e.Constraints);
                    S("callingConvention", e.CallingConvention);
                    B("isExtension", e.IsExtension); B("isPartial", e.IsPartial);
                    S("classType", e.ClassType); S("subType", e.SubType); S("value", e.Value);
                    List("parameters", e.Parameters, Parameter);
                    S("customAttributes", e.CustomAttributes);
                    B("singleLine", e.SingleLine);
                    S("xmlComments", e.XmlComments);
                    I("startOfXmlComments", e.StartOfXmlComments);
                    S("sourceCode", e.SourceCode);
                    List("blockTokens", e.BlockTokens, TokenValue);
                    Span("span", e.Span);
                });
            }

            private void Parameter(IdeParameter p)
            {
                Object(() =>
                {
                    S("name", p.Name); S("typeName", p.TypeName); S("paramKind", p.ParamKind); S("defaultValue", p.DefaultValue);
                    Span("span", p.Span);
                });
            }

            private void Block(IdeBlock b)
            {
                Object(() =>
                {
                    S("keyword", b.Keyword);
                    Token("token", b.Token);
                    List("children", b.Children, c => Object(() => { S("keyword", c.Keyword); Token("token", c.Token); }));
                    B("closed", b.Closed); B("canJump", b.CanJump);
                });
            }

            private void Local(IdeLocal l)
            {
                Object(() =>
                {
                    S("name", l.Name); S("typeName", l.TypeName); S("localKind", l.LocalKind);
                    B("isArray", l.IsArray); S("expression", l.Expression);
                    Span("span", l.Span);
                });
            }

            private void Unsupported(IdeUnsupported u)
            {
                Object(() => { S("construct", u.Construct); I("start", u.Start); I("stop", u.Stop); });
            }
        }
    }
}
