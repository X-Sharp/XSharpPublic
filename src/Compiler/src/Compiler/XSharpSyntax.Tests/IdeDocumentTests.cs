//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text;
using XSharp.Syntax.Ide;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>The public facade the VS integration uses.</summary>
    public class IdeDocumentTests
    {
        private const int Seed = 4711;
        private const string EditAlphabet = "abcxyzABC0123 _():=.,;+-*/\"'\r\n";

        private static string Json(IdeFile file)
        {
            var w = new StringWriter();
            IdeJson.Write(file, w);
            return w.ToString();
        }

        private static IdeParseOptions OptionsFor(string path, string dialect) => new IdeParseOptions
        {
            Dialect = dialect,
            VsValues = new[] { "dialect:" + dialect },
            SourcePath = path,
            Blocks = true,
            Locals = true,
        };

        private static IdeParseOptions Plain(string dialect = "Core", params string[] vsValues) => new IdeParseOptions
        {
            Dialect = dialect,
            VsValues = vsValues,
            Blocks = true,
        };

        private static string FirstDifference(string expected, string actual)
        {
            var e = expected.Split('\n');
            var a = actual.Split('\n');
            for (int i = 0; i < Math.Min(e.Length, a.Length); i++)
            {
                if (e[i] != a[i])
                {
                    return "line " + (i + 1) + ": fresh `" + e[i].Trim() + "`, updated `" + a[i].Trim() + "`";
                }
            }
            return "length " + e.Length + " vs " + a.Length;
        }

        private static string Apply(string text, IdeTextChange c)
            => text.Substring(0, c.Start) + c.NewText + text.Substring(c.Start + c.OldLength);

        [Fact]
        public void Update_AfterRandomEdits_EqualsFreshParse()
        {
            var random = new Random(Seed);
            var files = Corpus.Files().Where(f => Corpus.KnownGapReason(f) == null).ToList();
            var chosen = new List<string>();
            while (chosen.Count < 20)
            {
                var f = files[random.Next(files.Count)];
                if (!chosen.Contains(f))
                {
                    chosen.Add(f);
                }
            }
            Assert.Contains(chosen, f => CorpusFiles.DialectFor(f) == CorpusFiles.VO);
            foreach (var path in chosen)
            {
                var dialect = CorpusFiles.DialectFor(path) == CorpusFiles.VO ? "VO" : "Core";
                var options = OptionsFor(path, dialect);
                var text = File.ReadAllText(path);
                var doc = XsIdeDocument.Parse(text, options);
                for (int e = 0; e < 50; e++)
                {
                    int count = random.Next(1, 6);
                    int kind = random.Next(3);
                    int start = random.Next(0, Math.Max(1, text.Length - count));
                    var insert = new StringBuilder();
                    for (int c = 0; c < count; c++)
                    {
                        insert.Append(EditAlphabet[random.Next(EditAlphabet.Length)]);
                    }
                    var change = kind switch
                    {
                        0 => new IdeTextChange(start, 0, insert.ToString()),
                        1 => new IdeTextChange(start, Math.Min(count, text.Length - start), ""),
                        _ => new IdeTextChange(start, Math.Min(count, text.Length - start), insert.ToString()),
                    };
                    text = Apply(text, change);
                    var result = doc.Update(new[] { change });
                    Assert.Equal(text, doc.Text);
                    var fresh = XsIdeDocument.Parse(text, options).Current;
                    Assert.True(Json(fresh.File) == Json(result.File),
                        Corpus.ToRelative(path) + " edit " + e + " " + change + " differs from a fresh parse: " + FirstDifference(Json(fresh.File), Json(result.File)));
                }
            }
        }

        /// <summary>
        /// Deleting the CR of a CRLF leaves a lone LF at the start of a CompositeText segment; Roslyn's
        /// CompositeTextLineInfo.IndexOf then answers the wrong line for positions after it, and the adapter's
        /// GetLinePosition threw (found by Update_AfterRandomEdits_EqualsFreshParse, ODBCTest.prg).
        /// </summary>
        [Fact]
        public void Update_DeleteSplittingCrLf_LineLookupsStayValid()
        {
            const string text = "STATIC GLOBAL a := \"x\" AS STRING\r\nSTATIC GLOBAL b := 1 AS INT\r\n\r\n#include \"missing.vh\"\r\nFUNCTION F() AS VOID\r\n";
            var options = Plain();
            var doc = XsIdeDocument.Parse(text, options);
            int at = text.IndexOf("ING\r\n", StringComparison.Ordinal);
            var result = doc.Update(new[] { new IdeTextChange(at, 4, "") });
            Assert.Null(result.File.Crash);
            Assert.Equal(Json(XsIdeDocument.Parse(doc.Text, options).Current.File), Json(result.File));
        }

        [Fact]
        public void FromNormalized_RebasesLaterChanges()
        {
            const string old = "0123456789A";
            var changes = IdeTextChange.FromNormalized(new[] { (2, 1, "XY"), (5, 2, ""), (9, 0, "z") });
            var text = old;
            foreach (var c in changes)
            {
                text = Apply(text, c);
            }
            Assert.Equal("01XY3478z9A", text);
        }

        /// <summary>
        /// The editor path collects the changes of several buffer versions, each normalized against its
        /// own old text, and applies them in one Update.
        /// </summary>
        [Fact]
        public void Update_MultiVersionChain_EqualsFreshParse()
        {
            const string text = "FUNCTION F() AS INT\r\n    LOCAL a := 1 AS INT\r\n    IF a > 0\r\n        a := 2\r\n    ENDIF\r\n    RETURN a\r\n";
            var options = Plain();
            var doc = XsIdeDocument.Parse(text, options);
            var versions = new[]
            {
                // insert and delete in one version
                new[] { (text.IndexOf("a := 1", StringComparison.Ordinal), 0, "b"), (text.IndexOf("a > 0", StringComparison.Ordinal), 1, "") },
                // a replacement across a line break
                new[] { (10, 12, "() AS LOGIC\r\n    LOCAL x"), (40, 0, "// c\r\n") },
                // four changes
                new[] { (0, 0, "// head\r\n"), (5, 1, "N"), (20, 2, "ZZ"), (30, 0, "q") },
            };
            var current = text;
            var all = new List<IdeTextChange>();
            foreach (var version in versions)
            {
                var changes = IdeTextChange.FromNormalized(version);
                foreach (var c in changes)
                {
                    current = Apply(current, c);
                }
                all.AddRange(changes);
            }
            var result = doc.Update(all);
            Assert.Equal(current, doc.Text);
            Assert.Equal(Json(XsIdeDocument.Parse(current, options).Current.File), Json(result.File));
        }

        [Fact]
        public void FromNormalized_OneOrNoChange_Unchanged()
        {
            var one = IdeTextChange.FromNormalized(new[] { (4, 2, "ab") });
            Assert.Equal(new[] { new IdeTextChange(4, 2, "ab") }, one);
            Assert.Empty(IdeTextChange.FromNormalized(Array.Empty<(int, int, string)>()));
        }

        [Fact]
        public void Options_DefineFlipsIfdef()
        {
            const string text = "#ifdef FOO\r\nFUNCTION A() AS VOID\r\n#else\r\nFUNCTION B() AS VOID\r\n#endif\r\n";
            var with = XsIdeDocument.Parse(text, Plain("Core", "d:FOO")).Current.File;
            var without = XsIdeDocument.Parse(text, Plain("Core")).Current.File;
            Assert.Contains(with.Entities, e => e.Name == "A");
            Assert.DoesNotContain(with.Entities, e => e.Name == "B");
            Assert.Contains(without.Entities, e => e.Name == "B");
            Assert.DoesNotContain(without.Entities, e => e.Name == "A");
        }

        [Fact]
        public void Options_NoStdDefDropsHeaderUdc()
        {
            Assert.True(XsIdeDocument.MapOptions(Plain("VO", "dialect:VO", "nostddefs+")).NoStdDef);
            Assert.False(XsIdeDocument.MapOptions(Plain("VO", "dialect:VO")).NoStdDef);
            // SUM is a #command of the standard header (dbcmd.xh); without the header it is an unknown command. The rule set
            // decides as the compiler does, and the compiler's preprocessor does not match dbcmd.xh's AVERAGE on 'AVERAGE nTotal TO nAvg'
            // (xsc: XS9002 at nTotal), so the line is SUM, which it matches
            const string text = "FUNCTION F() AS VOID\r\n    LOCAL nTotal, nSum\r\n    SUM nTotal TO nSum\r\n    RETURN\r\n";
            var header = XsIdeDocument.Parse(text, Plain("VO", "dialect:VO")).Current.File;
            var noHeader = XsIdeDocument.Parse(text, Plain("VO", "dialect:VO", "nostddefs+")).Current.File;
            Assert.Empty(header.Unsupported);
            Assert.NotEmpty(noHeader.Unsupported);
        }

        [Fact]
        public void Options_DialectVo_FromVsValues()
        {
            var fixtures = Directory.GetFiles(IdeGoldenTests.FixtureDir, "vo_*.prg");
            Assert.NotEmpty(fixtures);
            foreach (var path in fixtures)
            {
                var text = File.ReadAllText(path);
                var old = XsIdeAdapter.Build(text, path, new IdeOptions { Dialect = "VO", SourcePath = path });
                var options = new IdeParseOptions { Dialect = "VO", VsValues = new[] { "dialect:VO" }, SourcePath = path };
                var now = XsIdeDocument.Parse(text, options).Current.File;
                now.Path = path;
                Assert.True(Json(old) == Json(now), Path.GetFileName(path));
            }
        }

        [Fact]
        public void Supports_AllCorpusDialects()
        {
            Assert.True(XsIdeDocument.Supports("Core"));
            Assert.True(XsIdeDocument.Supports("VO"));
            Assert.True(XsIdeDocument.Supports("vo"));
            Assert.True(XsIdeDocument.Supports("XPP"));
            Assert.True(XsIdeDocument.Supports("xpp"));
            Assert.True(XsIdeDocument.Supports("Harbour"));
            Assert.True(XsIdeDocument.Supports("harbour"));
            Assert.True(XsIdeDocument.Supports("FoxPro"));
            Assert.True(XsIdeDocument.Supports("foxpro"));
            foreach (var d in new[] { "Vulcan", "XBaseNet", null })
            {
                Assert.False(XsIdeDocument.Supports(d), d ?? "null");
            }
        }

        [Theory]
        [InlineData(null)]
        [InlineData("")]
        public void Parse_NullPath_NoIncludeResolutionNoThrow(string? path)
        {
            const string text = "#include \"missing.vh\"\r\nFUNCTION F() AS VOID\r\n";
            var options = new IdeParseOptions { Dialect = "Core", SourcePath = path };
            var file = XsIdeDocument.Parse(text, options).Current.File;
            Assert.Null(file.Crash);
            Assert.Contains(file.Entities, e => e.Name == "F");
        }

        [Fact]
        public void Comments_ActiveAndInactive()
        {
            const string text = "// TODO a\r\n#ifdef NOPE\r\n// TODO b\r\n#endif\r\n/* TODO c\r\n d */\r\nFUNCTION F() AS VOID // TODO e\r\n";
            var options = Plain();
            options.Comments = true;
            var comments = XsIdeDocument.Parse(text, options).Current.Comments;
            Assert.Equal(new[] { "// TODO a", "// TODO b", "/* TODO c\r\n d */", "// TODO e" }, comments.Select(c => c.Text));
            Assert.Equal(new[] { 1, 3, 5, 7 }, comments.Select(c => c.Line));
            Assert.Equal(new[] { 0, 0, 0, 21 }, comments.Select(c => c.Column));
            Assert.Equal(new[] { false, true, false, false }, comments.Select(c => c.Inactive));
            Assert.Equal(new[] { false, false, true, false }, comments.Select(c => c.MultiLine));
        }

        /// <summary>
        /// A comment in the text a UDC rule takes as command text (CommandTextTrivia, here behind NEXT under
        /// #command NEXT &lt;*any*&gt;) is a comment task, as XsParser reads it line by line; the skim reports it too.
        /// </summary>
        [Fact]
        public void Comments_InCommandText()
        {
            const string text = "#command NEXT <*any*> => NEXT\r\nFUNCTION F() AS VOID\r\n    LOCAL i AS INT\r\n    FOR i := 1 TO 3\r\n        ? i\r\n"
                + "    NEXT i j /* TODO hidden */ k // TODO end\r\n    RETURN\r\n";
            foreach (var skip in new[] { false, true })
            {
                var options = Plain("VO", "dialect:VO", "nostddefs+");
                options.Comments = true;
                options.SkipBodies = skip;
                options.Blocks = !skip;
                options.Unsupported = !skip;
                var comments = XsIdeDocument.Parse(text, options).Current.Comments;
                Assert.Equal(new[] { "/* TODO hidden */|6|13|True|False", "// TODO end|6|33|False|False" },
                    comments.Select(c => c.Text + "|" + c.Line + "|" + c.Column + "|" + c.MultiLine + "|" + c.Inactive));
            }
        }

        [Fact]
        public void Comments_Off_Empty()
        {
            var result = XsIdeDocument.Parse("// TODO a\r\nFUNCTION F() AS VOID\r\n", Plain()).Current;
            Assert.Empty(result.Comments);
        }

        [Fact]
        public void IncludeFiles_StandardHeader()
        {
            const string text = "FUNCTION F() AS VOID\r\n";
            var header = XsIdeDocument.Parse(text, Plain("VO", "dialect:VO")).Current.IncludeFiles;
            var noHeader = XsIdeDocument.Parse(text, Plain("VO", "dialect:VO", "nostddefs+")).Current.IncludeFiles;
            Assert.Contains(header, f => string.Equals(Path.GetFileName(f), "XSharpDefs.xh", StringComparison.OrdinalIgnoreCase));
            Assert.DoesNotContain(noHeader, f => string.Equals(Path.GetFileName(f), "XSharpDefs.xh", StringComparison.OrdinalIgnoreCase));
        }

        /// <summary>
        /// XsParser adds an Invoke member with the delegate's signature to the delegate type, outside the entity list; the code
        /// model's converter needs it (found by the seam check: the type list's member counts).
        /// </summary>
        [Fact]
        public void Delegate_HasInvokeSignature()
        {
            const string text = "DELEGATE MyDel<T>(a AS INT, b AS T) AS LOGIC WHERE T IS CLASS\r\n";
            var file = XsIdeDocument.Parse(text, Plain()).Current.File;
            var e = Assert.Single(file.Entities);
            Assert.Equal("Delegate", e.Kind);
            Assert.Empty(e.Parameters);
            var invoke = e.Invoke;
            Assert.NotNull(invoke);
            Assert.Equal("Invoke", invoke.Name);
            Assert.Equal("Delegate", invoke.Kind);
            Assert.Equal("LOGIC", invoke.TypeName);
            Assert.Equal(new[] { "a", "b" }, invoke.Parameters.Select(p => p.Name));
            Assert.Equal(new[] { "T" }, invoke.TypeParameters);
            Assert.Single(invoke.Constraints);
            // XsParser's header range without the EOS, inclusive end column (the delegate entity ends at the EOS)
            Assert.Equal((0, text.Length - 3, 0, text.Length - 3), (invoke.Span.Start, invoke.Span.Stop, invoke.Span.EndLine, invoke.Span.EndColumn));
            var json = Json(file);
            Assert.DoesNotContain("invoke", json, StringComparison.OrdinalIgnoreCase);
        }

        /// <summary>
        /// XsParser adds a .ctor member for primary-constructor parameters to the type, outside the entity list (the code
        /// model's converter adds it; the seam check compares the type list's members with XsParser, fixtures primary_constructors
        /// and vo_primary_constructors). Its span runs from '(' to the token XsParser finds in front of the next one: the ')', the
        /// blanks before INHERIT, the comment before the EOS. An empty list adds none.
        /// </summary>
        [Theory]
        [InlineData("CLASS P(X AS INT, Y AS INT)\r\nEND CLASS\r\n", "Core", 7, 26, 26)]
        [InlineData("PUBLIC CLASS P(n := 1 AS INT) INHERIT Object\r\nEND CLASS\r\n", "Core", 14, 29, 29)]
        [InlineData("CLASS P(n AS INT) // note\r\nEND CLASS\r\n", "Core", 7, 24, 24)]
        [InlineData("STRUCTURE P(n AS INT)\r\nEND STRUCTURE\r\n", "VO", 11, 20, 20)]
        public void PrimaryConstructor_IsXsParsersMember(string text, string dialect, int start, int stop, int endColumn)
        {
            var file = XsIdeDocument.Parse(text, Plain(dialect, "dialect:" + dialect)).Current.File;
            var e = Assert.Single(file.Entities);
            var ctor = e.PrimaryConstructor;
            Assert.NotNull(ctor);
            Assert.Equal(("Constructor", ".ctor", ""), (ctor.Kind, ctor.Name, ctor.TypeName));
            Assert.Equal(e.Modifiers, ctor.Modifiers);
            Assert.Equal(e.SourceCode, ctor.SourceCode);
            Assert.Equal(e.BlockTokens.Take(ctor.BlockTokens.Count).Select(t => t.Start), ctor.BlockTokens.Select(t => t.Start));
            Assert.DoesNotContain(ctor.BlockTokens, t => t.Type == "END");
            Assert.Equal((start, stop, 0, endColumn), (ctor.Span.Start, ctor.Span.Stop, ctor.Span.EndLine, ctor.Span.EndColumn));
            Assert.Equal(start, ctor.Span.StartColumn);
            Assert.NotEmpty(ctor.Parameters);
            Assert.DoesNotContain(".ctor", Json(file), StringComparison.Ordinal);
            Assert.Null(XsIdeDocument.Parse("CLASS P()\r\nEND CLASS\r\n", Plain()).Current.File.Entities.Single().PrimaryConstructor);
        }

        [Fact]
        public void Unsupported_Off_OnlyListEmpty()
        {
            var random = new Random(Seed);
            var files = Corpus.Files().Where(f => Corpus.KnownGapReason(f) == null).OrderBy(f => f, StringComparer.Ordinal).ToList();
            var shuffled = files.OrderBy(_ => random.Next()).ToList();
            var chosen = shuffled.Where(f => CorpusFiles.DialectFor(f) == CorpusFiles.VO).Take(10)
                .Concat(shuffled.Where(f => CorpusFiles.DialectFor(f) != CorpusFiles.VO).Take(30)).ToList();
            Assert.Equal(40, chosen.Count);
            // the random pick depends on the corpus; add the first shuffled file with an unsupported region, so the test always
            // compares at least one file whose on and off results differ in the list
            var withRegion = shuffled.FirstOrDefault(path =>
            {
                var d = CorpusFiles.DialectFor(path) == CorpusFiles.VO ? "VO" : "Core";
                return XsIdeDocument.Parse(File.ReadAllText(path), new IdeParseOptions { Dialect = d, VsValues = new[] { "dialect:" + d }, SourcePath = path, Blocks = true, Comments = true, Unsupported = true }).Current.File.Unsupported.Count > 0;
            });
            Assert.True(withRegion != null, "no corpus file has an unsupported region");
            if (!chosen.Contains(withRegion!))
            {
                chosen.Add(withRegion!);
            }
            int withRegions = 0;
            foreach (var path in chosen)
            {
                var text = File.ReadAllText(path);
                var dialect = CorpusFiles.DialectFor(path) == CorpusFiles.VO ? "VO" : "Core";
                var on = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = dialect, VsValues = new[] { "dialect:" + dialect }, SourcePath = path, Blocks = true, Comments = true, Unsupported = true }).Current;
                var off = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = dialect, VsValues = new[] { "dialect:" + dialect }, SourcePath = path, Blocks = true, Comments = true, Unsupported = false }).Current;
                Assert.Null(on.File.Crash);
                Assert.Null(off.File.Crash);
                Assert.Empty(off.File.Unsupported);
                if (on.File.Unsupported.Count > 0)
                {
                    withRegions++;
                }
                on.File.Unsupported.Clear();
                Assert.True(Json(on.File) == Json(off.File), Path.GetFileName(path));
                Assert.True(on.Comments.Select(c => c.Text + "|" + c.Line + "|" + c.Column).SequenceEqual(off.Comments.Select(c => c.Text + "|" + c.Line + "|" + c.Column)), Path.GetFileName(path));
                Assert.Equal(on.IncludeFiles, off.IncludeFiles);
            }
            Assert.True(withRegions > 0, "no chosen file has an unsupported region, the test proves nothing");
        }

        [Fact]
        public void Unsupported_DefaultIsOn()
        {
            Assert.True(new IdeParseOptions().Unsupported);
            Assert.True(new IdeOptions().Unsupported);
        }

        [Fact]
        public void Stats_Filled()
        {
            const string text = "#ifdef FOO\r\n#endif\r\nFUNCTION F() AS INT\r\n    LOCAL a := 1 AS INT\r\n    RETURN a\r\n";
            var doc = XsIdeDocument.Parse(text, Plain());
            Assert.False(doc.Current.Stats.Incremental);
            Assert.True(doc.Current.Stats.ReparseMs >= 0);
            var inBody = doc.Update(new[] { new IdeTextChange(text.IndexOf("a := 1", StringComparison.Ordinal) + 1, 0, "b") });
            Assert.True(inBody.Stats.Incremental);
            var onIfdef = doc.Update(new[] { new IdeTextChange(text.IndexOf("FOO", StringComparison.Ordinal), 0, "X") });
            Assert.False(onIfdef.Stats.Incremental);
        }

        // ---- fragments reused across updates ----

        /// <summary>The options of the fragment tests: the editor's (Blocks, comments), Locals off so Update takes the fragment path.</summary>
        private static IdeParseOptions FragmentOptions(string dialect) => new IdeParseOptions
        {
            Dialect = dialect,
            VsValues = new[] { "dialect:" + dialect },
            Blocks = true,
            Comments = true,
        };

        private static string FixtureText(string name)
        {
            // the fixtures are checked in with LF (-text); the edits are written with CRLF, as the editor has it
            var text = File.ReadAllText(Path.Combine(IdeGoldenTests.FixtureDir, name + ".prg")).Replace("\r\n", "\n").Replace("\n", "\r\n");
            return text.EndsWith("\r\n", StringComparison.Ordinal) ? text : text + "\r\n";
        }

        private static string InsertBefore(string text, string anchor, string insert)
        {
            int at = text.IndexOf(anchor, StringComparison.Ordinal);
            Assert.True(at >= 0, "anchor not found: " + anchor);
            return text.Substring(0, at) + insert + text.Substring(at);
        }

        /// <summary>A function with a text block of a command that the file does not define yet (the #xcommand edits define it).</summary>
        private const string TextBlockFunction = "FUNCTION TextBlock() AS VOID\r\n    LOCAL s AS STRING\r\n    MYTEXT s\r\n    some raw text\r\n    ENDTEXT\r\n    RETURN\r\n";

        /// <summary>A VO class without END CLASS and its top-level methods.</summary>
        private const string VoClass = "CLASS VoThing\r\n    EXPORT a AS INT\r\nMETHOD Init() CLASS VoThing\r\n    SELF:a := 1\r\n    RETURN SELF\r\n"
            + "METHOD Calc(n) CLASS VoThing\r\n    RETURN n * 2\r\n";

        /// <summary>
        /// The test files of the targeted edits: the fixtures end_lines, attributes, directives, entities and nested_types joined, with
        /// #region lines and a text block added, as Core and as VO (with a VO class and its top-level methods), and the Core text
        /// ending in a skipped entity with an attribute line and without a line break (PseudoEntityBuilder
        /// reads the end of the text; a lone attribute line at the end is trivia of the end-of-file token, whose fragment is always
        /// rebuilt).
        /// </summary>
        private static List<(string Name, string Dialect, string Text)> TargetedFixtures()
        {
            var text = FixtureText("directives") + TextBlockFunction + FixtureText("attributes") + FixtureText("end_lines") + FixtureText("entities")
                + FixtureText("nested_types");
            text = InsertBefore(text, "    METHOD Fourth()", "    #region Inner\r\n");
            text = InsertBefore(text, "END CLASS\r\n\r\nCLASS Empty", "    #endregion\r\n");
            text = InsertBefore(text, "FUNCTION Uno()", "#region Functions\r\n");
            text = InsertBefore(text, "USING System.Text", "#endregion\r\n");
            var vo = InsertBefore(text, "STRUCTURE Matrix", VoClass);
            return new List<(string, string, string)>
            {
                ("core", "Core", text),
                ("vo", "VO", vo),
                ("core-attribute-at-end", "Core", text + "CLASS Tail\r\nEND CLASS\r\n[Obsolete]\r\nDECLARE METHOD M"),
            };
        }

        /// <summary>
        /// One targeted edit: at the first (or last) occurrence of <see cref="Anchor"/> plus <see cref="Offset"/>, delete
        /// <see cref="Delete"/> characters and insert <see cref="Insert"/>; <see cref="AtEnd"/>: at the end of the text.
        /// </summary>
        private sealed record TargetedEdit(string Place, string Anchor, int Offset, int Delete, string Insert, bool Last = false, bool AtEnd = false);

        /// <summary>The places where a fragment can start, plus the file-level contexts and a skipped entity at the end of the file.</summary>
        private static readonly TargetedEdit[] s_targetedEdits =
        {
            // member boundaries
            new("member boundary: insert a function", "FUNCTION Dos()", 0, 0, "FUNCTION Inserted() AS VOID\r\n    RETURN\r\n"),
            new("member boundary: delete the blank line", "RETURN n * 2\r\n\r\nPROCEDURE Hello", 14, 2, ""),
            new("member boundary: blank line before a method", "    METHOD Second()", 0, 0, "\r\n"),
            new("member boundary: join two members", "END FUNCTION\r\nFUNCTION Tres", 12, 2, " "),
            new("member boundary: insert a method", "        METHOD Greet()", 0, 0, "        METHOD Added() AS VOID\r\n            RETURN\r\n\r\n"),
            // END lines of members and types
            new("END line of a method", "    END METHOD\r\n    METHOD Second", 14, 0, " // done"),
            new("END line of a method: delete it", "        RETURN\r\n    END METHOD\r\n    METHOD Second", 16, 16, ""),
            new("END line of a function", "END FUNCTION\r\nFUNCTION Dos", 3, 1, ""),
            new("END line of a constructor", "    END CONSTRUCTOR", 4, 3, "end"),
            new("END line of a class", "CLASS Empty\r\nEND CLASS", 22, 0, " "),
            new("END line of a nested class", "                    RETURN TRUE\r\n            END CLASS", 45, 0, "X"),
            new("END line of a structure", "        END STRUCTURE\r\n\r\n        INTERFACE", 21, 0, " // pair"),
            new("END line of a namespace", "END NAMESPACE\r\n\r\nPROCEDURE Last", 0, 13, "END"),
            // USING lines
            new("USING line: change the name", "USING System.Text", 17, 0, "s"),
            new("USING line: insert one", "FUNCTION Cuatro", 0, 0, "USING System.IO\r\n"),
            new("USING line: delete one", "USING System.Text\r\n", 0, 19, ""),
            new("USING line: first of the file", "USING System\r\n[Serializable]", 6, 6, "System.Collections"),
            // attribute lines
            new("[A]; line: change", "[Serializable];\r\nFUNCTION AfterUsing", 14, 0, "[Obsolete]"),
            new("[A]; line: drop the semicolon", "    [Obsolete];\r\n    CONSTRUCTOR", 14, 1, ""),
            new("[A]; line: insert one", "    METHOD Plain()", 0, 0, "    [Obsolete];\r\n"),
            new("standalone [A]: change", "    [Obsolete]\r\n    METHOD Other", 13, 0, "X"),
            new("standalone [A]: insert one", "    METHOD Fifth()", 0, 0, "    [Conditional(\"X\")]\r\n"),
            new("standalone [A] before END CLASS", "    [Conditional(\"DEBUG\")]", 17, 5, "TRACE"),
            new("global attribute line", "[assembly: AssemblyTitle(\"Attributes\")]", 26, 0, "My"),
            // doc comments above a member
            new("doc comment: change its text", "/// <summary>A documented method.</summary>", 16, 0, "well "),
            new("doc comment: insert one", "    METHOD Fourth()", 0, 0, "    /// <summary>New doc.</summary>\r\n"),
            new("doc comment: delete one", "    /// <summary>Does it.</summary>\r\n", 0, 37, ""),
            new("doc comment: make it a plain comment", "/// <summary>A documented method.</summary>", 2, 1, ""),
            // #region / #endregion
            new("#region: rename", "#region Functions", 8, 9, "Funcs"),
            new("#region: edit the first member inside", "#region Functions\r\nFUNCTION Uno() AS VOID\r\n    RETURN", 50, 0, " // in"),
            new("#endregion: delete", "#endregion\r\nUSING System.Text", 0, 12, ""),
            new("#endregion: member after it", "#endregion\r\nUSING System.Text", 12, 0, "FUNCTION AfterRegion() AS VOID\r\n    RETURN\r\n"),
            new("#region inside a class: edit the member before #endregion", "    #endregion\r\nEND CLASS", -16, 0, "x"),
            new("#region inside a class: insert a member after #region", "    #region Inner\r\n", 19, 0, "    METHOD InRegion() AS VOID\r\n        RETURN\r\n"),
            // the last entity of the file (end-of-file rule)
            new("last entity: edit its body", "    RETURN\r\n", 10, 0, " // last", Last: true),
            new("last entity: append a comment line", "", 0, 0, "// tail\r\n", AtEnd: true),
            new("last entity: append a function", "", 0, 0, "FUNCTION Tail2() AS VOID\r\n", AtEnd: true),
            new("last entity: append a line break", "", 0, 0, "\r\n", AtEnd: true),
            new("last entity: append text without a line break", "", 0, 0, "x", AtEnd: true),
            new("last entity: append an attribute line without a line break", "", 0, 0, "[Obsolete]", AtEnd: true),
            new("last entity: rename it", "FUNCTION Start() AS VOID\r\n    RETURN\r\n", 9, 5, "Begin", Last: true),
            // inside a Core class member, and in a VO top-level method
            new("Core class member: a local in the body", "            RETURN \"Hello \" + _name", 0, 0, "            LOCAL x := 1 AS INT\r\n"),
            new("Core class member: rename the method", "METHOD Greet()", 7, 5, "Greets"),
            new("Core class member: a property line", "PROPERTY Title AS STRING AUTO", 9, 5, "Caption"),
            new("Core class member: nested type method", "METHOD Probe() AS LOGIC", 7, 5, "Check"),
            new("VO method: edit its body", "    SELF:a := 1", 15, 0, " + 1"),
            new("VO method: rename", "METHOD Calc(n) CLASS VoThing", 7, 4, "Compute"),
            new("VO method: insert one", "METHOD Calc(n) CLASS VoThing", 0, 0, "METHOD Extra() CLASS VoThing\r\n    RETURN NIL\r\n"),
            new("VO class: add a field", "    EXPORT a AS INT\r\n", 21, 0, "    EXPORT b AS INT\r\n"),
            // the file-level contexts of a fragment cache: the command words a text block reads
            new("#xcommand: define the text block command", "#undef NOTHING\r\n", 16, 0, "#xcommand MYTEXT <v> => #text := <v>, chr(13)+chr(10)\r\n"),
            new("#xcommand: rename a rule word", "#xcommand MYCMD", 10, 5, "MYTEXT"),
            new("#translate: change the rule", "#translate MYTR(<x>)", 11, 4, "ENDTEXT"),
            // a skipped entity at the end of the file (the end of the text is an input of its attribute line)
            new("skipped entity at the end: text appended", "", 0, 0, "\r\nFUNCTION After() AS VOID\r\n", AtEnd: true),
            new("skipped entity at the end: blank appended", "", 0, 0, " ", AtEnd: true),
            new("skipped entity at the end: a line inserted before it", "CLASS Tail\r\n", 0, 0, "// moved\r\n"),
            new("skipped entity at the end: a body edit earlier in the file", "    RETURN n * 2", 16, 0, " + 1"),
        };

        private static int PositionOf(string text, TargetedEdit edit)
        {
            if (edit.AtEnd)
            {
                return text.Length;
            }
            int at = edit.Last ? text.LastIndexOf(edit.Anchor, StringComparison.Ordinal) : text.IndexOf(edit.Anchor, StringComparison.Ordinal);
            return at < 0 ? -1 : at + edit.Offset;
        }

        /// <summary>
        /// The result of <see cref="XsIdeDocument.Update"/> compared with a fresh <see cref="XsIdeDocument.Parse"/> of the same text, and
        /// the stats added to <paramref name="totals"/>.
        /// </summary>
        private static void AssertEqualsFresh(XsIdeDocument doc, IdeParseResult result, IdeParseOptions options, string what, List<string> failures,
            ref (int Updates, int Reused, int Built, int Fallbacks) totals)
        {
            var fresh = XsIdeDocument.Parse(doc.Text, options).Current;
            var expected = AdapterOutputTests.Snapshot(fresh, "fixture.prg");
            var actual = AdapterOutputTests.Snapshot(result, "fixture.prg");
            totals.Updates++;
            totals.Reused += result.Stats.FragmentsReused;
            totals.Built += result.Stats.FragmentsBuilt;
            totals.Fallbacks += result.Stats.ReuseFallbacks;
            if (result.File.Crash != null)
            {
                failures.Add(what + ": crash " + result.File.Crash.Split('\n')[0]);
            }
            else if (expected != actual)
            {
                failures.Add(what + ": differs from a fresh parse: " + FirstDifference(expected, actual));
            }
        }

        /// <summary>The fixture ends with a skipped entity (the attribute line without a line break).</summary>
        [Fact]
        public void TargetedFixtures_AttributeAtEnd_IsSkippedEntity()
        {
            var (_, dialect, text) = TargetedFixtures().Single(f => f.Name == "core-attribute-at-end");
            var tree = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(text), XsIdeDocument.MapOptions(FragmentOptions(dialect)), XsParseMode.Ide, "");
            var last = tree.Root.Members[tree.Root.Members.Count - 1];
            Assert.Equal("SkippedEntitySyntax", last.GetType().Name);
            Assert.Equal(text.Length, last.FullSpan.End);
        }

        [Fact]
        public void Update_TargetedEdits_EqualsFreshParse()
        {
            var failures = new List<string>();
            var applied = new HashSet<string>();
            var totals = (Updates: 0, Reused: 0, Built: 0, Fallbacks: 0);
            foreach (var (name, dialect, original) in TargetedFixtures())
            {
                var options = FragmentOptions(dialect);
                var doc = XsIdeDocument.Parse(original, options);
                Assert.Null(doc.Current.File.Crash);
                foreach (var edit in s_targetedEdits)
                {
                    bool skippedEntityEdit = edit.Place.StartsWith("skipped entity", StringComparison.Ordinal);
                    if (skippedEntityEdit != (name == "core-attribute-at-end"))
                    {
                        continue;
                    }
                    int at = PositionOf(original, edit);
                    if (at < 0)
                    {
                        continue;
                    }
                    applied.Add(edit.Place);
                    var change = new IdeTextChange(at, edit.Delete, edit.Insert);
                    var undo = new IdeTextChange(at, edit.Insert.Length, original.Substring(at, edit.Delete));
                    // twice: the first edit may find an empty cache (after Parse or a full reparse), the second one reuses the undo's fragments
                    for (int round = 1; round <= 2; round++)
                    {
                        var what = name + " '" + edit.Place + "' round " + round;
                        var result = doc.Update(new[] { change });
                        Assert.Equal(Apply(original, change), doc.Text);
                        AssertEqualsFresh(doc, result, options, what, failures, ref totals);
                        result = doc.Update(new[] { undo });
                        Assert.Equal(original, doc.Text);
                        AssertEqualsFresh(doc, result, options, what + " undone", failures, ref totals);
                    }
                }
            }
            var missing = s_targetedEdits.Select(e => e.Place).Where(p => !applied.Contains(p)).ToList();
            Assert.True(missing.Count == 0, "edits without their anchor: " + string.Join("; ", missing));
            Assert.True(failures.Count == 0, failures.Count + " of " + totals.Updates + " updates fail:\n" + string.Join("\n", failures.Take(20)));
            Assert.Equal(0, totals.Fallbacks);
            Assert.True(totals.Reused > totals.Built, "reused " + totals.Reused + ", built " + totals.Built + ": the fragment path was hardly used");
        }

        /// <summary>
        /// Every fixture of the targeted edits ends with the members the end-of-file rule reads: an edit in the last entity
        /// and its undo give the original model, so the cached fragments were not changed by the file-level passes.
        /// </summary>
        [Fact]
        public void Update_EditInLastEntity_FragmentsUntouched()
        {
            foreach (var (name, dialect, original) in TargetedFixtures())
            {
                var options = FragmentOptions(dialect);
                var doc = XsIdeDocument.Parse(original, options);
                var expected = AdapterOutputTests.Snapshot(doc.Current, "fixture.prg");
                int at = original.LastIndexOf("    RETURN\r\n", StringComparison.Ordinal) + 10;
                for (int round = 1; round <= 3; round++)
                {
                    var edited = doc.Update(new[] { new IdeTextChange(at, 0, " // x") });
                    Assert.Null(edited.File.Crash);
                    var undone = doc.Update(new[] { new IdeTextChange(at, 5, "") });
                    Assert.Equal(original, doc.Text);
                    Assert.True(undone.Stats.Incremental, name + " round " + round + ": the undo was not incremental, the test proves nothing");
                    if (round > 1)
                    {
                        Assert.True(undone.Stats.FragmentsReused > 0, name + " round " + round + ": nothing reused");
                    }
                    var actual = AdapterOutputTests.Snapshot(undone, "fixture.prg");
                    Assert.True(expected == actual, name + " round " + round + ": " + FirstDifference(expected, actual));
                }
            }
        }

        /// <summary>A comment line between two functions is reported at its line, and only the function after it is built.</summary>
        [Fact]
        public void Update_CommentBetweenMembers_Reported()
        {
            const string text = "FUNCTION A() AS VOID\r\n    RETURN\r\n\r\nFUNCTION B() AS VOID\r\n    RETURN\r\n\r\nFUNCTION C() AS VOID\r\n    RETURN\r\n";
            var options = FragmentOptions("Core");
            var doc = XsIdeDocument.Parse(text, options);
            // fill the cache: an edit in C and its undo
            int inC = text.LastIndexOf("RETURN", StringComparison.Ordinal);
            doc.Update(new[] { new IdeTextChange(inC, 0, "x") });
            var warm = doc.Update(new[] { new IdeTextChange(inC, 1, "") });
            Assert.True(warm.Stats.Incremental);
            Assert.True(warm.Stats.FragmentsReused > 0);
            int beforeB = text.IndexOf("FUNCTION B", StringComparison.Ordinal);
            var result = doc.Update(new[] { new IdeTextChange(beforeB, 0, "// x\r\n") });
            Assert.True(result.Stats.Incremental);
            var comment = Assert.Single(result.Comments);
            Assert.Equal("// x", comment.Text);
            Assert.Equal(4, comment.Line);
            Assert.Equal(0, comment.Column);
            Assert.True(result.Stats.FragmentsBuilt <= 2, "built " + result.Stats.FragmentsBuilt);
            Assert.Equal(AdapterOutputTests.Snapshot(XsIdeDocument.Parse(doc.Text, options).Current, "x.prg"), AdapterOutputTests.Snapshot(result, "x.prg"));
        }

        [Fact]
        public void Update_VerifyReuse_PlantedDifference_Crashes()
        {
            const string text = "FUNCTION A() AS VOID\r\n    RETURN\r\n\r\nFUNCTION B() AS VOID\r\n    RETURN\r\n";
            var options = FragmentOptions("Core");
            options.VerifyReuse = true;
            var doc = XsIdeDocument.Parse(text, options);
            int inB = text.LastIndexOf("RETURN", StringComparison.Ordinal);
            // without the planted difference the verification passes
            var clean = doc.Update(new[] { new IdeTextChange(inB, 0, "x") });
            Assert.Null(clean.File.Crash);
            Assert.True(clean.Stats.Incremental);
            try
            {
                FragmentBuilder.TestPlantDifference = f => f.Entities[0].Name += "Planted";
                var result = doc.Update(new[] { new IdeTextChange(inB, 1, "") });
                Assert.NotNull(result.File.Crash);
                Assert.Contains(nameof(ReuseVerificationException), result.File.Crash);
                Assert.Equal(0, result.Stats.ReuseFallbacks);
            }
            finally
            {
                FragmentBuilder.TestPlantDifference = null;
            }
        }

        /// <summary>
        /// Any other exception on the fragment path is the reuse fallback: the same tree built in full in the same call,
        /// <see cref="IdeUpdateStats.ReuseFallbacks"/> 1, and the cache emptied. The hook throws inside the verification step.
        /// </summary>
        [Fact]
        public void Update_ReuseException_FallsBackToFullBuild()
        {
            const string text = "FUNCTION A() AS VOID\r\n    RETURN\r\n\r\nFUNCTION B() AS VOID\r\n    RETURN\r\n";
            var options = FragmentOptions("Core");
            options.VerifyReuse = true;
            var doc = XsIdeDocument.Parse(text, options);
            int inB = text.LastIndexOf("RETURN", StringComparison.Ordinal);
            doc.Update(new[] { new IdeTextChange(inB, 0, "x") });
            IdeParseResult result;
            try
            {
                FragmentBuilder.TestPlantDifference = f => throw new InvalidOperationException("planted");
                result = doc.Update(new[] { new IdeTextChange(inB, 1, "") });
            }
            finally
            {
                FragmentBuilder.TestPlantDifference = null;
            }
            Assert.Null(result.File.Crash);
            Assert.True(result.Stats.Incremental);
            Assert.Equal(1, result.Stats.ReuseFallbacks);
            Assert.Equal(0, result.Stats.FragmentsReused);
            Assert.Equal(AdapterOutputTests.Snapshot(XsIdeDocument.Parse(text, options).Current, "x.prg"), AdapterOutputTests.Snapshot(result, "x.prg"));
            // the cache was emptied: the next update builds every fragment
            var after = doc.Update(new[] { new IdeTextChange(inB, 0, "y") });
            Assert.True(after.Stats.Incremental);
            Assert.Equal(0, after.Stats.ReuseFallbacks);
            Assert.Equal(0, after.Stats.FragmentsReused);
            Assert.True(after.Stats.FragmentsBuilt > 0);
        }

        /// <summary>An insert at the end of the file is reparsed in full, and the cache is emptied.</summary>
        [Fact]
        public void Update_FullReparse_ClearsCache()
        {
            const string text = "FUNCTION A() AS VOID\r\n    RETURN\r\n\r\nFUNCTION B() AS VOID\r\n    RETURN\r\n";
            var options = FragmentOptions("Core");
            var doc = XsIdeDocument.Parse(text, options);
            Assert.Equal(0, doc.Current.Stats.FragmentsReused);
            Assert.Equal(0, doc.Current.Stats.FragmentsBuilt);
            int inA = text.IndexOf("RETURN", StringComparison.Ordinal);
            doc.Update(new[] { new IdeTextChange(inA, 0, "x") });
            var warm = doc.Update(new[] { new IdeTextChange(inA, 1, "") });
            Assert.True(warm.Stats.Incremental);
            Assert.True(warm.Stats.FragmentsReused > 0);
            var full = doc.Update(new[] { new IdeTextChange(text.Length, 0, "x") });
            Assert.False(full.Stats.Incremental);
            Assert.Equal(0, full.Stats.FragmentsReused);
            Assert.Equal(0, full.Stats.FragmentsBuilt);
            // the cache is empty now: the next incremental update builds every fragment
            var after = doc.Update(new[] { new IdeTextChange(inA, 0, "y") });
            Assert.True(after.Stats.Incremental);
            Assert.Equal(0, after.Stats.FragmentsReused);
            Assert.True(after.Stats.FragmentsBuilt > 0);
        }

        /// <summary>
        /// The fragment-path split: filled on the fragment path, its parts inside the adapter time, 0 on the full build path;
        /// a collection inside the adapter build is counted in the adapter's own GC counts, not in the reparse's.
        /// </summary>
        [Fact]
        public void Update_StageBSplit_InsideAdapter()
        {
            const string text = "FUNCTION A() AS VOID\r\n    RETURN\r\n\r\nFUNCTION B() AS VOID\r\n    RETURN\r\n";
            var options = FragmentOptions("Core");
            options.VerifyReuse = true;
            var doc = XsIdeDocument.Parse(text, options);
            var full = doc.Current.Stats;
            Assert.Equal(0, full.WalkMs + full.BuildMs + full.ShiftMs + full.LinesMs + full.EofMs + full.PseudoJoinMs + full.EntityJoinMs
                + full.FollowingRuleMs + full.BlockJoinMs + full.UnsupportedMs + full.CommentSortMs);
            int inB = text.LastIndexOf("RETURN", StringComparison.Ordinal);
            IdeParseResult result;
            try
            {
                // the verification runs inside the adapter's GC window
                FragmentBuilder.TestPlantDifference = f => GC.Collect();
                result = doc.Update(new[] { new IdeTextChange(inB, 0, "x") });
            }
            finally
            {
                FragmentBuilder.TestPlantDifference = null;
            }
            var s = result.Stats;
            Assert.True(s.Incremental);
            Assert.Equal(0, s.ReuseFallbacks);
            Assert.True(s.WalkMs > 0, "walk " + s.WalkMs);
            Assert.True(s.EntityJoinMs > 0, "entity join " + s.EntityJoinMs);
            Assert.True(s.BuildMs + s.ShiftMs <= s.WalkMs, "build " + s.BuildMs + " shift " + s.ShiftMs + " walk " + s.WalkMs);
            Assert.True(s.FollowingRuleMs <= s.EntityJoinMs);
            double parts = s.LinesMs + s.WalkMs + s.EofMs + s.PseudoJoinMs + s.EntityJoinMs + s.BlockJoinMs + s.UnsupportedMs + s.CommentSortMs;
            Assert.True(parts <= s.AdapterMs, "parts " + parts + " adapter " + s.AdapterMs);
            Assert.True(s.AdapterGen2 >= 1, "adapter gen2 " + s.AdapterGen2);
            Assert.Equal(0, s.Gen2);
        }

        /// <summary>The random edits with the editor's options and Locals off, so every incremental update takes the fragment path.</summary>
        [Fact]
        public void Update_AfterRandomEdits_FragmentPath_EqualsFreshParse()
        {
            var random = new Random(Seed);
            var files = Corpus.Files().Where(f => Corpus.KnownGapReason(f) == null).ToList();
            var chosen = new List<string>();
            while (chosen.Count < 20)
            {
                var f = files[random.Next(files.Count)];
                if (!chosen.Contains(f))
                {
                    chosen.Add(f);
                }
            }
            var failures = new List<string>();
            var totals = (Updates: 0, Reused: 0, Built: 0, Fallbacks: 0);
            foreach (var path in chosen)
            {
                var options = AdapterOutputTests.OptionsFor(path, editor: true);
                // a difference then names its place (the crash message) besides failing the comparison with the fresh parse
                options.VerifyReuse = true;
                var text = File.ReadAllText(path);
                var doc = XsIdeDocument.Parse(text, options);
                for (int e = 0; e < 50; e++)
                {
                    int count = random.Next(1, 6);
                    int kind = random.Next(3);
                    int start = random.Next(0, Math.Max(1, text.Length - count));
                    var insert = new StringBuilder();
                    for (int c = 0; c < count; c++)
                    {
                        insert.Append(EditAlphabet[random.Next(EditAlphabet.Length)]);
                    }
                    var change = kind switch
                    {
                        0 => new IdeTextChange(start, 0, insert.ToString()),
                        1 => new IdeTextChange(start, Math.Min(count, text.Length - start), ""),
                        _ => new IdeTextChange(start, Math.Min(count, text.Length - start), insert.ToString()),
                    };
                    text = Apply(text, change);
                    var result = doc.Update(new[] { change });
                    Assert.Equal(text, doc.Text);
                    AssertEqualsFresh(doc, result, options, Corpus.ToRelative(path) + " edit " + e + " " + change, failures, ref totals);
                }
            }
            Assert.True(failures.Count == 0, failures.Count + " of " + totals.Updates + " updates fail:\n" + string.Join("\n", failures.Take(20)));
            Assert.Equal(0, totals.Fallbacks);
            Assert.True(totals.Reused > 0, "nothing reused: the fragment path was not used");
        }

        private static IdeParseOptions SkimOptions(string path, string dialect, bool skip) => new IdeParseOptions
        {
            Dialect = dialect,
            VsValues = new[] { "dialect:" + dialect },
            SourcePath = path,
            Blocks = false,
            Locals = false,
            Unsupported = false,
            Comments = true,
            SkipBodies = skip,
        };

        private static string CommentsKey(IdeParseResult r)
            => string.Join("\n", r.Comments.Select(c => c.Text + "|" + c.Line + "|" + c.Column + "|" + c.MultiLine + "|" + c.Inactive));

        /// <summary>SkipBodies reads no body, so Blocks, Locals and Unsupported (which read them) are refused.</summary>
        [Fact]
        public void SkipBodies_RejectsBlocksLocalsUnsupported()
        {
            const string text = "FUNCTION F() AS VOID\r\n    LOCAL x := 1 AS INT\r\n";
            // the valid case: Unsupported has to be off explicitly, its default is on
            var ok = XsIdeDocument.Parse(text, new IdeParseOptions { Unsupported = false, SkipBodies = true });
            Assert.Null(ok.Current.File.Crash);
            Assert.Single(ok.Current.File.Entities);

            var withBlocks = Assert.Throws<ArgumentException>(() => XsIdeDocument.Parse(text, new IdeParseOptions { Unsupported = false, SkipBodies = true, Blocks = true }));
            Assert.Equal("options", withBlocks.ParamName);
            var withLocals = Assert.Throws<ArgumentException>(() => XsIdeDocument.Parse(text, new IdeParseOptions { Unsupported = false, SkipBodies = true, Locals = true }));
            Assert.Equal("options", withLocals.ParamName);
            var withUnsupported = Assert.Throws<ArgumentException>(() => XsIdeDocument.Parse(text, new IdeParseOptions { SkipBodies = true }));
            Assert.Equal("options", withUnsupported.ParamName);
        }

        /// <summary>
        /// The document keeps a private copy of the options: changing the caller's options after Parse
        /// gets neither around the SkipBodies check nor into the document, which skims, and builds no blocks, on every Update.
        /// </summary>
        [Fact]
        public void SkipBodies_OptionsChangedAfterParse_DoNotReachTheDocument()
        {
            const string text = "FUNCTION A() AS INT\r\n    LOCAL x := 1 AS INT\r\n    RETURN x\r\n";
            var vsValues = new System.Collections.Generic.List<string> { "dialect:Core" };
            var options = SkimOptions("", "Core", true);
            options.VsValues = vsValues;
            var doc = XsIdeDocument.Parse(text, options);
            Assert.Equal(1, doc.Current.Stats.SkippedBodies);

            options.Blocks = true;
            options.Locals = true;
            options.Unsupported = true;
            options.SkipBodies = false;
            vsValues.Add("dialect:VO");
            var result = doc.Update(new[] { new IdeTextChange(text.IndexOf("1 AS", StringComparison.Ordinal), 1, "2") });

            Assert.Null(result.File.Crash);
            Assert.Equal(1, result.Stats.SkippedBodies);
            Assert.Empty(result.File.Blocks);
            Assert.Empty(result.File.LocalsByEntity);
            Assert.Single(result.File.Entities);
        }

        /// <summary>The equality gate on the fixtures: the skimmed result is byte-identical to the full one.</summary>
        [Fact]
        public void SkipBodies_FixturesEqualFullParse()
        {
            var fixtures = Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal).ToList();
            Assert.NotEmpty(fixtures);
            int skipped = 0, full = 0;
            foreach (var path in fixtures)
            {
                var dialect = IdeGoldenTests.DialectOf(path);
                var text = File.ReadAllText(path);
                var plain = XsIdeDocument.Parse(text, SkimOptions(path, dialect, false)).Current;
                var skim = XsIdeDocument.Parse(text, SkimOptions(path, dialect, true)).Current;
                var name = Path.GetFileName(path);
                Assert.Null(plain.File.Crash);
                Assert.Null(skim.File.Crash);
                Assert.True(Json(plain.File) == Json(skim.File), name + ": " + FirstDifference(Json(plain.File), Json(skim.File)));
                Assert.True(CommentsKey(plain) == CommentsKey(skim), name + ": comments differ: " + FirstDifference(CommentsKey(plain), CommentsKey(skim)));
                Assert.Equal(plain.IncludeFiles, skim.IncludeFiles);
                Assert.Equal(0, plain.Stats.SkippedBodies + plain.Stats.FullBodies);
                skipped += skim.Stats.SkippedBodies;
                full += skim.Stats.FullBodies;
            }
            Assert.True(skipped + full > 0, "no body was skimmed in any fixture");
        }

        /// <summary>
        /// Update on a skimming document: a full reparse that skims again, no incremental reuse of unparsed
        /// nodes and no fragments, whether the edit lies in a body, adds a member or removes one.
        /// </summary>
        [Fact]
        public void SkipBodies_UpdateParsesFullyAndSkimsAgain()
        {
            const string text = "FUNCTION A() AS INT\r\n    LOCAL x := 1 AS INT\r\n    RETURN x\r\n\r\nFUNCTION B() AS VOID\r\n    RETURN\r\n";
            var options = SkimOptions("", "Core", true);
            var doc = XsIdeDocument.Parse(text, options);
            Assert.Equal(2, doc.Current.Stats.SkippedBodies);
            Assert.False(doc.Current.Stats.Incremental);

            // an edit inside the first body: the incremental parser would take it, a skimming document must not
            int at = text.IndexOf("1 AS", StringComparison.Ordinal);
            var change = new IdeTextChange(at, 1, "2");
            var edited = Apply(text, change);
            var result = doc.Update(new[] { change });
            Assert.Equal(edited, doc.Text);
            Assert.Null(result.File.Crash);
            Assert.False(result.Stats.Incremental);
            Assert.Equal(0, result.Stats.FragmentsReused);
            Assert.Equal(0, result.Stats.FragmentsBuilt);
            Assert.Equal(2, result.Stats.SkippedBodies);
            Assert.Equal(0, result.Stats.FullBodies);
            Assert.Equal(Json(XsIdeDocument.Parse(edited, options).Current.File), Json(result.File));

            // a member with a local function (a full body) added after the bodies, then the first member removed
            var add = new IdeTextChange(edited.Length, 0, "\r\nFUNCTION C() AS VOID\r\n    LOCAL FUNCTION L() AS VOID\r\n    RETURN\r\n    END FUNCTION\r\n    L()\r\n");
            edited = Apply(edited, add);
            result = doc.Update(new[] { add });
            Assert.False(result.Stats.Incremental);
            Assert.Equal(4, result.File.Entities.Count);      // A, B, C and the local function L
            Assert.Equal(2, result.Stats.SkippedBodies);
            Assert.Equal(1, result.Stats.FullBodies);
            Assert.Equal(Json(XsIdeDocument.Parse(edited, options).Current.File), Json(result.File));

            var remove = new IdeTextChange(0, edited.IndexOf("FUNCTION B", StringComparison.Ordinal), "");
            edited = Apply(edited, remove);
            result = doc.Update(new[] { remove });
            Assert.False(result.Stats.Incremental);
            Assert.Equal(3, result.File.Entities.Count);      // B, C and L
            Assert.Equal(1, result.Stats.SkippedBodies);
            Assert.Equal(1, result.Stats.FullBodies);
            Assert.Equal(Json(XsIdeDocument.Parse(edited, options).Current.File), Json(result.File));
        }
    }
}
