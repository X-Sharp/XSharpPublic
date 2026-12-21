//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Text;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The additive lexer-services hook of <see cref="XSharpPreprocessor"/>. A caller that supplies the
    /// services the preprocessor took from its lexer (<see cref="IPPLexerServices"/>) gets the same output as with the lexer, and
    /// the static keyword tables and reclassification of <see cref="XSharpLexer"/> equal the instance ones.
    /// </summary>
    public class PreprocessorHookTests : IDisposable
    {
        private static readonly XSharpDialect[] s_dialects =
        {
            XSharpDialect.Core, XSharpDialect.VO, XSharpDialect.Vulcan, XSharpDialect.Harbour, XSharpDialect.XPP, XSharpDialect.FoxPro,
        };

        private static readonly string[] s_udcFixtures = { "udc_lines", "directives", "preprocessor" };

        /// <summary>The preprocessor runs compared: the compiler constructor (marking off and on) and the rules-only mode constructor.</summary>
        private enum Run
        {
            Compiler,
            Marking,
            RulesOnly,
        }

        public static IEnumerable<object[]> HookCases()
            => from f in s_udcFixtures from r in new[] { Run.Compiler, Run.Marking, Run.RulesOnly } select new object[] { f, (int)r };

        private readonly string _root = Path.Combine(Path.GetTempPath(), "xs-pp-hook-" + Guid.NewGuid().ToString("N"));

        public PreprocessorHookTests()
        {
            Directory.CreateDirectory(_root);
        }

        public void Dispose()
        {
            try
            {
                Directory.Delete(_root, recursive: true);
            }
            catch (IOException)
            {
                // a file still open on a slow machine: the temp folder is cleaned up later
            }
        }

        /// <summary>
        /// Services backed by an <see cref="XSharpLexer"/> as the preprocessor uses it today, but through the hook: the include path
        /// lexes with its own lexer, <see cref="ReclassifyTokens"/> uses the static tables, and the token source is not the
        /// default wrapper, so the hooked branches of the preprocessor run.
        /// </summary>
        private sealed class LexerBackedServices : IPPLexerServices
        {
            private readonly XSharpLexer _lexer;

            internal LexerBackedServices(XSharpLexer lexer, string partition = "hook-test")
            {
                _lexer = lexer;
                IncludeCachePartition = partition;
            }

            internal List<string> Includes { get; } = new List<string>();

            /// <summary>How often <see cref="LexInclude"/> lexed hook.vh (the standard header also comes here on a partition miss).</summary>
            internal int HookIncludes => Includes.Count(f => string.Equals(Path.GetFileName(f), "hook.vh", StringComparison.OrdinalIgnoreCase));

            public bool HasPPIfdefs => _lexer.HasPPIfdefs;

            public string IncludeCachePartition { get; }

            public ITokenSource IncludeTokenSource(IList<IToken> tokens, string sourceName)
                => new ListTokenSource(tokens, sourceName) { TokenFactory = XSharpTokenFactory.Instance };

            public IList<XSharpToken> ReclassifyTokens(IList<XSharpToken> tokens)
                => XSharpLexer.ReclassifyTokens(tokens, XSharpLexer.KeywordTables(_lexer.Options));

            public PPIncludeLex LexInclude(string text, string resolvedFileName, XSharpParseOptions options)
            {
                Includes.Add(resolvedFileName);
                var stream = new AntlrInputStream(text) { name = resolvedFileName };
                var lexer = new XSharpLexer(stream)
                {
                    TokenFactory = XSharpTokenFactory.Instance,
                    Options = options,
                };
                var tokens = new CommonTokenStream(lexer);
                tokens.Fill();
                return new PPIncludeLex(tokens.GetTokens(), lexer.MustBeProcessed, lexer.LexErrors);
            }
        }

        private static string FixtureDialect(string path)
        {
            const string prefix = "// dialect: ";
            var first = File.ReadLines(path).FirstOrDefault() ?? "";
            return first.StartsWith(prefix, StringComparison.Ordinal) ? first.Substring(prefix.Length).Trim() : "Core";
        }

        /// <summary>
        /// Copies <paramref name="fixture"/> and the include it reads into a new folder (the include cache is keyed by the resolved
        /// name, so every run lexes its include itself) and returns the dump of one preprocessor run, with the folder replaced by
        /// <c>&lt;dir&gt;</c>.
        /// </summary>
        private string RunPreprocessor(string fixture, Run run, bool hook, out LexerBackedServices? services)
        {
            var dir = Path.Combine(_root, Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(dir);
            var source = Path.Combine(IdeGoldenTests.FixtureDir, fixture + ".prg");
            var path = Path.Combine(dir, fixture + ".prg");
            File.Copy(source, path);
            File.Copy(Path.Combine(IdeGoldenTests.FixtureDir, "fixture.vh"), Path.Combine(dir, "fixture.vh"));
            var options = LexParity.OptionsFor(FixtureDialect(source), null, false);
            var lexer = XSharpLexer.Create(File.ReadAllText(path), path, options);
            var stream = lexer.GetTokenStream();
            stream.Fill();
            var errors = new List<ParseErrorData>();
            services = hook ? new LexerBackedServices(lexer) : null;
            XSharpPreprocessor pp;
            switch (run)
            {
                case Run.RulesOnly:
                    pp = hook
                        ? new XSharpPreprocessor(services!, stream, options, path, PPMode.RulesOnly, null, errors)
                        : new XSharpPreprocessor(lexer, stream, options, path, PPMode.RulesOnly, null, errors);
                    break;
                default:
                    bool mark = run == Run.Marking;
                    pp = hook
                        ? new XSharpPreprocessor(services!, stream, options, path, Encoding.Unicode, SourceHashAlgorithm.None, errors, markInactiveCode: mark)
                        : new XSharpPreprocessor(lexer, stream, options, path, Encoding.Unicode, SourceHashAlgorithm.None, errors, markInactiveCode: mark);
                    break;
            }
            IList<IToken> result;
            try
            {
                result = pp.PreProcess();
            }
            finally
            {
                pp.Close();
            }
            var sb = new StringBuilder();
            sb.Append("output\n");
            foreach (var t in result)
            {
                AppendToken(sb, t);
            }
            sb.Append("input\n");
            foreach (var t in stream.GetTokens())
            {
                AppendToken(sb, t);
            }
            sb.Append("errors\n");
            foreach (var e in lexer.LexErrors.Concat(errors))
            {
                sb.Append(e.Code.ToString()).Append('\t').Append(e.Node?.Line ?? 0).Append('\t').Append(e.Node?.Column ?? 0).Append('\t')
                    .Append(string.Join("|", (e.Args ?? Array.Empty<object>()).Select(a => Convert.ToString(a, CultureInfo.InvariantCulture)))).Append('\n');
            }
            if (run == Run.RulesOnly)
            {
                var state = pp.State;
                sb.Append("commands ").Append(state.Commands.Count).Append(", translates ").Append(state.Translates.Count).Append('\n');
                foreach (var name in state.Defines.Keys.OrderBy(k => k, StringComparer.Ordinal))
                {
                    sb.Append("define ").Append(name).Append('=').Append(string.Join(" ", state.Defines[name].Select(t => t.Type + ":" + t.Text))).Append('\n');
                }
            }
            return sb.ToString().Replace(dir, "<dir>");
        }

        private static void AppendToken(StringBuilder sb, IToken t)
        {
            var x = t as XSharpToken;
            sb.Append(t.Type).Append('\t').Append(t.Channel).Append('\t').Append(t.Line).Append('\t').Append(t.Column).Append('\t')
                .Append(t.StartIndex).Append('\t').Append(t.StopIndex).Append('\t')
                .Append((t.Text ?? "").Replace("\r", "\\r").Replace("\n", "\\n")).Append('\t')
                .Append(t.TokenSource?.SourceName).Append('\t').Append(x?.SourceName).Append('\t').Append(x?.FromInclude).Append('\n');
        }

        [Theory]
        [MemberData(nameof(HookCases))]
        public void Hook_DefaultServices_SameAsLexer(string fixture, int run)
        {
            var hooked = RunPreprocessor(fixture, (Run)run, hook: true, out var services);
            var plain = RunPreprocessor(fixture, (Run)run, hook: false, out _);
            Assert.Equal(plain, hooked);
            if (fixture == "preprocessor")
            {
                // the hooked run lexed its include through the services (its folder is new, so the include cache had no entry)
                Assert.Contains(services!.Includes, f => string.Equals(Path.GetFileName(f), "fixture.vh", StringComparison.OrdinalIgnoreCase));
            }
        }

        private const string IncludeMain = "#include \"hook.vh\"\r\nx := VALUE\r\n";

        /// <summary>Writes the include with <c>VALUE</c> = <paramref name="value"/>; with <paramref name="keepTime"/> its write time stays as it was.</summary>
        private static void WriteInclude(string path, int value, DateTime? keepTime = null)
        {
            File.WriteAllText(path, "#define VALUE " + value.ToString(CultureInfo.InvariantCulture) + "\r\n");
            if (keepTime != null)
            {
                File.SetLastWriteTime(path, keepTime.Value);
            }
        }

        /// <summary>
        /// Runs the preprocessor over <paramref name="main"/> (which includes hook.vh) with the lexer or with <paramref name="services"/>
        /// and returns the text the include's <c>VALUE</c> became: the include text the run read, from the cache or from disk.
        /// </summary>
        private static string ValueOfRun(string main, Func<XSharpLexer, LexerBackedServices>? services, bool conditionalsOnly = false)
        {
            var options = LexParity.OptionsFor("Core", null, false);
            var lexer = XSharpLexer.Create(IncludeMain, main, options);
            var stream = lexer.GetTokenStream();
            stream.Fill();
            var errors = new List<ParseErrorData>();
            var pp = services == null
                ? new XSharpPreprocessor(lexer, stream, options, main, Encoding.Unicode, SourceHashAlgorithm.None, errors,
                    markInactiveCode: conditionalsOnly, conditionalsOnly: conditionalsOnly)
                : new XSharpPreprocessor(services(lexer), stream, options, main, Encoding.Unicode, SourceHashAlgorithm.None, errors,
                    markInactiveCode: conditionalsOnly, conditionalsOnly: conditionalsOnly);
            IList<IToken> result;
            try
            {
                result = pp.PreProcess();
            }
            finally
            {
                pp.Close();
            }
            Assert.Empty(errors);
            if (conditionalsOnly)
            {
                // a conditionals-only run marks inactive code and replaces nothing
                return "";
            }
            var tokens = result.Where(t => t.Channel == XSharpLexer.DefaultTokenChannel).ToList();
            int assign = tokens.FindIndex(t => t.Type == XSharpLexer.ASSIGN_OP);
            Assert.True(assign >= 0);
            return tokens[assign + 1].Text;
        }

        /// <summary>
        /// An include cache entry and its clones carry the file's write time from one file query; a hit needs the same write
        /// time, another one drops the entry; a name that is no file has <see cref="DateTime.MinValue"/>.
        /// </summary>
        [Fact]
        public void IncludeCache_WriteTime_OneQuery()
        {
            var dir = Path.Combine(_root, "writetime");
            Directory.CreateDirectory(dir);
            var include = Path.Combine(dir, "time.vh");
            File.WriteAllText(include, "#define TIME 1\r\n");
            const string partition = "oi260-test";
            bool newFile = false;
            var entry = XSharpPreprocessor.PPIncludeFile.Add(include, new List<IToken>(), SourceText.From(""), false, ref newFile, partition);
            Assert.True(newFile);
            Assert.Equal(File.GetLastWriteTime(include), entry.LastWritten);

            var hit = XSharpPreprocessor.PPIncludeFile.Get(include, partition);
            Assert.NotNull(hit);
            Assert.NotSame(entry, hit);
            Assert.Equal(entry.LastWritten, hit.LastWritten);

            File.SetLastWriteTime(include, entry.LastWritten.AddSeconds(10));
            Assert.Null(XSharpPreprocessor.PPIncludeFile.Get(include, partition));
            Assert.Null(XSharpPreprocessor.PPIncludeFile.Get(include, partition));

            var missing = Path.Combine(dir, "missing.vh");
            Assert.Equal(DateTime.MinValue, XSharpPreprocessor.PPIncludeFile.Add(missing, new List<IToken>(), SourceText.From(""), false, ref newFile, partition).LastWritten);
            Assert.NotNull(XSharpPreprocessor.PPIncludeFile.Get(missing, partition));
            Assert.Equal(DateTime.MinValue, XSharpPreprocessor.PPIncludeFile.Add("bad\0name.vh", new List<IToken>(), SourceText.From(""), false, ref newFile, partition).LastWritten);
        }

        /// <summary>
        /// A hooked and an unhooked run on the same include in one process do not share include cache entries: each lexes the include
        /// itself the first time, the lexer's own path keeps hitting today's cache, the hooked path its own partition. A cache hit is
        /// seen by changing the file while keeping its write time (the cache then returns the old text).
        /// </summary>
        [Fact]
        public void IncludeCache_HookedAndUnhooked_OwnEntries()
        {
            var dir = Path.Combine(_root, "cache");
            Directory.CreateDirectory(dir);
            var main = Path.Combine(dir, "main.prg");
            var include = Path.Combine(dir, "hook.vh");
            File.WriteAllText(main, IncludeMain);
            WriteInclude(include, 1);
            var written = File.GetLastWriteTime(include);

            Assert.Equal("1", ValueOfRun(main, null));
            WriteInclude(include, 2, written);
            // the lexer's path hits today's cache (plain file name key)
            Assert.Equal("1", ValueOfRun(main, null));
            Assert.NotNull(XSharpPreprocessor.PPIncludeFile.Get(include));

            // the hooked path does not see that entry: it lexes the include itself (the text on disk)
            var first = new List<LexerBackedServices>();
            Assert.Equal("2", ValueOfRun(main, l => { var s = new LexerBackedServices(l); first.Add(s); return s; }));
            Assert.Equal(1, first[0].HookIncludes);
            Assert.NotNull(XSharpPreprocessor.PPIncludeFile.Get(include, "hook-test"));

            WriteInclude(include, 3, written);
            // the hooked path hits its own partition
            var second = new List<LexerBackedServices>();
            Assert.Equal("2", ValueOfRun(main, l => { var s = new LexerBackedServices(l); second.Add(s); return s; }));
            Assert.Equal(0, second[0].HookIncludes);
            // another partition is apart from both
            var other = new List<LexerBackedServices>();
            Assert.Equal("3", ValueOfRun(main, l => { var s = new LexerBackedServices(l, "hook-other"); other.Add(s); return s; }));
            Assert.Equal(1, other[0].HookIncludes);
            // and the lexer's path still has its own entry
            Assert.Equal("1", ValueOfRun(main, null));
        }

        /// <summary>
        /// The conditionals-only include cache (light results) is partitioned too: after an unhooked conditionals-only run recorded
        /// the include, a hooked conditionals-only run still lexes the include through its services.
        /// </summary>
        [Fact]
        public void LightIncludeCache_HookedRun_DoesNotReuseUnhookedResult()
        {
            var dir = Path.Combine(_root, "light");
            Directory.CreateDirectory(dir);
            var main = Path.Combine(dir, "main.prg");
            var include = Path.Combine(dir, "hook.vh");
            File.WriteAllText(main, IncludeMain);
            WriteInclude(include, 1);

            ValueOfRun(main, null, conditionalsOnly: true);
            ValueOfRun(main, null, conditionalsOnly: true);
            var services = new List<LexerBackedServices>();
            ValueOfRun(main, l => { var s = new LexerBackedServices(l, "hook-light"); services.Add(s); return s; }, conditionalsOnly: true);
            Assert.Equal(1, services[0].HookIncludes);
        }

        [Fact]
        public void Services_WithoutPartition_Rejected()
        {
            var options = LexParity.OptionsFor("Core", null, false);
            var lexer = XSharpLexer.Create("", "", options);
            var stream = lexer.GetTokenStream();
            foreach (var partition in new[] { null, "" })
            {
                Assert.Throws<ArgumentException>(() => new XSharpPreprocessor(new LexerBackedServices(lexer, partition!), stream, options, "",
                    Encoding.Unicode, SourceHashAlgorithm.None, new List<ParseErrorData>()));
                Assert.Throws<ArgumentException>(() => new XSharpPreprocessor(new LexerBackedServices(lexer, partition!), stream, options, "",
                    PPMode.RulesOnly, null, new List<ParseErrorData>()));
            }
            Assert.Throws<ArgumentNullException>(() => new PPIncludeLex(null!, false, new List<ParseErrorData>()));
            Assert.Throws<ArgumentNullException>(() => new PPIncludeLex(new List<IToken>(), false, null!));
        }

        public static IEnumerable<object[]> TableCases()
            => from d in s_dialects from macro in new[] { false, true } select new object[] { d, macro };

        private static XSharpParseOptions OptionsFor(XSharpDialect dialect, bool macroScript)
        {
            var options = XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = dialect });
            return macroScript ? options.WithMacroScript(true) : options;
        }

        [Theory]
        [MemberData(nameof(TableCases))]
        public void KeywordTables_Static_SameAsInstance(XSharpDialect dialect, bool macroScript)
        {
            var options = OptionsFor(dialect, macroScript);
            Assert.Equal(dialect, options.Dialect);
            var lexer = XSharpLexer.Create("", "", options);
            var tables = XSharpLexer.KeywordTables(options);
            Assert.Equal(lexer.KwIds.OrderBy(e => e.Key, StringComparer.Ordinal), tables.KwIds.OrderBy(e => e.Key, StringComparer.Ordinal));
            Assert.Equal(lexer.SymPPIds.OrderBy(e => e.Key, StringComparer.Ordinal), tables.SymPPIds.OrderBy(e => e.Key, StringComparer.Ordinal));
            Assert.Same(options, tables.Options);
        }

        /// <summary>
        /// The macro lexer and the file lexer of one dialect keep their own keyword tables in one process, whichever comes first: the
        /// macro table is the shorter one, the file table has the entity keywords.
        /// </summary>
        [Theory]
        [MemberData(nameof(Dialects))]
        public void KeywordTables_MacroAndFileLexer_KeepTheirOwnTable(XSharpDialect dialect)
        {
            var macro = XSharpLexer.KeywordTables(OptionsFor(dialect, macroScript: true));
            var file = XSharpLexer.KeywordTables(OptionsFor(dialect, macroScript: false));
            Assert.True(macro.KwIds.Count < file.KwIds.Count);
            Assert.True(file.KwIds.ContainsKey("FUNCTION"));
            Assert.Equal(macro.KwIds.Count, XSharpLexer.KeywordTables(OptionsFor(dialect, macroScript: true)).KwIds.Count);
        }

        public static IEnumerable<object[]> Dialects() => from d in s_dialects select new object[] { d };

        /// <summary>Texts whose identifiers become keywords (positional ones included), DOT cases and a macro.</summary>
        private static readonly string[] s_reclassifyTexts =
        {
            "FUNCTION Foo() AS INT\r\nLOCAL x AS STRING\r\nRETURN 1\r\n",
            "CLASS Bar INHERIT Baz\r\nPROPERTY Name AS STRING AUTO\r\nEND CLASS\r\n",
            "x := String.Empty\r\ny := Self.Value\r\nz := local.Next\r\nBEGIN SEQUENCE\r\nEND SEQUENCE\r\n",
            "? __ENTITY__, __VO2__\r\nDEFINE CLASS Foo AS Custom\r\nENDDEFINE\r\nFOR EACH x IN y\r\nNEXT\r\n",
        };

        public static IEnumerable<object[]> ReclassifyCases()
            => from d in s_dialects from i in Enumerable.Range(0, s_reclassifyTexts.Length) select new object[] { d, i };

        /// <summary>The default-channel tokens of <paramref name="text"/> with every keyword turned back into an ID (as on preprocessor lines).</summary>
        private static List<XSharpToken> AsIdentifiers(string text, XSharpParseOptions options)
        {
            var lexer = XSharpLexer.Create(text, "", options);
            var stream = lexer.GetTokenStream();
            var result = new List<XSharpToken>();
            foreach (XSharpToken t in stream.GetTokens())
            {
                if (t.Type == XSharpLexer.EOF)
                {
                    continue;
                }
                var copy = new XSharpToken(t);
                if (XSharpLexer.IsKeyword(copy.Type) || copy.Type == XSharpLexer.MACRO)
                {
                    copy.Type = XSharpLexer.ID;
                }
                result.Add(copy);
            }
            return result;
        }

        [Theory]
        [MemberData(nameof(ReclassifyCases))]
        public void ReclassifyTokens_Static_SameAsInstance(XSharpDialect dialect, int text)
        {
            var options = OptionsFor(dialect, false);
            var instanceTokens = AsIdentifiers(s_reclassifyTexts[text], options);
            var staticTokens = AsIdentifiers(s_reclassifyTexts[text], options);
            // a lexer whose own text has no macro: the instance method flags the macros it reclassifies
            var lexer = XSharpLexer.Create("x := 1\r\n", "", options);
            lexer.GetTokenStream();
            Assert.False(lexer.HasPPMacros);
            var fromInstance = lexer.ReclassifyTokens(instanceTokens);
            var fromStatic = XSharpLexer.ReclassifyTokens(staticTokens, XSharpLexer.KeywordTables(options));
            Assert.Same(instanceTokens, fromInstance);
            Assert.Same(staticTokens, fromStatic);
            Assert.Equal(fromInstance.Select(t => (t.Type, t.Text)), fromStatic.Select(t => (t.Type, t.Text)));
            Assert.Contains(fromStatic, t => XSharpLexer.IsKeyword(t.Type));
            bool macro = fromInstance.Any(t => t.Type == XSharpLexer.MACRO);
            Assert.Equal(macro, lexer.HasPPMacros);
            Assert.Equal(macro, lexer.HasPreprocessorTokens);
        }
    }
}
