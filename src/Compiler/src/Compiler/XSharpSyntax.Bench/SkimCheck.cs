//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Text.Json;
using System.Text.Json.Nodes;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Bench
{
    /// <summary>
    /// XSharp.Syntax.Bench --skim-check &lt;folder|corpus&gt; --out &lt;json&gt; [--dialect Core|VO|XPP|Harbour|FoxPro] [--nostddefs]:
    /// the equality gate of the skimming walker parse. Per file it parses with the options of the code model walker (Blocks,
    /// Locals and Unsupported off, Comments on), once in full and once with <see cref="IdeParseOptions.SkipBodies"/>, and finds a
    /// difference when the <see cref="IdeJson"/> of the two files, their comments or their include files differ, when the
    /// skimmed tree's <c>ToFullString()</c> is not the source, or when <c>SkippedBodies + FullBodies</c> is not the number of
    /// entity bodies of the full parse. The JSON holds counts and, per differing file, only its index in the sorted file list, the
    /// kind of the difference and the first differing JSON line: no path and no text, so the result of a code base outside the
    /// repository can be recorded. Exit code 0 when there is no difference and no crash, 1 otherwise, 2 for a bad command line.
    /// <c>corpus</c> is <see cref="BenchCorpus.Files"/>; a folder is its files with the extension .prg exactly, below it.
    /// <c>--nostddefs</c> adds the option values of a project that compiles without the standard header
    /// (nostddefs+, d:DEBUG;TRACE).
    /// </summary>
    public static class SkimCheck
    {
        /// <summary>The kinds of difference, in the order the check looks for them.</summary>
        private const string Json = "json", Comments = "comments", Includes = "includes", Text = "text", BodyCount = "bodyCount";

        /// <summary>The outcome of one file: <see cref="Crashed"/>, else a difference when <see cref="Reason"/> is not null.</summary>
        private sealed class FileResult
        {
            public bool Crashed;
            public string? Reason;
            public int Line;
            public int Skipped;
            public int Full;
            public int Statements;
            public int Claimed;
            public int Asked;
            public int MatcherRuns;
        }

        public static int Execute(string[] args)
        {
            var target = Program.Value(args, "--skim-check");
            var outFile = Program.Value(args, "--out");
            var dialect = Program.Value(args, "--dialect");
            if (string.IsNullOrEmpty(target) || target.StartsWith("--", StringComparison.Ordinal) || string.IsNullOrEmpty(outFile) ||
                (Program.Has(args, "--dialect") && (dialect == null || !XsIdeDocument.Supports(dialect))))
            {
                Console.Error.WriteLine("--skim-check needs <folder|corpus>, --out <json> and, when given, --dialect Core|VO|XPP|Harbour|FoxPro");
                return 2;
            }
            if (!Program.TryNativeLexer(args, out var nativeLexer, out var lexerError))
            {
                Console.Error.WriteLine("--skim-check: " + lexerError);
                return 2;
            }
            bool corpus = string.Equals(target, "corpus", StringComparison.Ordinal);
            if (!corpus && !Directory.Exists(target))
            {
                Console.Error.WriteLine("--skim-check: the folder does not exist (and is not 'corpus')");
                return 2;
            }
            // the canonical name, so the options of the walker are built from "Core", "VO", "XPP", "Harbour" or "FoxPro" whatever the case on the command line
            dialect = dialect == null ? null : CanonicalDialect(dialect);
            bool noStdDefs = Program.Has(args, "--nostddefs");
            var files = corpus ? BenchCorpus.Files() : FolderFiles(target);
            var watch = Stopwatch.StartNew();
            var json = Run(files, dialect, noStdDefs, nativeLexer);
            watch.Stop();
            var directory = Path.GetDirectoryName(Path.GetFullPath(outFile));
            if (!string.IsNullOrEmpty(directory))
            {
                Directory.CreateDirectory(directory);
            }
            File.WriteAllText(outFile, json.ToJsonString(new JsonSerializerOptions { WriteIndented = true }));
            Console.WriteLine("files " + json["files"] + ", equal " + json["equal"] + ", different " + json["different"] + ", crashes " + json["crashes"] +
                ", skippedBodies " + json["skippedBodies"] + ", fullBodies " + json["fullBodies"] + ", " + watch.Elapsed.TotalSeconds.ToString("F1", System.Globalization.CultureInfo.InvariantCulture) + " s");
            Console.WriteLine("written: " + outFile);
            return (int)json["different"]! == 0 && (int)json["crashes"]! == 0 ? 0 : 1;
        }

        /// <summary>
        /// The files with the extension .prg exactly below <paramref name="folder"/>, sorted by path (ordinal). The wildcard *.prg
        /// alone is not enough: on Windows it also matches longer extensions that start with .prg.
        /// </summary>
        public static IReadOnlyList<string> FolderFiles(string folder)
            => Directory.EnumerateFiles(Path.GetFullPath(folder), "*.prg", SearchOption.AllDirectories)
                .Where(f => string.Equals(Path.GetExtension(f), ".prg", StringComparison.OrdinalIgnoreCase))
                .OrderBy(f => f, StringComparer.Ordinal)
                .ToList();

        /// <summary>
        /// Checks every file of <paramref name="files"/> (index = position in the list). <paramref name="dialect"/> is Core, VO, XPP, Harbour or FoxPro
        /// for all files, or null for <see cref="BenchCorpus.DialectFor"/> of each.
        /// </summary>
        public static JsonObject Run(IReadOnlyList<string> files, string? dialect, bool noStdDefs, bool nativeLexer = true)
        {
            int equal = 0, different = 0, crashes = 0;
            long skipped = 0, full = 0, statements = 0, claimed = 0, asked = 0, matcherRuns = 0;
            var differences = new JsonArray();
            var crashed = new JsonArray();
            int clears0 = XsUdcRuleSets.TableClears, layers0 = XsUdcRuleSets.FileLayersBuilt;
            double buildMs0 = XsUdcRuleSets.BuildMilliseconds;
            int headers0 = XsUdcRuleSets.HeaderLayersBuilt;
            double headerMs0 = XsUdcRuleSets.HeaderBuildMilliseconds;
            double jitMs0 = XsUdcRuleSets.BuildJitMilliseconds;
            int includeLexes0 = XsNativeLexerServices.IncludeLexes;
            double includeLexMs0 = XsNativeLexerServices.IncludeLexMilliseconds;
            double headerRunMs0 = XsHeaderCache.RunMilliseconds;
            double includeNameMs0 = XsHeaderCache.IncludeNameMilliseconds;
            double firstFileMs = 0;
            var watch = System.Diagnostics.Stopwatch.StartNew();
            for (int i = 0; i < files.Count; i++)
            {
                if (i == 1)
                {
                    firstFileMs = watch.Elapsed.TotalMilliseconds;
                }
                var result = Check(files[i], dialect ?? (BenchCorpus.DialectFor(files[i]) == LanguageService.CodeAnalysis.XSharp.XSharpDialect.VO ? "VO" : "Core"), noStdDefs, nativeLexer);
                if (result.Crashed)
                {
                    // the partial counts of a crashed file stay out of the totals
                    crashes++;
                    crashed.Add(i);
                }
                else
                {
                    skipped += result.Skipped;
                    full += result.Full;
                    statements += result.Statements;
                    claimed += result.Claimed;
                    asked += result.Asked;
                    matcherRuns += result.MatcherRuns;
                    if (result.Reason != null)
                    {
                        different++;
                        differences.Add(new JsonObject { ["index"] = i, ["reason"] = result.Reason, ["line"] = result.Line });
                    }
                    else
                    {
                        equal++;
                    }
                }
                if ((i + 1) % 5000 == 0)
                {
                    Console.WriteLine("checked " + (i + 1) + " of " + files.Count);
                }
            }
            return new JsonObject
            {
                ["dialect"] = dialect ?? "perFile",
                ["noStdDefs"] = noStdDefs,
                ["nativeLexer"] = nativeLexer,
                ["files"] = files.Count,
                ["equal"] = equal,
                ["different"] = different,
                ["crashes"] = crashes,
                ["skippedBodies"] = skipped,
                ["fullBodies"] = full,
                // the use of the UDC rule-set tables over the run (totals): full-table clears, file layers built, and the
                // time of the header and file layer builds
                ["udcTableClears"] = XsUdcRuleSets.TableClears - clears0,
                ["udcFileLayersBuilt"] = XsUdcRuleSets.FileLayersBuilt - layers0,
                ["udcBuildMs"] = Math.Round(XsUdcRuleSets.BuildMilliseconds - buildMs0, 3),
                // the header layers' part of the two, and the JIT compiler's part of udcBuildMs (the first builds of a process
                // compile the code they run)
                ["udcHeaderLayersBuilt"] = XsUdcRuleSets.HeaderLayersBuilt - headers0,
                ["udcHeaderBuildMs"] = Math.Round(XsUdcRuleSets.HeaderBuildMilliseconds - headerMs0, 3),
                ["udcBuildJitMs"] = Math.Round(XsUdcRuleSets.BuildJitMilliseconds - jitMs0, 3),
                // the include files the native lexer services lexed for a preprocessor run (0 with the switch off: there the file's
                // own lex fills the include cache before a rule-set build reads it)
                ["nativeIncludeLexes"] = XsNativeLexerServices.IncludeLexes - includeLexes0,
                ["nativeIncludeLexMs"] = Math.Round(XsNativeLexerServices.IncludeLexMilliseconds - includeLexMs0, 3),
                // the header cache's runs (switch on: the native evaluation of the standard header, the include names of its
                // files and the probe signature) and their include-name part
                ["headerCacheRunMs"] = Math.Round(XsHeaderCache.RunMilliseconds - headerRunMs0, 3),
                ["headerIncludeNameMs"] = Math.Round(XsHeaderCache.IncludeNameMilliseconds - includeNameMs0, 3),
                // the first file's two parses (in a cold process: the JIT of the lexer, the parser and the preprocessor, the standard
                // header and the first rule-set layers) and all files; the builds above are part of both
                ["firstFileMs"] = Math.Round(files.Count > 1 ? firstFileMs : watch.Elapsed.TotalMilliseconds, 3),
                ["checkMs"] = Math.Round(watch.Elapsed.TotalMilliseconds, 3),
                // the oracle of the full parses: the statements of the trees, the ones the oracle was asked about (the prefilter let
                // them pass), the matcher runs (match cache misses) and the statements claimed as UDC statements
                ["udcStatements"] = statements,
                ["udcAsked"] = asked,
                ["udcMatcherRuns"] = matcherRuns,
                ["udcClaimedStatements"] = claimed,
                ["differences"] = differences,
                ["crashed"] = crashed,
            };
        }

        /// <summary>The canonical spelling of a dialect <see cref="XsIdeDocument.Supports"/> accepts (Core, VO, XPP, Harbour, FoxPro).</summary>
        public static string CanonicalDialect(string dialect)
        {
            foreach (var name in new[] { "VO", "XPP", "Harbour", "FoxPro" })
            {
                if (string.Equals(dialect, name, StringComparison.OrdinalIgnoreCase))
                {
                    return name;
                }
            }
            return "Core";
        }

        /// <summary>The options of the code model walker, with or without skimming.</summary>
        private static IdeParseOptions OptionsFor(string path, string dialect, bool noStdDefs, bool skipBodies, bool nativeLexer)
        {
            var values = new List<string> { "dialect:" + dialect };
            if (noStdDefs)
            {
                values.Add("nostddefs+");
                values.Add("d:DEBUG;TRACE");
            }
            return new IdeParseOptions
            {
                Dialect = dialect,
                VsValues = values,
                SourcePath = path,
                Blocks = false,
                Locals = false,
                Unsupported = false,
                Comments = true,
                SkipBodies = skipBodies,
                NativeLexer = nativeLexer,
            };
        }

        private static FileResult Check(string path, string dialect, bool noStdDefs, bool nativeLexer)
        {
            try
            {
                var text = File.ReadAllText(path);
                var plain = XsIdeDocument.Parse(text, OptionsFor(path, dialect, noStdDefs, skipBodies: false, nativeLexer));
                var skim = XsIdeDocument.Parse(text, OptionsFor(path, dialect, noStdDefs, skipBodies: true, nativeLexer));
                var result = new FileResult { Skipped = skim.Current.Stats.SkippedBodies, Full = skim.Current.Stats.FullBodies };
                if (plain.Current.File.Crash != null || skim.Current.File.Crash != null || plain.Tree == null || skim.Tree == null)
                {
                    result.Crashed = true;
                    return result;
                }
                // the oracle of the full parse (the skimmed parse asks for the statements of the entity bodies it does not skip as well)
                if (plain.Tree.UdcOracle is XsUdcOracle oracle)
                {
                    result.Asked = oracle.Asked;
                    result.MatcherRuns = oracle.MatcherRuns;
                }
                foreach (var node in plain.Tree.Root.DescendantNodes())
                {
                    if (node is StatementSyntax)
                    {
                        result.Statements++;
                        if (node is UdcStatementSyntax)
                        {
                            result.Claimed++;
                        }
                    }
                }
                var plainJson = ToJson(plain.Current.File);
                var skimJson = ToJson(skim.Current.File);
                if (!string.Equals(plainJson, skimJson, StringComparison.Ordinal))
                {
                    result.Reason = Json;
                    result.Line = FirstDifferentLine(plainJson, skimJson);
                }
                else if (!CommentsEqual(plain.Current.Comments, skim.Current.Comments))
                {
                    result.Reason = Comments;
                }
                else if (!plain.Current.IncludeFiles.SequenceEqual(skim.Current.IncludeFiles))
                {
                    result.Reason = Includes;
                }
                else if (!string.Equals(skim.Tree.Root.ToFullString(), text, StringComparison.Ordinal))
                {
                    result.Reason = Text;
                }
                else if (EntityBodies(plain.Tree) != result.Skipped + result.Full)
                {
                    result.Reason = BodyCount;
                }
                return result;
            }
            catch (Exception)
            {
                return new FileResult { Crashed = true };
            }
        }

        private static string ToJson(IdeFile file)
        {
            var writer = new StringWriter();
            IdeJson.Write(file, writer);
            return writer.ToString();
        }

        private static bool CommentsEqual(IReadOnlyList<IdeComment> a, IReadOnlyList<IdeComment> b)
        {
            if (a.Count != b.Count)
            {
                return false;
            }
            for (int i = 0; i < a.Count; i++)
            {
                if (a[i].Text != b[i].Text || a[i].Line != b[i].Line || a[i].Column != b[i].Column ||
                    a[i].MultiLine != b[i].MultiLine || a[i].Inactive != b[i].Inactive)
                {
                    return false;
                }
            }
            return true;
        }

        /// <summary>
        /// The entity bodies of a full parse: the bodies that ParseEntityBody parses (function, procedure, method, access, assign,
        /// constructor, destructor, operator), as ParserSkimTests counts them.
        /// </summary>
        private static int EntityBodies(XsSyntaxTree tree)
        {
            int count = 0;
            foreach (var node in tree.Root.DescendantNodes())
            {
                StatementBlockSyntax? body = node switch
                {
                    FunctionDeclarationSyntax f => f.Body,
                    MethodDeclarationSyntax m => m.Body,
                    FoxMethodSyntax fm => fm.Body,
                    ConstructorDeclarationSyntax c => c.Body,
                    DestructorDeclarationSyntax d => d.Body,
                    OperatorDeclarationSyntax o => o.Body,
                    _ => null,
                };
                if (body != null)
                {
                    count++;
                }
            }
            return count;
        }

        /// <summary>The 1-based number of the first line (separated by LF) in which the texts differ, 0 when they are equal.</summary>
        public static int FirstDifferentLine(string expected, string actual)
        {
            if (string.Equals(expected, actual, StringComparison.Ordinal))
            {
                return 0;
            }
            var e = expected.Split('\n');
            var a = actual.Split('\n');
            int common = Math.Min(e.Length, a.Length);
            for (int i = 0; i < common; i++)
            {
                if (!string.Equals(e[i], a[i], StringComparison.Ordinal))
                {
                    return i + 1;
                }
            }
            return common + 1;
        }
    }
}
