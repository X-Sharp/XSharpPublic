//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Text.Json;
using System.Text.Json.Nodes;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Shared;

namespace XSharp.Syntax.Bench
{
    /// <summary>
    /// The command line of the two UDC and token parity modes, shared: <c>&lt;folder|corpus|fixtures&gt; --out &lt;json&gt;
    /// [--dialect own|Core|VO|Vulcan|Harbour|XPP|FoxPro|all] [--nostddefs]</c> as for <see cref="LexParityCheck"/> (its file lists and
    /// the options of <see cref="LexParity.OptionsFor"/>).
    /// </summary>
    internal sealed class ParityArguments
    {
        internal string Target = "";
        internal string Out = "";
        internal IReadOnlyList<string> Dialects = Array.Empty<string>();
        internal bool NoStdDefs;
        internal IReadOnlyList<LexParityCheck.Input> Files = Array.Empty<LexParityCheck.Input>();

        /// <summary>The arguments of <paramref name="mode"/> (e.g. <c>--udc-parity</c>); null after an error message on stderr.</summary>
        internal static ParityArguments? Parse(string[] args, string mode)
        {
            var target = Program.Value(args, mode);
            var outFile = Program.Value(args, "--out");
            var dialect = Program.Value(args, "--dialect") ?? LexParity.Own;
            var names = string.Equals(dialect, "all", StringComparison.OrdinalIgnoreCase)
                ? LexParity.Dialects.ToList()
                : LexParity.Dialects.Where(d => string.Equals(d, dialect, StringComparison.OrdinalIgnoreCase)).ToList();
            if (string.IsNullOrEmpty(target) || target.StartsWith("--", StringComparison.Ordinal) || string.IsNullOrEmpty(outFile) ||
                outFile.StartsWith("--", StringComparison.Ordinal) || names.Count == 0)
            {
                Console.Error.WriteLine(mode + " needs <folder|corpus|fixtures>, --out <json> and, when given, --dialect own|Core|VO|Vulcan|Harbour|XPP|FoxPro|all");
                return null;
            }
            bool corpus = string.Equals(target, "corpus", StringComparison.Ordinal);
            bool fixtures = string.Equals(target, "fixtures", StringComparison.Ordinal);
            if (!corpus && !fixtures && !Directory.Exists(target))
            {
                Console.Error.WriteLine(mode + ": the folder does not exist (and is not 'corpus' or 'fixtures')");
                return null;
            }
            return new ParityArguments
            {
                Target = corpus ? "corpus" : fixtures ? "fixtures" : "folder",
                Out = outFile,
                Dialects = names,
                NoStdDefs = Program.Has(args, "--nostddefs"),
                Files = corpus ? LexParityCheck.CorpusList() : fixtures ? LexParityCheck.FixtureList() : LexParityCheck.FolderList(target),
            };
        }

        /// <summary>The files of one run with their options: <c>own</c> each file's dialect and option values, otherwise the dialect alone.</summary>
        internal List<(string Path, XSharpParseOptions Options)> Inputs(string dialect)
        {
            var cache = new Dictionary<string, XSharpParseOptions>(StringComparer.Ordinal);
            bool own = dialect == LexParity.Own;
            var result = new List<(string Path, XSharpParseOptions Options)>(Files.Count);
            foreach (var f in Files)
            {
                var d = own ? f.Dialect : dialect;
                var values = own ? f.Values : Array.Empty<string>();
                var key = d + "\t" + string.Join("\t", values);
                if (!cache.TryGetValue(key, out var options))
                {
                    options = LexParity.OptionsFor(d, values, NoStdDefs);
                    cache[key] = options;
                }
                result.Add((f.Path, options));
            }
            return result;
        }

        internal static void Write(string outFile, JsonObject json)
        {
            var directory = Path.GetDirectoryName(Path.GetFullPath(outFile));
            if (!string.IsNullOrEmpty(directory))
            {
                Directory.CreateDirectory(directory);
            }
            File.WriteAllText(outFile, json.ToJsonString(new JsonSerializerOptions { WriteIndented = true }));
            Console.WriteLine("written: " + outFile);
        }
    }

    /// <summary>
    /// XSharp.Syntax.Bench --udc-parity &lt;folder|corpus|fixtures&gt; --out &lt;json&gt; [--dialect own|Core|VO|Vulcan|Harbour|XPP|FoxPro|all]
    /// [--nostddefs] [--all-statements]: the UDC results of every file with <c>XSharpLexer</c>'s tokens and with the native
    /// producer's are equal (<see cref="UdcParity.CheckFile"/>: the directive walk, the open-comment check, the header layer once per header
    /// key with its include names and the first header run, the file layer, and the matches of every statement the prefilter lets
    /// through, or of every statement with <c>--all-statements</c>). The JSON holds counts and, per difference, the dialect, the index of
    /// the file and the check (the word before the first ':'), no path and no text; the console shows the first difference per file.
    /// Exit code 0 when no file differs and no check crashed, 1 otherwise, 2 for a bad command line.
    /// </summary>
    public static class UdcParityCheck
    {
        private const int MaxListedDifferences = 1000;

        public static int Execute(string[] args)
        {
            var arguments = ParityArguments.Parse(args, "--udc-parity");
            if (arguments == null)
            {
                return 2;
            }
            bool allStatements = Program.Has(args, "--all-statements");
            var watch = Stopwatch.StartNew();
            var runs = new JsonArray();
            var differences = new JsonArray();
            long different = 0, crashes = 0, statements = 0, marked = 0, withDirectives = 0, withRules = 0, brokenDirective = 0;
            foreach (var dialect in arguments.Dialects)
            {
                var results = UdcParity.CheckFiles(arguments.Inputs(dialect), allStatements);
                long runDifferent = 0, runCrashes = 0, runStatements = 0, runMarked = 0, runDirectives = 0, runRules = 0, runBroken = 0;
                for (int i = 0; i < results.Length; i++)
                {
                    var r = results[i];
                    if (r.Crash != null)
                    {
                        runCrashes++;
                        Console.WriteLine(dialect + " #" + i + ": crash " + r.Crash);
                        Add(differences, dialect, i, "crash");
                        continue;
                    }
                    runStatements += r.Statements;
                    runMarked += r.MarkedStatements;
                    runDirectives += r.Directives > 0 ? 1 : 0;
                    runRules += r.HasRules ? 1 : 0;
                    if (r.BrokenDirective)
                    {
                        // today's build fails on a broken line of an include, the native one drops the line
                        runBroken++;
                        Add(differences, dialect, i, "brokendirective-include");
                    }
                    if (r.Difference != null)
                    {
                        runDifferent++;
                        Console.WriteLine(dialect + " #" + i + ": " + r.Difference);
                        int colon = r.Difference.IndexOf(':');
                        Add(differences, dialect, i, colon > 0 ? r.Difference.Substring(0, colon) : r.Difference);
                    }
                }
                runs.Add(new JsonObject
                {
                    ["dialect"] = dialect,
                    ["files"] = results.Length,
                    ["filesWithDirectives"] = runDirectives,
                    ["filesWithRules"] = runRules,
                    ["statements"] = runStatements,
                    ["markedStatements"] = runMarked,
                    ["different"] = runDifferent,
                    ["brokenDirective"] = runBroken,
                    ["crashes"] = runCrashes,
                });
                Console.WriteLine(dialect + ": files " + results.Length + ", with directives " + runDirectives + ", with rules " + runRules + ", statements " + runStatements +
                    " (marked " + runMarked + "), different " + runDifferent + ", brokenDirective " + runBroken + ", crashes " + runCrashes);
                different += runDifferent;
                brokenDirective += runBroken;
                crashes += runCrashes;
                statements += runStatements;
                marked += runMarked;
                withDirectives += runDirectives;
                withRules += runRules;
            }
            watch.Stop();
            var json = new JsonObject
            {
                ["target"] = arguments.Target,
                ["dialect"] = arguments.Dialects.Count == 1 ? arguments.Dialects[0] : "all",
                ["noStdDefs"] = arguments.NoStdDefs,
                ["allStatements"] = allStatements,
                ["files"] = arguments.Files.Count,
                ["filesWithDirectives"] = withDirectives,
                ["filesWithRules"] = withRules,
                ["statements"] = statements,
                ["markedStatements"] = marked,
                ["different"] = different,
                ["brokenDirective"] = brokenDirective,
                ["crashes"] = crashes,
                ["seconds"] = Math.Round(watch.Elapsed.TotalSeconds, 1),
                ["runs"] = runs,
                ["differences"] = differences,
            };
            ParityArguments.Write(arguments.Out, json);
            Console.WriteLine("files " + arguments.Files.Count + ", runs " + arguments.Dialects.Count + ", statements " + statements + " (marked " + marked + "), different " +
                different + ", brokenDirective " + brokenDirective + ", crashes " + crashes + ", " + watch.Elapsed.TotalSeconds.ToString("F1", CultureInfo.InvariantCulture) + " s");
            return different == 0 && crashes == 0 ? 0 : 1;
        }

        private static void Add(JsonArray differences, string dialect, int index, string check)
        {
            if (differences.Count < MaxListedDifferences)
            {
                differences.Add(new JsonObject { ["dialect"] = dialect, ["index"] = index, ["check"] = check });
            }
        }
    }
}
