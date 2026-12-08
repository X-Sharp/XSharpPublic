//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Diagnostics;
using System.Globalization;
using System.Text.Json.Nodes;
using XSharp.Syntax.Shared;

namespace XSharp.Syntax.Bench
{
    /// <summary>
    /// XSharp.Syntax.Bench --token-parity &lt;folder|corpus|fixtures&gt; --out &lt;json&gt; [--dialect own|Core|VO|Vulcan|Harbour|XPP|FoxPro|all]
    /// [--nostddefs]: for every file the <c>XSharpToken</c>s of <c>XsAntlrTokens.Produce</c> against those of
    /// <c>XSharpLexer.Create(...).GetTokenStream()</c>, field by field, and the lexer's three flags (<see cref="TokenParity.CheckFile"/>).
    /// The JSON holds counts and, per difference, the dialect, the index of the file and the token index, no path and no text; the console
    /// shows the first differing token per file. Exit code 0 when no file differs and no check crashed, 1 otherwise, 2 for a bad command line.
    /// </summary>
    public static class TokenParityCheck
    {
        private const int MaxListedDifferences = 1000;

        public static int Execute(string[] args)
        {
            var arguments = ParityArguments.Parse(args, "--token-parity");
            if (arguments == null)
            {
                return 2;
            }
            var watch = Stopwatch.StartNew();
            var runs = new JsonArray();
            var differences = new JsonArray();
            long different = 0, crashes = 0, tokens = 0;
            foreach (var dialect in arguments.Dialects)
            {
                var results = TokenParity.CheckFiles(arguments.Inputs(dialect));
                long runDifferent = 0, runCrashes = 0, runTokens = 0;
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
                    runTokens += r.Tokens;
                    if (r.Difference != null)
                    {
                        runDifferent++;
                        Console.WriteLine(dialect + " #" + i + ": " + r.Difference);
                        int colon = r.Difference.IndexOf(':');
                        Add(differences, dialect, i, colon > 0 ? r.Difference.Substring(0, colon) : r.Difference.Split(' ')[0]);
                    }
                }
                runs.Add(new JsonObject
                {
                    ["dialect"] = dialect,
                    ["files"] = results.Length,
                    ["tokens"] = runTokens,
                    ["different"] = runDifferent,
                    ["crashes"] = runCrashes,
                });
                Console.WriteLine(dialect + ": files " + results.Length + ", tokens " + runTokens + ", different " + runDifferent + ", crashes " + runCrashes);
                different += runDifferent;
                crashes += runCrashes;
                tokens += runTokens;
            }
            watch.Stop();
            var json = new JsonObject
            {
                ["target"] = arguments.Target,
                ["dialect"] = arguments.Dialects.Count == 1 ? arguments.Dialects[0] : "all",
                ["noStdDefs"] = arguments.NoStdDefs,
                ["files"] = arguments.Files.Count,
                ["tokens"] = tokens,
                ["different"] = different,
                ["crashes"] = crashes,
                ["seconds"] = Math.Round(watch.Elapsed.TotalSeconds, 1),
                ["runs"] = runs,
                ["differences"] = differences,
            };
            ParityArguments.Write(arguments.Out, json);
            Console.WriteLine("files " + arguments.Files.Count + ", runs " + arguments.Dialects.Count + ", tokens " + tokens + ", different " + different + ", crashes " +
                crashes + ", " + watch.Elapsed.TotalSeconds.ToString("F1", CultureInfo.InvariantCulture) + " s");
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
