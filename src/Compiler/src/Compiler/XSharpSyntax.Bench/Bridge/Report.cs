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
using System.Text.Json;
using System.Text.Json.Nodes;
using XSharp.Syntax.Shared;
using XSharp.Syntax.Bridge;

namespace XSharp.Syntax.Bench.Bridge
{
    /// <summary>
    /// The output of --bridge-trees: summary.json (counts per file status and unit result, main metric without the
    /// blank-line units, difference classes and not-bridged kinds by frequency, times), files.tsv (one line per file),
    /// differences.tsv (one line per different unit: file, line, class, path, detail) and notbridged.tsv. Paths are written as
    /// given (repo-relative for the repo corpus); outputs of external code bases belong outside the repository.
    /// </summary>
    internal static class Report
    {
        public static string Write(string outDir, string target, IReadOnlyList<LexParityCheck.Input> files, FileResult[] results, double seconds, int runs)
        {
            string Rel(string p) => target == "corpus" || target == "fixtures" ? CorpusFiles.ToRelative(p) : Path.GetRelativePath(target, p).Replace('\\', '/');
            var compared = results.Where(r => r.Status == FileStatus.Compared).ToList();
            var units = compared.SelectMany(r => r.Units).ToList();
            var main = units.Where(u => u.Kind != "eos" && u.Kind != "Clseos").ToList();
            int bridgedUnits = main.Count(u => u.Result != UnitResult.NotBridged);
            int identicalUnits = main.Count(u => u.Result == UnitResult.Identical);
            int fullyBridged = compared.Count(r => r.Units.All(u => u.Result != UnitResult.NotBridged));
            int identicalFiles = compared.Count(r => r.Units.All(u => u.Result == UnitResult.Identical));
            int stringTreeEqual = compared.Count(r => r.StringTreeEqual == true);
            int stringTreeEqualButDifferent = compared.Count(r => r.StringTreeEqual == true && r.Units.Any(u => u.Result == UnitResult.Different));

            var classes = main.Where(u => u.Result == UnitResult.Different).GroupBy(u => u.Key)
                .Select(g => new { Key = g.Key, Units = g.Count(), Files = results.Count(r => r.Units.Any(u => u.Result == UnitResult.Different && u.Key == g.Key)) })
                .OrderByDescending(c => c.Units).ToList();
            var gaps = main.Where(u => u.Result == UnitResult.NotBridged).GroupBy(u => u.Key)
                .Select(g => new { Key = g.Key, Units = g.Count() }).OrderByDescending(c => c.Units).ToList();
            var perKind = main.GroupBy(u => u.Kind).Select(g => new
            {
                Kind = g.Key,
                Units = g.Count(),
                Identical = g.Count(u => u.Result == UnitResult.Identical),
                Different = g.Count(u => u.Result == UnitResult.Different),
                NotBridged = g.Count(u => u.Result == UnitResult.NotBridged),
            }).OrderByDescending(k => k.Units).ToList();

            double Sum(Func<FileResult, double> f) => Math.Round(compared.Sum(f), 1);
            var fullyBridgedFiles = compared.Where(r => r.Units.All(u => u.Result != UnitResult.NotBridged)).ToList();
            var json = new JsonObject
            {
                ["target"] = target == "corpus" || target == "fixtures" ? target : "folder",
                ["files"] = results.Length,
                ["compared"] = compared.Count,
                ["syntaxError"] = results.Count(r => r.Status == FileStatus.SyntaxError),
                ["tokenMapFailure"] = results.Count(r => r.Status == FileStatus.TokenMapFailure),
                ["preprocessorFailure"] = results.Count(r => r.Status == FileStatus.PreprocessorFailure),
                ["crash"] = results.Count(r => r.Status == FileStatus.Crash),
                ["units"] = main.Count,
                ["unitsBridged"] = bridgedUnits,
                ["unitsIdentical"] = identicalUnits,
                ["unitsDifferent"] = main.Count(u => u.Result == UnitResult.Different),
                ["unitsAllowlisted"] = main.Count(u => u.Result == UnitResult.Allowlisted),
                ["unitsNotBridged"] = main.Count(u => u.Result == UnitResult.NotBridged),
                ["identicalShareOfBridged"] = bridgedUnits == 0 ? 0 : Math.Round(100.0 * identicalUnits / bridgedUnits, 2),
                ["bridgedShare"] = main.Count == 0 ? 0 : Math.Round(100.0 * bridgedUnits / main.Count, 2),
                ["blankLineUnits"] = units.Count - main.Count,
                ["blankLineUnitsIdentical"] = units.Count(u => (u.Kind == "eos" || u.Kind == "Clseos") && u.Result == UnitResult.Identical),
                ["filesFullyBridged"] = fullyBridged,
                ["filesIdentical"] = identicalFiles,
                ["filesStringTreeEqual"] = stringTreeEqual,
                ["filesStringTreeEqualButDifferent"] = stringTreeEqualButDifferent,
                ["timesMs"] = new JsonObject
                {
                    ["runs"] = runs,
                    ["antlr"] = Sum(r => r.AntlrMs),
                    ["new"] = Sum(r => r.NewMs),
                    ["bridge"] = Sum(r => r.BridgeMs),
                    ["bridgeTokenMap"] = Sum(r => r.MapMs),
                    ["compare"] = Sum(r => r.CompareMs),
                    ["fullyBridgedFiles"] = new JsonObject
                    {
                        ["files"] = fullyBridgedFiles.Count,
                        ["antlr"] = Math.Round(fullyBridgedFiles.Sum(r => r.AntlrMs), 1),
                        ["new"] = Math.Round(fullyBridgedFiles.Sum(r => r.NewMs), 1),
                        ["bridge"] = Math.Round(fullyBridgedFiles.Sum(r => r.BridgeMs), 1),
                        ["bridgeTokenMap"] = Math.Round(fullyBridgedFiles.Sum(r => r.MapMs), 1),
                    },
                },
                ["seconds"] = Math.Round(seconds, 1),
                ["classes"] = new JsonArray(classes.Select(c => (JsonNode)new JsonObject { ["key"] = c.Key, ["units"] = c.Units, ["files"] = c.Files }).ToArray()),
                ["notBridged"] = new JsonArray(gaps.Select(c => (JsonNode)new JsonObject { ["kind"] = c.Key, ["units"] = c.Units }).ToArray()),
                ["perUnitKind"] = new JsonArray(perKind.Select(k => (JsonNode)new JsonObject
                {
                    ["kind"] = k.Kind,
                    ["units"] = k.Units,
                    ["identical"] = k.Identical,
                    ["different"] = k.Different,
                    ["notBridged"] = k.NotBridged,
                }).ToArray()),
            };
            File.WriteAllText(Path.Combine(outDir, "summary.json"), json.ToJsonString(new JsonSerializerOptions { WriteIndented = true }));

            var filesTsv = new StringBuilder("file\tdialect\tstatus\tunits\tidentical\tdifferent\tnotBridged\tstringTreeEqual\ttokens\tantlrMs\tnewMs\tbridgeMs\tmessage\n");
            var diffTsv = new StringBuilder("file\tline\tunitKind\tclass\tpath\tdetail\n");
            var gapTsv = new StringBuilder("file\tline\tunitKind\tkind\treason\n");
            foreach (var r in results)
            {
                filesTsv.Append(Rel(r.File)).Append('\t').Append(r.Dialect).Append('\t').Append(r.Status).Append('\t')
                    .Append(r.Units.Count).Append('\t').Append(r.Units.Count(u => u.Result == UnitResult.Identical)).Append('\t')
                    .Append(r.Units.Count(u => u.Result == UnitResult.Different)).Append('\t').Append(r.Units.Count(u => u.Result == UnitResult.NotBridged)).Append('\t')
                    .Append(r.StringTreeEqual?.ToString() ?? "").Append('\t').Append(r.Tokens).Append('\t')
                    .Append(F(r.AntlrMs)).Append('\t').Append(F(r.NewMs)).Append('\t').Append(F(r.BridgeMs)).Append('\t').Append(Clean(r.Message)).Append('\n');
                foreach (var u in r.Units)
                {
                    if (u.Result == UnitResult.Different || u.Result == UnitResult.Allowlisted)
                    {
                        diffTsv.Append(Rel(r.File)).Append('\t').Append(u.Line).Append('\t').Append(u.Kind).Append('\t')
                            .Append(u.Result == UnitResult.Allowlisted ? "allowlisted " : "").Append(u.Key).Append('\t')
                            .Append(Clean(u.Path)).Append('\t').Append(Clean(u.Detail)).Append('\n');
                    }
                    else if (u.Result == UnitResult.NotBridged)
                    {
                        gapTsv.Append(Rel(r.File)).Append('\t').Append(u.Line).Append('\t').Append(u.Kind).Append('\t').Append(u.Key).Append('\t').Append(Clean(u.Detail)).Append('\n');
                    }
                }
            }
            File.WriteAllText(Path.Combine(outDir, "files.tsv"), filesTsv.ToString());
            File.WriteAllText(Path.Combine(outDir, "differences.tsv"), diffTsv.ToString());
            File.WriteAllText(Path.Combine(outDir, "notbridged.tsv"), gapTsv.ToString());

            var sb = new StringBuilder();
            sb.AppendLine("files " + results.Length + ", compared " + compared.Count + ", syntax error " + json["syntaxError"] + ", token map failure " + json["tokenMapFailure"] + ", preprocessor failure " + json["preprocessorFailure"] + ", crash " + json["crash"]);
            sb.AppendLine("units " + main.Count + " (+" + (units.Count - main.Count) + " blank-line), bridged " + bridgedUnits + " (" + json["bridgedShare"] + "%), identical " + identicalUnits +
                " (" + json["identicalShareOfBridged"] + "% of bridged), different " + json["unitsDifferent"] + ", allowlisted " + json["unitsAllowlisted"]);
            sb.AppendLine("files fully bridged " + fullyBridged + ", identical " + identicalFiles + ", ToStringTree equal " + stringTreeEqual + " (of which structurally different " + stringTreeEqualButDifferent + ")");
            sb.AppendLine("times ms: antlr " + json["timesMs"]!["antlr"] + ", new " + json["timesMs"]!["new"] + ", bridge " + json["timesMs"]!["bridge"] + " (token map " + json["timesMs"]!["bridgeTokenMap"] + "), " + Math.Round(seconds, 1) + " s");
            sb.AppendLine("top classes:");
            foreach (var c in classes.Take(25))
            {
                sb.AppendLine("  " + c.Units + " units / " + c.Files + " files  " + c.Key);
            }
            sb.AppendLine("top not bridged:");
            foreach (var c in gaps.Take(15))
            {
                sb.AppendLine("  " + c.Units + "  " + c.Key);
            }
            foreach (var r in results.Where(r => r.Status == FileStatus.Crash || r.Status == FileStatus.TokenMapFailure).Take(10))
            {
                sb.AppendLine(r.Status + " " + Rel(r.File) + ": " + r.Message);
            }
            return sb.ToString();
        }

        private static string F(double v) => v.ToString("F3", CultureInfo.InvariantCulture);

        private static string Clean(string s) => s.Replace('\t', ' ').Replace('\r', ' ').Replace('\n', ' ');
    }
}
