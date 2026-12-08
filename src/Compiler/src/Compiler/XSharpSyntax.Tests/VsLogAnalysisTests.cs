//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using XSharp.Syntax.Bench;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>The analysis of the VS intellisense log after a keystroke replay.</summary>
    public class VsLogAnalysisTests
    {
        private const string Prefix = "2026-10-26 12:00:00.000 +01:00 [INF] ";

        /// <summary>
        /// A replay of <paramref name="pairs"/> insert/undo pairs: insert i has reparse i+1 ms, adapter 10 ms, convert 1 ms, apply
        /// 2 ms, total reparse+13 ms; every 5th insert has a gen0 collection; the undos have reparse 100 ms (must not count).
        /// </summary>
        private static List<string> NewLog(int pairs, int skipParseOf = -1)
        {
            var lines = new List<string> { Prefix + "XSharpClassifier.ParseAsync() unrelated line" };
            int version = 1;
            for (int i = 0; i < pairs; i++)
            {
                version++;
                lines.Add(Prefix + "XSharpClassifier.Replay edit=" + (2 * i) + " kind=insert v=" + version);
                if (i != skipParseOf)
                {
                    double reparse = i + 1;
                    lines.Add(Prefix + string.Format(CultureInfo.InvariantCulture,
                        "XSharpClassifier.ParseAsync new parser v={0} reparse={1:F3} adapter=10.000 convert=1.000 apply=2.000 total={2:F3} incremental=True gc={3}/0/0",
                        version, reparse, reparse + 13, i % 5 == 0 ? 1 : 0));
                }
                version++;
                lines.Add(Prefix + "XSharpClassifier.Replay edit=" + (2 * i + 1) + " kind=undo v=" + version);
                lines.Add(Prefix + "XSharpClassifier.ParseAsync new parser v=" + version + " reparse=100.000 adapter=100.000 convert=1.000 apply=1.000 total=202.000 incremental=True gc=1/1/1");
            }
            lines.Add(Prefix + "XSharpClassifier.Replay done edits=" + (2 * pairs));
            return lines;
        }

        private static List<string> OldLog(int pairs)
        {
            var lines = new List<string>();
            int version = 1;
            for (int i = 0; i < pairs; i++)
            {
                version++;
                lines.Add(Prefix + "XSharpClassifier.Replay edit=" + (2 * i) + " kind=insert v=" + version);
                lines.Add(Prefix + "XSharpClassifier.ParseAsync old parser v=" + version + " step=" + (50 + i).ToString("F3", CultureInfo.InvariantCulture));
                version++;
                lines.Add(Prefix + "XSharpClassifier.Replay edit=" + (2 * i + 1) + " kind=undo v=" + version);
                lines.Add(Prefix + "XSharpClassifier.ParseAsync old parser v=" + version + " step=999.000");
            }
            return lines;
        }

        /// <summary>
        /// The fragment fields (reused, built, reusefallbacks) are optional: a log without them still analyses, and
        /// their distributions and the fallback sum appear only for a log that has them.
        /// </summary>
        [Fact]
        public void FragmentFields_Optional()
        {
            var without = VsLogAnalysis.Analyze(NewLog(4), null);
            Assert.Equal(4, without.Inserts);
            Assert.Null(without.FragmentsReused);
            Assert.Null(without.FragmentsBuilt);
            Assert.Null(without.ReuseFallbacks);

            var lines = new List<string>();
            int i = 0;
            foreach (var line in NewLog(4))
            {
                if (line.Contains("ParseAsync new parser") && line.Contains("adapter=10.000"))
                {
                    // insert i: reused 100+i, built 1+i, one fallback on the third insert
                    lines.Add(line + " reused=" + (100 + i) + " built=" + (1 + i) + " reusefallbacks=" + (i == 2 ? 1 : 0));
                    i++;
                }
                else
                {
                    lines.Add(line);
                }
            }
            var with = VsLogAnalysis.Analyze(lines, null);
            Assert.Equal(4, with.Inserts);
            Assert.Empty(with.Missing);
            Assert.Equal(without.Reparse.P95, with.Reparse.P95);
            Assert.Equal(4, with.FragmentsReused!.Count);
            Assert.Equal(103.0, with.FragmentsReused.Max);
            Assert.Equal(4.0, with.FragmentsBuilt!.Max);
            Assert.Equal(1, with.ReuseFallbacks);
        }

        /// <summary>
        /// The apply parts (settypes, save, notify) behind both log lines are optional. A log without them has no parts;
        /// with them the new side's parts and the old side's apply and parts come from the timed inserts only.
        /// </summary>
        [Fact]
        public void ApplyPartFields_Optional()
        {
            var without = VsLogAnalysis.Analyze(NewLog(4), OldLog(4));
            Assert.Null(without.ApplyParts);
            Assert.Null(without.OldApply);
            Assert.Null(without.OldApplyParts);

            var newLog = new List<string>();
            int i = 0;
            foreach (var line in NewLog(4))
            {
                // insert i: settypes 0.1, save 1+i, notify 2*i; the undos carry 900 ms parts that must not count
                newLog.Add(line.Contains("ParseAsync new parser")
                    ? line + (line.Contains("adapter=10.000")
                        ? string.Format(CultureInfo.InvariantCulture, " settypes=0.100 save={0:F3} notify={1:F3}", 1 + i, 2 * i++)
                        : " settypes=900.000 save=900.000 notify=900.000")
                    : line);
            }
            var oldLog = new List<string>();
            int j = 0;
            foreach (var line in OldLog(4))
            {
                // insert j: apply 10+j, save 9+j, notify j
                oldLog.Add(line.Contains("ParseAsync old parser")
                    ? line + (line.Contains("step=999.000")
                        ? " apply=900.000 settypes=900.000 save=900.000 notify=900.000"
                        : string.Format(CultureInfo.InvariantCulture, " apply={0:F3} settypes=0.500 save={1:F3} notify={2:F3}", 10 + j, 9 + j, j++))
                    : line);
            }
            var with = VsLogAnalysis.Analyze(newLog, oldLog);
            Assert.Equal(4, with.Inserts);
            Assert.Equal(without.Total.P95, with.Total.P95);
            Assert.Equal(without.OldStep!.P95, with.OldStep!.P95);
            Assert.Equal(4, with.ApplyParts!.Save.Count);
            Assert.Equal(4.0, with.ApplyParts.Save.Max);
            Assert.Equal(0.1, with.ApplyParts.SetTypes.Max);
            Assert.Equal(6.0, with.ApplyParts.Notify.Max);
            Assert.Equal(13.0, with.OldApply!.Max);
            Assert.Equal(12.0, with.OldApplyParts!.Save.Max);
            Assert.Equal(3.0, with.OldApplyParts.Notify.Max);
        }

        [Fact]
        public void ParsesNewAndOldLines()
        {
            var result = VsLogAnalysis.Analyze(NewLog(20), OldLog(20));
            Assert.Equal(20, result.Inserts);
            Assert.Empty(result.Missing);
            // nearest rank: p95 of 1..20 is the 19th value, p50 the 10th
            Assert.Equal(19.0, result.Reparse.P95);
            Assert.Equal(10.0, result.Reparse.P50);
            Assert.Equal(10.0, result.Adapter.P95);
            Assert.Equal(32.0, result.Total.P95);
            Assert.Equal(4, result.GcEdits);
            Assert.Equal(68.0, result.OldStep!.P95);
            Assert.True(result.VerdictA == false);       // 19 ms >= 10 ms
            Assert.True(result.VerdictC == true);        // 32 ms <= 68 ms
        }

        [Fact]
        public void IgnoresUndoAndUnrelatedLines()
        {
            var result = VsLogAnalysis.Analyze(NewLog(3), null);
            Assert.Equal(3, result.Inserts);
            Assert.Equal(3.0, result.Reparse.P95);
            Assert.Null(result.OldStep);
            Assert.Null(result.VerdictC);
            Assert.True(result.VerdictA == true);        // 3 ms < 10 ms
        }

        [Fact]
        public void MissingParseLine_Reported()
        {
            var result = VsLogAnalysis.Analyze(NewLog(5, skipParseOf: 2), null);
            Assert.Equal(5, result.Inserts);
            Assert.Equal(new[] { 4 }, result.Missing);   // insert 2 is edit 4
            Assert.Equal(4, result.Reparse.Count);
        }

        /// <summary>
        /// The classifier parses a version twice (LexAsync and Parse both start ParseAsync); the new path's second run takes
        /// the document's result as it is and repeats only convert and apply. The first run of a version is the one that
        /// counts, in both logs.
        /// </summary>
        [Fact]
        public void RepeatedParseOfVersion_FirstCounts()
        {
            var newLog = new List<string>();
            foreach (var line in NewLog(20))
            {
                newLog.Add(line);
                if (line.Contains("new parser") && !line.Contains("reparse=100.000"))
                {
                    newLog.Add(System.Text.RegularExpressions.Regex.Replace(line, @"total=[\d.]+", "total=3.000"));
                }
            }
            var oldLog = new List<string>();
            foreach (var line in OldLog(20))
            {
                oldLog.Add(line);
                if (line.Contains("old parser") && !line.Contains("step=999.000"))
                {
                    oldLog.Add(System.Text.RegularExpressions.Regex.Replace(line, @"step=[\d.]+", "step=1.000"));
                }
            }
            var result = VsLogAnalysis.Analyze(newLog, oldLog);
            Assert.Equal(20, result.Inserts);
            Assert.Equal(32.0, result.Total.P95);
            Assert.Equal(68.0, result.OldStep!.P95);
        }

        /// <summary>
        /// The lexer routes. The classifier's cumulative lexnative=/lexantlr= (last values) and the walker's
        /// lex= per file (counted per route); a log without them has none, also not in the JSON.
        /// </summary>
        [Fact]
        public void AnalyzeVsLog_LexFields()
        {
            var lines = NewLog(2);
            lines.Add(Prefix + "XSharpClassifier.ParseAsync new parser v=90 reparse=1.000 adapter=1.000 convert=1.000 apply=1.000 total=4.000 incremental=False gc=0/0/0 oldlex=0 linelex=0 bridgelex=3 lexonly=0 lexnative=5 lexantlr=1 buffer=1");
            lines.Add(Prefix + "XSharpClassifier.ParseAsync new parser v=91 reparse=1.000 adapter=1.000 convert=1.000 apply=1.000 total=4.000 incremental=True gc=0/0/0 oldlex=0 linelex=0 bridgelex=3 lexonly=0 lexnative=7 lexantlr=2 buffer=1");
            lines.Add(Prefix + "XModel.SourceWalker walk new parse=1.000 adapter=1.000 convert=1.000 apply=1.000 settypes=0.100 save=0.100 notify=0.100 skipped=0 fullbodies=1 lex=native file=C:\\a.prg");
            lines.Add(Prefix + "XModel.SourceWalker walk new parse=1.000 adapter=1.000 convert=1.000 apply=1.000 settypes=0.100 save=0.100 notify=0.100 skipped=0 fullbodies=1 lex=antlr:include file=C:\\b.prg");
            // The native:pp route with its reason is one word
            lines.Add(Prefix + "XModel.SourceWalker walk new parse=1.000 adapter=1.000 convert=1.000 apply=1.000 settypes=0.100 save=0.100 notify=0.100 skipped=0 fullbodies=1 lex=native:pp(udc) file=C:\\c.prg");
            var with = VsLogAnalysis.Analyze(lines, null);
            Assert.Equal(7, with.LexNative);
            Assert.Equal(2, with.LexAntlr);
            Assert.Equal(new Dictionary<string, int> { ["native"] = 1, ["antlr:include"] = 1, ["native:pp(udc)"] = 1 }, with.WalkLexRoutes);
            // the fields behind lexonly= still parse
            Assert.Equal(3, with.BridgeLex);
            Assert.Equal(0, with.LexOnly);

            var json = AnalyzeToJson(lines);
            Assert.Equal(7, (int)json["lexNative"]!);
            Assert.Equal(2, (int)json["lexAntlr"]!);
            Assert.Equal(1, (int)json["walkLexRoutes"]!["native"]!);
            Assert.Equal(1, (int)json["walkLexRoutes"]!["antlr:include"]!);
            Assert.Equal(1, (int)json["walkLexRoutes"]!["native:pp(udc)"]!);

            var without = VsLogAnalysis.Analyze(NewLog(2), null);
            Assert.Null(without.LexNative);
            Assert.Null(without.LexAntlr);
            Assert.Null(without.WalkLexRoutes);
            var jsonWithout = AnalyzeToJson(NewLog(2));
            Assert.False(jsonWithout.ContainsKey("lexNative"));
            Assert.False(jsonWithout.ContainsKey("lexAntlr"));
            Assert.False(jsonWithout.ContainsKey("walkLexRoutes"));
        }

        /// <summary>The JSON of --analyze-vs-log for <paramref name="lines"/> (VsLogAnalysis.Main over temporary files).</summary>
        private static System.Text.Json.Nodes.JsonObject AnalyzeToJson(List<string> lines)
        {
            var log = System.IO.Path.GetTempFileName();
            var output = System.IO.Path.GetTempFileName();
            try
            {
                System.IO.File.WriteAllLines(log, lines);
                Assert.Equal(0, VsLogAnalysis.Main(log, null, output));
                return System.Text.Json.Nodes.JsonNode.Parse(System.IO.File.ReadAllText(output))!.AsObject();
            }
            finally
            {
                System.IO.File.Delete(log);
                System.IO.File.Delete(output);
            }
        }
    }
}
