//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Shared;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Enumerates the .prg corpus used by the round-trip tests and the benchmarks:
    /// src\CompilerTests\Applications\**\*.prg, src\Runtime\**\*.prg (Core, without VOSDK) and
    /// src\Runtime\VOSDK\**\*.prg (VO dialect). The file list, the paths and the dialects come from
    /// <see cref="CorpusFiles"/> (shared with the differential runner).
    /// </summary>
    internal static class Corpus
    {
        /// <summary>
        /// Corpus files for which the round trip is known to fail because of XSharpLexer behaviour (not because of
        /// the token adapter). Paths are relative to the repository root, with forward slashes.
        /// </summary>
        public static IReadOnlyList<(string Path, string Reason)> KnownLexerGaps => CorpusFiles.KnownLexerGaps;

        public static string RepoRoot => CorpusFiles.RepoRoot;

        /// <summary>All corpus files as absolute paths.</summary>
        public static IReadOnlyList<string> Files() => CorpusFiles.Files();

        /// <summary>xunit MemberData: one row per corpus file, the path is relative to the repository root.</summary>
        public static IEnumerable<object[]> AllFiles()
        {
            foreach (var file in Files())
            {
                yield return new object[] { ToRelative(file) };
            }
        }

        /// <summary>Per-construct counts of what the parser cannot parse (filled by the corpus round-trip theory).</summary>
        public static readonly UnsupportedConstructs UnsupportedConstructs = new UnsupportedConstructs();

        /// <summary>Number of files used by <see cref="TruncatedSamples"/> (chosen by stride over the sorted file list).</summary>
        public const int TruncatedFileCount = 200;

        /// <summary>Distance in tokens between two cuts of <see cref="TruncatedSamples"/>.</summary>
        public const int TruncationStep = 50;

        private static readonly ConcurrentDictionary<string, (string Text, int[] Cuts)> s_cutPositions = new ConcurrentDictionary<string, (string Text, int[] Cuts)>(StringComparer.OrdinalIgnoreCase);

        /// <summary>
        /// xunit MemberData for the truncation theory: <see cref="TruncatedFileCount"/> files picked deterministically
        /// (sorted path order, every n-th file), each cut after every <see cref="TruncationStep"/>-th token.
        /// </summary>
        public static IEnumerable<object[]> TruncatedSamples()
        {
            var files = Files();
            int stride = Math.Max(1, files.Count / TruncatedFileCount);
            int taken = 0;
            for (int i = 0; i < files.Count && taken < TruncatedFileCount; i += stride, taken++)
            {
                var rel = ToRelative(files[i]);
                int tokenCount = CutPositions(rel).Cuts.Length;
                for (int cut = TruncationStep; cut < tokenCount; cut += TruncationStep)
                {
                    yield return new object[] { rel, cut };
                }
            }
        }

        /// <summary>The text of <paramref name="path"/> up to the end of the text (without trailing trivia) of token number <paramref name="cutToken"/>.</summary>
        public static SourceText Truncate(string path, int cutToken)
        {
            var (text, cuts) = CutPositions(path);
            return SourceText.From(text.Substring(0, cuts[cutToken]));
        }

        private static (string Text, int[] Cuts) CutPositions(string path)
        {
            return s_cutPositions.GetOrAdd(ToRelative(ToAbsolute(path)), rel =>
            {
                var text = File.ReadAllText(ToAbsolute(rel));
                var tokens = XsTokenAdapter.Lex(SourceText.From(text), OptionsFor(rel));
                var cuts = new int[tokens.Length];
                int position = 0;
                for (int i = 0; i < tokens.Length; i++)
                {
                    var token = tokens[i];
                    cuts[i] = position + token.GetLeadingTriviaWidth() + token.Width;
                    position += token.FullWidth;
                }
                return (text, cuts);
            });
        }

        /// <summary>Seed of the random edits of the incremental reparse theory.</summary>
        public const int RandomEditSeed = 20261009;

        /// <summary>Number of random edits of the incremental reparse theory.</summary>
        public const int RandomEditCount = 500;

        /// <summary>Number of corpus files the random edits are spread over (sorted path order, every n-th file).</summary>
        public const int RandomEditFileCount = 100;

        /// <summary>Characters inserted by the random edits: identifiers, numbers, operators, quotes, line breaks.</summary>
        private const string RandomEditAlphabet = "abcdefxyzABCXYZ0123456789 _()[]{}:=.,;+-*/\"'&@#!<>\t\r\n";

        /// <summary>
        /// xunit MemberData for the incremental reparse theory: <see cref="RandomEditCount"/> edits, created from
        /// <see cref="RandomEditSeed"/>, spread over <see cref="RandomEditFileCount"/> files (sorted order, stride). Each
        /// edit is an insert or a delete of 1 to 5 characters at a random position of the original file text.
        /// </summary>
        public static IEnumerable<object[]> RandomEdits()
        {
            var files = Files();
            int stride = Math.Max(1, files.Count / RandomEditFileCount);
            int editsPerFile = RandomEditCount / RandomEditFileCount;
            var random = new Random(RandomEditSeed);
            var rows = new List<object[]>(RandomEditCount);
            for (int f = 0; f < RandomEditFileCount; f++)
            {
                var rel = ToRelative(files[(f * stride) % files.Count]);
                int length = BaseText(rel).Length;
                for (int e = 0; e < editsPerFile; e++)
                {
                    int count = random.Next(1, 6);
                    bool delete = random.Next(2) == 0 && length >= count;
                    if (delete)
                    {
                        rows.Add(new object[] { rel, random.Next(0, length - count + 1), count, string.Empty });
                    }
                    else
                    {
                        int pos = random.Next(0, length + 1);
                        var sb = new System.Text.StringBuilder(count);
                        for (int c = 0; c < count; c++)
                        {
                            sb.Append(RandomEditAlphabet[random.Next(RandomEditAlphabet.Length)]);
                        }
                        rows.Add(new object[] { rel, pos, 0, sb.ToString() });
                    }
                }
            }
            return rows;
        }

        /// <summary>Seed of the XPP-only random edits.</summary>
        public const int XppRandomEditSeed = 20261104;

        /// <summary>Number of XPP-only random edits.</summary>
        public const int XppRandomEditCount = 100;

        /// <summary>
        /// Words the XPP-only random edits insert besides random characters: the tokens that decide or end an XBase++ class
        /// (XsLanguageParser.IsXppClassAt, the END-less class stop rule) and XPP member lines.
        /// </summary>
        private static readonly string[] s_xppEditWords =
        {
            "INLINE ", "ENDCLASS", "END CLASS", "EXPORTED:", "HIDDEN:", "PROTECTED:", "CLASS X", "METHOD m", "METHOD X:m()",
            "VAR v", "CLASS VAR c", "SYNC METHOD s", "FUNCTION f()", "END NAMESPACE", "BEGIN NAMESPACE N",
        };

        /// <summary>
        /// xunit MemberData for the XPP-only incremental reparse theory: <see cref="XppRandomEditCount"/> edits over the corpus
        /// files whose dialect is XPP (<see cref="DialectFor"/>), created from <see cref="XppRandomEditSeed"/>. Each edit picks a
        /// file at random and is, in equal shares, a delete of 1 to 5 characters, an insert of 1 to 5 random characters, or an
        /// insert of an XPP word (<see cref="s_xppEditWords"/>) at the start of a random line, with a line break behind it.
        /// </summary>
        public static IEnumerable<object[]> XppRandomEdits()
            => DialectRandomEdits(XSharpDialect.XPP, XppRandomEditSeed, XppRandomEditCount, s_xppEditWords);

        /// <summary>Seed of the FoxPro-only random edits.</summary>
        public const int FoxRandomEditSeed = 20261104;

        /// <summary>Number of FoxPro-only random edits.</summary>
        public const int FoxRandomEditCount = 100;

        /// <summary>
        /// Words the FoxPro-only random edits insert besides random characters: the lines that end a FoxPro class or decide where it
        /// ends (ENDDEFINE, END DEFINE, DEFINE CLASS, a type keyword line, top-level-only entities, method end lines) and FoxPro member lines.
        /// </summary>
        private static readonly string[] s_foxEditWords =
        {
            "ENDDEFINE", "END DEFINE", "DEFINE CLASS X AS Custom", "CLASS X", "END CLASS", "PROCEDURE p", "FUNCTION f()", "ENDPROC",
            "ENDFUNC", "END FUNCTION", "ADD OBJECT o AS Custom", "IMPLEMENTS I", "x = 1", "DIMENSION a[2]", "PROTECTED y AS INT",
            "GLOBAL g", "END NAMESPACE", "BEGIN NAMESPACE N",
        };

        /// <summary>
        /// xunit MemberData for the FoxPro-only incremental reparse theory: <see cref="FoxRandomEditCount"/> edits over the corpus
        /// files whose dialect is FoxPro, created from <see cref="FoxRandomEditSeed"/>, as <see cref="XppRandomEdits"/> with the
        /// FoxPro words (<see cref="s_foxEditWords"/>).
        /// </summary>
        public static IEnumerable<object[]> FoxRandomEdits()
            => DialectRandomEdits(XSharpDialect.FoxPro, FoxRandomEditSeed, FoxRandomEditCount, s_foxEditWords);

        /// <summary>
        /// The random edits of one dialect: <paramref name="edits"/> edits over the corpus files of <paramref name="dialect"/>
        /// (<see cref="DialectFor"/>), created from <paramref name="seed"/>. Each edit picks a file at random and is, in equal shares,
        /// a delete of 1 to 5 characters, an insert of 1 to 5 random characters, or an insert of one of <paramref name="words"/> at the
        /// start of a random line, with a line break behind it.
        /// </summary>
        private static IEnumerable<object[]> DialectRandomEdits(XSharpDialect dialect, int seed, int edits, string[] words)
        {
            var files = Files().Select(ToRelative).Where(rel => DialectFor(rel) == dialect).ToList();
            var random = new Random(seed);
            var rows = new List<object[]>(edits);
            for (int e = 0; e < edits && files.Count > 0; e++)
            {
                var rel = files[random.Next(files.Count)];
                var text = BaseText(rel);
                int count = random.Next(1, 6);
                switch (random.Next(3))
                {
                    case 0 when text.Length >= count:
                        rows.Add(new object[] { rel, random.Next(0, text.Length - count + 1), count, string.Empty });
                        break;
                    case 2:
                        int pos = random.Next(0, text.Length + 1);
                        int lineStart = pos == 0 ? 0 : text.LastIndexOf('\n', pos - 1) + 1;
                        rows.Add(new object[] { rel, lineStart, 0, words[random.Next(words.Length)] + "\r\n" });
                        break;
                    default:
                        var sb = new System.Text.StringBuilder(count);
                        for (int c = 0; c < count; c++)
                        {
                            sb.Append(RandomEditAlphabet[random.Next(RandomEditAlphabet.Length)]);
                        }
                        rows.Add(new object[] { rel, random.Next(0, text.Length + 1), 0, sb.ToString() });
                        break;
                }
            }
            return rows;
        }

        private static readonly ConcurrentDictionary<string, string> s_baseTexts = new ConcurrentDictionary<string, string>(StringComparer.OrdinalIgnoreCase);
        private static readonly ConcurrentDictionary<string, XsSyntaxTree> s_baseTrees = new ConcurrentDictionary<string, XsSyntaxTree>(StringComparer.OrdinalIgnoreCase);

        private static string BaseText(string path) => s_baseTexts.GetOrAdd(ToRelative(ToAbsolute(path)), rel => File.ReadAllText(ToAbsolute(rel)));

        /// <summary>The full-parse tree (Ide mode) of a corpus file, cached: the random edits of one file share it.</summary>
        public static XsSyntaxTree BaseTree(string path)
            => s_baseTrees.GetOrAdd(ToRelative(ToAbsolute(path)), rel => XsSyntaxTree.ParseText(SourceText.From(BaseText(rel)), OptionsFor(rel)));

        private static readonly object s_randomEditLock = new object();
        private static readonly Dictionary<XsReparseOutcome, int> s_randomEditOutcomes = new Dictionary<XsReparseOutcome, int>();
        private static int s_randomEditsRecorded;

        /// <summary>
        /// Counts how the random edits were handled (incremental or which fallback). After the last of the
        /// <see cref="RandomEditCount"/> edits the counts are written to Artifacts/parser-spike/incremental-random-edits.json.
        /// A skipped edit has no <paramref name="outcome"/>.
        /// </summary>
        public static void RecordRandomEdit(XsReparseOutcome? outcome)
        {
            lock (s_randomEditLock)
            {
                if (outcome is { } handled)
                {
                    s_randomEditOutcomes.TryGetValue(handled, out int n);
                    s_randomEditOutcomes[handled] = n + 1;
                }
                if (++s_randomEditsRecorded != RandomEditCount)
                {
                    return;
                }
                WriteOutcomes("incremental-random-edits.json", RandomEditSeed, RandomEditCount, s_randomEditOutcomes);
            }
        }

        private static readonly object s_foxRandomEditLock = new object();
        private static readonly Dictionary<XsReparseOutcome, int> s_foxRandomEditOutcomes = new Dictionary<XsReparseOutcome, int>();
        private static int s_foxRandomEditsRecorded;

        /// <summary>The number of distinct rows of <see cref="FoxRandomEdits"/> (xunit runs an identical row once).</summary>
        private static readonly Lazy<int> s_foxRandomEditRows = new Lazy<int>(
            () => FoxRandomEdits().Select(row => string.Join("\u0001", row)).Distinct().Count());

        /// <summary>
        /// Counts how the FoxPro random edits were handled, as <see cref="RecordRandomEdit"/>. After the
        /// last distinct row the counts are written to Artifacts/parser-spike/incremental-random-edits-foxpro.json and returned (null
        /// before that), so the theory can check them once over all rows.
        /// </summary>
        public static IReadOnlyDictionary<XsReparseOutcome, int>? RecordFoxRandomEdit(XsReparseOutcome outcome)
        {
            lock (s_foxRandomEditLock)
            {
                s_foxRandomEditOutcomes.TryGetValue(outcome, out int n);
                s_foxRandomEditOutcomes[outcome] = n + 1;
                if (++s_foxRandomEditsRecorded != s_foxRandomEditRows.Value)
                {
                    return null;
                }
                WriteOutcomes("incremental-random-edits-foxpro.json", FoxRandomEditSeed, s_foxRandomEditsRecorded, s_foxRandomEditOutcomes);
                return new Dictionary<XsReparseOutcome, int>(s_foxRandomEditOutcomes);
            }
        }

        /// <summary>Writes the outcome counts of a random-edit theory to Artifacts/parser-spike/<paramref name="fileName"/>.</summary>
        private static void WriteOutcomes(string fileName, int seed, int edits, Dictionary<XsReparseOutcome, int> outcomes)
        {
            var dir = Path.Combine(RepoRoot, "Artifacts", "parser-spike");
            Directory.CreateDirectory(dir);
            var sb = new System.Text.StringBuilder();
            sb.Append("{\r\n  \"seed\": ").Append(seed).Append(",\r\n  \"edits\": ").Append(edits).Append(",\r\n  \"outcomes\": {");
            bool first = true;
            foreach (var pair in outcomes.OrderByDescending(p => p.Value))
            {
                sb.Append(first ? "\r\n" : ",\r\n").Append("    \"").Append(pair.Key).Append("\": ").Append(pair.Value);
                first = false;
            }
            sb.Append("\r\n  }\r\n}\r\n");
            File.WriteAllText(Path.Combine(dir, fileName), sb.ToString());
        }

        /// <summary>True when every element is greater than or equal to the previous one.</summary>
        public static bool IsMonotonic(this IEnumerable<int> values)
        {
            int previous = int.MinValue;
            foreach (var value in values)
            {
                if (value < previous)
                {
                    return false;
                }
                previous = value;
            }
            return true;
        }

        public static string ToRelative(string path) => CorpusFiles.ToRelative(path);

        public static string ToAbsolute(string relativeOrAbsolute) => CorpusFiles.ToAbsolute(relativeOrAbsolute);

        public static string? KnownGapReason(string path) => CorpusFiles.KnownGapReason(path);

        /// <summary>The parse dialect of a corpus file (<see cref="CorpusFiles.DialectFor"/>: Core, VO, XPP, Harbour or FoxPro).</summary>
        public static XSharpDialect DialectFor(string path)
            => XSharp.Syntax.Ide.XsIdeAdapter.DialectOf(CorpusFiles.DialectFor(path));

        private static readonly XSharpParseOptions s_core = XSharp.Syntax.Ide.XsIdeAdapter.ParseOptionsFor(CorpusFiles.Core);
        private static readonly XSharpParseOptions s_vo = XSharp.Syntax.Ide.XsIdeAdapter.ParseOptionsFor(CorpusFiles.VO);
        private static readonly XSharpParseOptions s_xpp = XSharp.Syntax.Ide.XsIdeAdapter.ParseOptionsFor(CorpusFiles.XPP);
        private static readonly XSharpParseOptions s_harbour = XSharp.Syntax.Ide.XsIdeAdapter.ParseOptionsFor(CorpusFiles.Harbour);

        /// <summary>
        /// Parse options for a corpus file, by <see cref="CorpusFiles.DialectFor"/>: VO for VOSDK and for CompilerTests applications
        /// whose entry in "xSharp Tests30.viproj" says Dialect = VO, XPP and Harbour for the files of XBase++ and Harbour projects,
        /// FoxPro with the project's option values (<see cref="CorpusFiles.OptionValuesFor"/>) for the files of FoxPro projects,
        /// Core for everything else. Exactly the options of the IDE adapter and the differential runner
        /// (<c>XsIdeAdapter.ParseOptionsFor</c>), so that #include resolution and #if evaluation match theirs.
        /// </summary>
        public static XSharpParseOptions OptionsFor(string path)
        {
            switch (DialectFor(path))
            {
                case XSharpDialect.VO: return s_vo;
                case XSharpDialect.XPP: return s_xpp;
                case XSharpDialect.Harbour: return s_harbour;
                case XSharpDialect.FoxPro:
                    // a FoxPro file with its project's parse option values (MemVars, ...), as the runner parses it
                    var values = CorpusFiles.OptionValuesFor(path);
                    return s_foxPro.GetOrAdd(string.Join("\t", values), _ => XSharp.Syntax.Ide.XsIdeAdapter.ParseOptionsFor(CorpusFiles.FoxPro, values));
                default: return s_core;
            }
        }

        /// <summary>The FoxPro parse options per set of option values (<see cref="CorpusFiles.OptionValuesFor"/>).</summary>
        private static readonly ConcurrentDictionary<string, XSharpParseOptions> s_foxPro =
            new ConcurrentDictionary<string, XSharpParseOptions>(StringComparer.Ordinal);
    }
}
