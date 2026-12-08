//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Text;
using System.Threading.Tasks;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Shared
{
    /// <summary>
    /// The UDC parity check (the UDC sites on native tokens): every UDC result of a file computed once with the tokens of
    /// <c>XSharpLexer</c> (<see cref="XsLexerKind.Antlr"/>) and once with the native producer (<see cref="XsLexerKind.Native"/>) must be
    /// equal. Compared per file: the directive starts of the tree walk (<see cref="XsUdcDirectives.Walk(XsSyntaxTree, XsLexerKind)"/>),
    /// the open-comment check of every directive, the header layer (once per header key: its rules, defines and includes, the include
    /// names of its files, the stage 1 header run), the file layer (rules with their match and result tokens, the define history per
    /// ordinal, includes, probes, own rule lines) and the matches of every statement the set's prefilter lets through (or every
    /// statement). Compiled into XSharp.Syntax.Tests and XSharp.Syntax.Bench (linked file).
    /// </summary>
    internal static class UdcParity
    {
        /// <summary>The outcome of <see cref="CheckFile"/> for one file.</summary>
        internal sealed class FileResult
        {
            /// <summary>The directive lines of the file.</summary>
            internal int Directives;

            /// <summary>The rule set has a command or translate rule (the header's or the file's).</summary>
            internal bool HasRules;

            /// <summary>The statements matched with both kinds and compared.</summary>
            internal int Statements;

            /// <summary>The compared statements with at least one mark.</summary>
            internal int MarkedStatements;

            /// <summary>The first difference ("check: detail"), null when everything is equal.</summary>
            internal string? Difference;

            /// <summary>
            /// Today's file build failed on a broken directive line of an include and the native one, which drops
            /// the line, did not; the expected difference (not in <see cref="Difference"/>).
            /// </summary>
            internal bool BrokenDirective;

            /// <summary><see cref="CheckFiles"/>: the type name of the exception the check threw, null when it did not.</summary>
            internal string? Crash;
        }

        /// <summary>The header layers of both kinds and their difference, per header key (<see cref="XsUdcRuleSets.HeaderKey"/>).</summary>
        internal sealed class HeaderPair
        {
            internal HeaderPair(XsUdcRuleSet antlr, XsUdcRuleSet native, string? difference)
            {
                Antlr = antlr;
                Native = native;
                Difference = difference;
            }

            internal XsUdcRuleSet Antlr { get; }
            internal XsUdcRuleSet Native { get; }
            internal string? Difference { get; }
        }

        /// <summary>
        /// The UDC parity of one file. <paramref name="headers"/> holds the header layers already compared (shared between the files of a
        /// run); <paramref name="allStatements"/> matches every statement, not only those the prefilter lets through.
        /// </summary>
        internal static FileResult CheckFile(string text, XSharpParseOptions options, string path, ConcurrentDictionary<string, HeaderPair> headers, bool allStatements = false)
        {
            var result = new FileResult();
            var source = SourceText.From(text);
            var tree = XsSyntaxTree.LexOnly(source, options, path, XsLexerKind.Antlr);
            var walkA = XsUdcDirectives.Walk(tree, XsLexerKind.Antlr);
            var walkN = XsUdcDirectives.Walk(tree, XsLexerKind.Native);
            if (!walkA.SequenceEqual(walkN))
            {
                result.Difference = "directives: " + FirstDifference(walkA.Select(s => s.ToString()).ToList(), walkN.Select(s => s.ToString()).ToList());
                return result;
            }
            var starts = tree.DirectiveStarts.Count > 0 ? tree.DirectiveStarts : walkA;
            var directives = XsUdcDirectives.Of(source, starts);
            result.Directives = directives.Count;
            foreach (var d in directives)
            {
                var a = XsUdcRuleSets.WithOpenCommentClosed(d.Text, options, XsLexerKind.Antlr);
                var n = XsUdcRuleSets.WithOpenCommentClosed(d.Text, options, XsLexerKind.Native);
                if (a != n)
                {
                    result.Difference = "commentClose: directive at line " + (d.FirstLine + 1);
                    return result;
                }
            }
            var key = XsUdcRuleSets.HeaderKey(options, path);
            var header = headers.GetOrAdd(key, _ => CompareHeader(options, path));
            if (header.Difference != null)
            {
                result.Difference = header.Difference;
                return result;
            }
            XsUdcRuleSet setA = header.Antlr, setN = header.Native;
            if (directives.Count > 0)
            {
                var fileA = Build(() => XsUdcRuleSets.BuildFile(options, path, directives, header.Antlr, XsLexerKind.Antlr), out var failureA);
                var fileN = Build(() => XsUdcRuleSets.BuildFile(options, path, directives, header.Native, XsLexerKind.Native), out var failureN);
                if (failureA != null && fileN != null && IncludesBrokenLine(fileN, options))
                {
                    // today's build fails on a broken directive line of an include; the native services
                    // drop the line and the build succeeds: the expected difference, its own cause (no set of today's to compare with)
                    result.BrokenDirective = true;
                    return result;
                }
                if (failureA != failureN)
                {
                    result.Difference = "fileBuild: " + (failureA ?? "ok") + " / " + (failureN ?? "ok");
                    return result;
                }
                if (fileA == null || fileN == null)
                {
                    return result;      // both builds failed alike: no set to match with (the IDE falls back to the word list)
                }
                var difference = CompareSets(fileA, fileN);
                if (difference != null)
                {
                    result.Difference = "file " + difference;
                    return result;
                }
                setA = fileA;
                setN = fileN;
            }
            result.HasRules = setA.Commands.Count + setA.Translates.Count > 0;
            CompareStatements(source, options, path, starts, setA, setN, allStatements, result);
            return result;
        }

        /// <summary><see cref="CheckFile"/> for every file (read from its path), in parallel; the results in the order of <paramref name="files"/>.</summary>
        internal static FileResult[] CheckFiles(IReadOnlyList<(string Path, XSharpParseOptions Options)> files, bool allStatements = false)
        {
            var results = new FileResult[files.Count];
            var headers = new ConcurrentDictionary<string, HeaderPair>(StringComparer.Ordinal);
            Parallel.For(0, files.Count, i =>
            {
                try
                {
                    results[i] = CheckFile(File.ReadAllText(files[i].Path), files[i].Options, files[i].Path, headers, allStatements);
                }
                catch (Exception e)
                {
                    results[i] = new FileResult { Crash = e.GetType().Name };
                }
            });
            return results;
        }

        private static XsUdcRuleSet? Build(Func<XsUdcRuleSet> build, out string? failure)
        {
            try
            {
                failure = null;
                return build();
            }
            catch (Exception e)
            {
                failure = e.GetType().Name + ": " + e.Message;
                return null;
            }
        }

        /// <summary>The header layers of both kinds, the include names of their files and the stage 1 header run, compared.</summary>
        internal static HeaderPair CompareHeader(XSharpParseOptions options, string path)
        {
            var a = XsUdcRuleSets.BuildHeader(options, path, XsLexerKind.Antlr);
            var n = XsUdcRuleSets.BuildHeader(options, path, XsLexerKind.Native);
            var difference = CompareSets(a, n);
            if (difference != null)
            {
                return new HeaderPair(a, n, "header " + difference);
            }
            foreach (var include in a.Includes)
            {
                var text = IncludeText(include.Path);
                if (text == null)
                {
                    continue;
                }
                var namesA = new List<XsUdcRuleSets.Probe>();
                var namesN = new List<XsUdcRuleSets.Probe>();
                XsHeaderCache.AddIncludeNames(text, include.Path, options, XsLexerKind.Antlr, namesA);
                XsHeaderCache.AddIncludeNames(text, include.Path, options, XsLexerKind.Native, namesN);
                if (!namesA.SequenceEqual(namesN))
                {
                    return new HeaderPair(a, n, "includeNames: " + Path.GetFileName(include.Path));
                }
            }
            var probeA = XsHeaderCache.Probe(options, XsTokenAdapter.PreprocessorFileName(path), XsLexerKind.Antlr);
            var probeN = XsHeaderCache.Probe(options, XsTokenAdapter.PreprocessorFileName(path), XsLexerKind.Native);
            if (probeA.Failed != probeN.Failed || probeA.HasPragmaOptions != probeN.HasPragmaOptions || !probeA.IncludeFiles.SequenceEqual(probeN.IncludeFiles))
            {
                return new HeaderPair(a, n, "headerProbe: failed " + probeA.Failed + "/" + probeN.Failed + ", includes " + probeA.IncludeFiles.Length + "/" + probeN.IncludeFiles.Length);
            }
            return new HeaderPair(a, n, null);
        }

        /// <summary>One of the files <paramref name="set"/> included has a broken directive line (<see cref="XsPpBrokenLines"/>, lexed natively).</summary>
        private static bool IncludesBrokenLine(XsUdcRuleSet set, XSharpParseOptions options)
        {
            foreach (var include in set.Includes)
            {
                var text = IncludeText(include.Path);
                if (text != null && XsPpBrokenLines.Find(text, XsNativeLexer.LexThread(text, options)) is { HasBrokenLines: true })
                {
                    return true;
                }
            }
            return false;
        }

        private static string? IncludeText(string file)
        {
            try
            {
                return Path.IsPathRooted(file)
                    ? File.ReadAllText(file)
                    : XSharpPreprocessor.GetEmbeddedHeader(Path.GetFileNameWithoutExtension(file).ToLowerInvariant());
            }
            catch (Exception e) when (e is IOException or UnauthorizedAccessException or ArgumentException or NotSupportedException)
            {
                return null;
            }
        }

        /// <summary>The first difference of two rule sets: rules, define history, includes, probes, own rule lines; null when equal.</summary>
        internal static string? CompareSets(XsUdcRuleSet a, XsUdcRuleSet n)
        {
            if (a.DirectiveCount != n.DirectiveCount)
            {
                return "directiveCount: " + a.DirectiveCount + "/" + n.DirectiveCount;
            }
            var difference = FirstDifference(Rules(a, a.Commands), Rules(n, n.Commands));
            if (difference != null)
            {
                return "commands: " + difference;
            }
            difference = FirstDifference(Rules(a, a.Translates), Rules(n, n.Translates));
            if (difference != null)
            {
                return "translates: " + difference;
            }
            difference = FirstDifference(Defines(a), Defines(n));
            if (difference != null)
            {
                return "defines: " + difference;
            }
            difference = FirstDifference(a.Includes.Select(i => i.Path + "|" + i.Written.Ticks + "|" + i.Length).ToList(),
                n.Includes.Select(i => i.Path + "|" + i.Written.Ticks + "|" + i.Length).ToList());
            if (difference != null)
            {
                return "includes: " + difference;
            }
            if (!a.Probes.SequenceEqual(n.Probes))
            {
                return "probes: " + a.Probes.Count + "/" + n.Probes.Count;
            }
            return null;
        }

        private static List<string> Rules(XsUdcRuleSet set, PPRuleDictionary rules)
            => rules.Rules.Select(r => Describe(r) + "|own " + set.OwnRuleLine(r)).ToList();

        /// <summary>Every define of the history, in name order: per entry the ordinal and the value's tokens.</summary>
        private static List<string> Defines(XsUdcRuleSet set)
        {
            var result = new List<string>();
            foreach (var pair in set.DefineHistory.OrderBy(p => p.Key, StringComparer.Ordinal))
            {
                foreach (var (ordinal, value) in pair.Value)
                {
                    result.Add(pair.Key + "@" + ordinal + "=" + (value == null ? "(removed)" : Describe(value)));
                }
            }
            return result;
        }

        /// <summary>The matches of every statement (the prefilter's, or all) with both kinds, each on its kind's set, compared.</summary>
        private static void CompareStatements(SourceText source, XSharpParseOptions options, string path, IReadOnlyList<int> starts, XsUdcRuleSet setA, XsUdcRuleSet setN,
            bool allStatements, FileResult result)
        {
            var lines = source.Lines;
            for (int first = 0; first < lines.Count; first++)
            {
                int last = first;
                while (last + 1 < lines.Count && source.ToString(lines[last].Span).TrimEnd().EndsWith(";", StringComparison.Ordinal))
                {
                    last++;
                }
                int start = lines[first].Start;
                int lineNumber = first + 1;
                var statement = XsUdcOracle.StatementTextAt(source, start, lines[last].End, start);
                first = last;
                if (statement.Trim().Length == 0 || (!allStatements && !setA.MayMatch(statement)))
                {
                    continue;
                }
                int ordinal = OrdinalBefore(starts, start);
                var a = XsUdcMatcher.Match(setA, ordinal, statement, start, options, path, XsLexerKind.Antlr);
                var n = XsUdcMatcher.Match(setN, ordinal, statement, start, options, path, XsLexerKind.Native);
                result.Statements++;
                if (a.Count > 0)
                {
                    result.MarkedStatements++;
                }
                var difference = FirstDifference(a.Select(m => Describe(setA, m)).ToList(), n.Select(m => Describe(setN, m)).ToList());
                if (difference != null)
                {
                    result.Difference = "match at line " + lineNumber + ": " + difference;
                    return;
                }
            }
        }

        private static int OrdinalBefore(IReadOnlyList<int> starts, int position)
        {
            int low = 0;
            int high = starts.Count;
            while (low < high)
            {
                int mid = (low + high) / 2;
                if (starts[mid] < position)
                {
                    low = mid + 1;
                }
                else
                {
                    high = mid;
                }
            }
            return low;
        }

        private static string Describe(XsUdcRuleSet set, XsUdcMatch m)
            => m.Start + "+" + m.Length + " kind " + m.OriginalKind + " rule " + Describe(m.Rule) + "|own " + set.OwnRuleLine(m.Rule);

        private static readonly FieldInfo? s_matchTokens = typeof(PPRule).GetField("_matchtokens", BindingFlags.Instance | BindingFlags.NonPublic);
        private static readonly FieldInfo? s_resultTokens = typeof(PPRule).GetField("_resulttokens", BindingFlags.Instance | BindingFlags.NonPublic);

        /// <summary>A rule: type, name, ordinal, main file, flags and its match and result tokens with every token field.</summary>
        internal static string Describe(PPRule rule)
        {
            var sb = new StringBuilder();
            sb.Append(rule.Type).Append('|').Append(rule.Name).Append('|').Append(rule.Ordinal).Append('|').Append(rule.InMainFile).Append('|').Append(rule._flags);
            sb.Append("|match ");
            AppendRuleTokens(sb, s_matchTokens?.GetValue(rule) as IEnumerable);
            sb.Append("|result ");
            AppendRuleTokens(sb, s_resultTokens?.GetValue(rule) as IEnumerable);
            return sb.ToString();
        }

        private static void AppendRuleTokens(StringBuilder sb, IEnumerable? tokens)
        {
            if (tokens == null)
            {
                return;
            }
            sb.Append('[');
            foreach (var item in tokens)
            {
                if (item is PPRuleToken token)
                {
                    sb.Append(token.RuleTokenType).Append(':').Append(Describe(token.Token)).Append(' ');
                }
                if (item is PPMatchToken match)
                {
                    AppendRuleTokens(sb, match.Children);
                    if (match.Tokens != null)
                    {
                        sb.Append(Describe(match.Tokens));
                    }
                }
                else if (item is PPResultToken resultToken)
                {
                    AppendRuleTokens(sb, resultToken.OptionalElements);
                }
            }
            sb.Append(']');
        }

        private static string Describe(IEnumerable<XSharpToken> tokens) => "(" + string.Join(" ", tokens.Select(Describe)) + ")";

        /// <summary>
        /// A token with every field the token parity compares, and the token indexes of its <c>Trivia</c> (the hidden tokens before it,
        /// XSharpLexer.handleTrivia; PPRule copies a result token's trivia into the rule). The source name is upper-cased: the
        /// include cache keeps the spelling of the first <c>#include</c> that found a file, and each side of a parity check fills its
        /// own entries, so the same include can be spelled differently on the two sides.
        /// </summary>
        internal static string Describe(IToken? t)
            => t == null ? "null" : string.Join("|", t.Type, t.Channel, t.StartIndex, t.StopIndex, t.Line, t.Column, t.TokenIndex, t.TokenSource?.SourceName?.ToUpperInvariant(), t.Text)
                + (t is XSharpToken x && x.HasTrivia ? "|trivia " + string.Join(",", x.Trivia.Select(v => v.TokenIndex)) : "");

        /// <summary>The first index where the lists differ with both entries, or the counts; null when equal.</summary>
        internal static string? FirstDifference(IReadOnlyList<string> expected, IReadOnlyList<string> actual)
        {
            for (int i = 0; i < Math.Min(expected.Count, actual.Count); i++)
            {
                if (!string.Equals(expected[i], actual[i], StringComparison.Ordinal))
                {
                    return "#" + i + " antlr '" + expected[i] + "' native '" + actual[i] + "'";
                }
            }
            return expected.Count == actual.Count ? null : "count " + expected.Count + "/" + actual.Count;
        }
    }
}
