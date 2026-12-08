//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Bench
{
    /// <summary>
    /// --stress &lt;edits&gt; [--seed n]: correctness check of the incremental parser. Random edits over
    /// the whole corpus, each compared with a full parse of the new text (green kinds, widths and token texts, node by
    /// node). Half of the edits are single edits on the original tree, half are chains of typing edits (each applied to
    /// the tree of the previous edit). Untimed; prints the outcome counts and every mismatch.
    /// </summary>
    internal static class Stress
    {
        private const string Alphabet = "abcdefgxyzABC0123 \t();:=.,+-*/\"'[]{}|&!<>#@\\";
        private static readonly string[] s_specials = { "\r\n", "/*", "*/", "//", ";", " ;", "END", "METHOD ", "CLASS ", "FUNCTION ", "TEXT", "ENDTEXT", "#", "\"", "PUBLIC ",
            // types, namespaces, enums, delegates, attributes and generic type names (the nested-type scan guards)
            "ENUM ", "END ENUM", "STRUCTURE ", "INTERFACE ", "END CLASS\r\n", "BEGIN NAMESPACE ", "END NAMESPACE\r\n", "DELEGATE ",
            "RECORD ", "USING ", "[Attr]\r\n", "List<INT>",
            // attribute lists, properties with accessors, events, operators, destructors, member signatures, lambdas
            "[Attr];\r\n", "PROPERTY ", "GET", "SET", "END GET\r\n", "END PROPERTY\r\n", "EVENT ", "ADD", "OPERATOR ", "DESTRUCTOR",
            " => ", "SELF ", "<T>", "{ x => ",
            // VO entities (DEFINE, GLOBAL, file-wide STATIC, _DLL, VOSTRUCT/UNION, INIT procedures, MEMVAR) and field lines
            "DEFINE ", " := ", "GLOBAL ", "STATIC ", "_DLL FUNCTION ", ":KERNEL32.", "VOSTRUCT ", "UNION ", "MEMBER ",
            "END VOSTRUCT\r\n", " _INIT1", "MEMVAR ", "PRIVATE STATIC ", "CONST ",
            // statements (TRY, SWITCH, BEGIN SEQUENCE/LOCK, REPEAT, LOCAL FUNCTION, declarations in expressions, memvars, initializers, block lambdas)
            "TRY\r\n", "CATCH ", "END TRY\r\n", "SWITCH ", "CASE ", "OTHERWISE\r\n", "BEGIN SEQUENCE\r\n", "RECOVER USING ", "BEGIN LOCK ",
            "END\r\n", "REPEAT\r\n", "UNTIL ", "LOCAL FUNCTION ", "END FUNCTION\r\n", " IS Foo VAR ", "OUT VAR ", "FOR LOCAL ", "PRIVATE ",
            "{ =>\r\n", "{} {",
            // null-conditional access, GLOBAL::, typed literal arrays, STACKALLOC, casts, tuples, LINQ, AWAIT, UDC rule lines
            "?:", "GLOBAL::", "::", "<INT>{", "STACKALLOC ", "][", "ARRAY OF INT {5} ", "(INT) ", "TUPLE{", "FROM x IN ", "AWAIT ",
            "#xtranslate WITH <e> => <e>\r\n" };

        public static int Run(IReadOnlyList<string> corpusFiles, int edits, int seed)
        {
            var random = new Random(seed);
            var files = corpusFiles.Select(f => (Path: f, Text: File.ReadAllText(f), Options: BenchCorpus.OptionsFor(f))).Where(f => f.Text.Length > 0).ToList();
            var outcomes = new Dictionary<XsReparseOutcome, int>();
            var namespaceOutcomes = new Dictionary<XsReparseOutcome, int>();     // edits in files with a top-level namespace
            var memberOutcomes = new Dictionary<XsReparseOutcome, int>();        // the member attempt in the innermost container
            int mismatches = 0, done = 0, chains = 0;
            while (done < edits)
            {
                var file = files[random.Next(files.Count)];
                var tree = XsSyntaxTree.ParseText(SourceText.From(file.Text), file.Options);
                bool namespaceFile = tree.Root.Members.Any(m => m.Kind() is XsSyntaxKind.NamespaceDeclaration or XsSyntaxKind.FileScopedNamespaceDeclaration);
                bool chain = random.Next(2) == 0;
                int steps = chain ? random.Next(2, 30) : 1;
                chains += chain ? 1 : 0;
                int pos = random.Next(0, file.Text.Length + 1);
                for (int s = 0; s < steps && done < edits; s++, done++)
                {
                    var text = tree.Text;
                    pos = Math.Min(pos, text.Length);
                    TextChange change;
                    if (chain)
                    {
                        // typing: mostly inserts at the moving caret, sometimes a backspace
                        if (random.Next(6) == 0 && pos > 0)
                        {
                            change = new TextChange(new TextSpan(pos - 1, 1), string.Empty);
                        }
                        else
                        {
                            var insert = random.Next(8) == 0 ? s_specials[random.Next(s_specials.Length)] : Alphabet[random.Next(Alphabet.Length)].ToString();
                            change = new TextChange(new TextSpan(pos, 0), insert);
                        }
                    }
                    else
                    {
                        int length = text.Length;
                        int count = random.Next(1, 6);
                        if (random.Next(3) == 0 && length >= count)
                        {
                            change = new TextChange(new TextSpan(random.Next(0, length - count + 1), count), string.Empty);
                        }
                        else
                        {
                            var insert = random.Next(4) == 0 ? s_specials[random.Next(s_specials.Length)]
                                : new string(Enumerable.Range(0, count).Select(_ => Alphabet[random.Next(Alphabet.Length)]).ToArray());
                            change = new TextChange(new TextSpan(random.Next(0, length + 1), 0), insert);
                        }
                    }
                    // a deletion that splits a CR LF pair trips a Roslyn SourceText bug; keep line breaks whole
                    if (SplitsLineBreak(text, change))
                    {
                        continue;
                    }
                    SourceText newText;
                    try
                    {
                        newText = text.WithChanges(change);
                    }
                    catch (ArgumentOutOfRangeException)
                    {
                        continue;     // Roslyn CompositeText bug, not the parser
                    }
                    var incremental = (XsSyntaxTree)tree.WithChangedText(newText);
                    outcomes[incremental.LastReparseOutcome] = outcomes.TryGetValue(incremental.LastReparseOutcome, out int n) ? n + 1 : 1;
                    if (incremental.LastMemberOutcome is XsReparseOutcome memberOutcome)
                    {
                        memberOutcomes[memberOutcome] = memberOutcomes.TryGetValue(memberOutcome, out int m) ? m + 1 : 1;
                    }
                    if (namespaceFile)
                    {
                        namespaceOutcomes[incremental.LastReparseOutcome] = namespaceOutcomes.TryGetValue(incremental.LastReparseOutcome, out int k) ? k + 1 : 1;
                    }
                    var full = XsSyntaxTree.ParseText(SourceText.From(newText.ToString()), file.Options);
                    var difference = FirstDifference(incremental.Root.Green, full.Root.Green, 0);
                    if (difference == null && DiagnosticsDump(incremental) != DiagnosticsDump(full))
                    {
                        difference = "parse diagnostics differ";
                    }
                    if (difference != null || incremental.Root.ToFullString() != newText.ToString())
                    {
                        mismatches++;
                        if (mismatches <= 20)
                        {
                            Console.WriteLine($"MISMATCH {file.Path} change [{change.Span.Start},{change.Span.End}) '{Escape(change.NewText!)}' outcome {incremental.LastReparseOutcome} chain step {s}: {difference ?? "text differs"}");
                        }
                        // continue the chain from a correct tree
                        incremental = full;
                    }
                    tree = incremental;
                    pos = change.Span.Start + change.NewText!.Length;     // the caret behind the change
                }
            }
            Console.WriteLine($"stress: {done} edits ({chains} chains), seed {seed}, mismatches {mismatches}");
            foreach (var pair in outcomes.OrderByDescending(p => p.Value))
            {
                Console.WriteLine($"  {pair.Key,-28} {pair.Value,8}");
            }
            // the guards of the container levels (TypeScanChanged, ...) show here: a failed member attempt can still end in an
            // incremental reparse one level up
            Console.WriteLine($"member attempts (edits in a container): {memberOutcomes.Values.Sum()}");
            foreach (var pair in memberOutcomes.OrderByDescending(p => p.Value))
            {
                Console.WriteLine($"  {pair.Key,-28} {pair.Value,8}");
            }
            int namespaceEdits = namespaceOutcomes.Values.Sum();
            int namespaceIncremental = namespaceOutcomes.Where(p => p.Key.IsIncremental()).Sum(p => p.Value);
            Console.WriteLine($"in files with a top-level namespace: {namespaceEdits} edits, {namespaceIncremental} incremental");
            foreach (var pair in namespaceOutcomes.OrderByDescending(p => p.Value))
            {
                Console.WriteLine($"  {pair.Key,-28} {pair.Value,8}");
            }
            return mismatches == 0 ? 0 : 1;
        }

        private static bool SplitsLineBreak(SourceText text, TextChange change)
        {
            bool Inside(int position) => position > 0 && position < text.Length && text[position - 1] == '\r' && text[position] == '\n';
            return Inside(change.Span.Start) || Inside(change.Span.End);
        }

        /// <summary>Path of the first node where kind, width or token text differ; null when equal.</summary>
        private static string? FirstDifference(GreenNode a, GreenNode b, int position)
        {
            if (a.RawKind != b.RawKind || a.FullWidth != b.FullWidth || a.SlotCount != b.SlotCount)
            {
                return $"at {position}: {(XsSyntaxKind)a.RawKind}/{a.FullWidth} vs {(XsSyntaxKind)b.RawKind}/{b.FullWidth}";
            }
            if (a is XsGreenToken ta && b is XsGreenToken tb)
            {
                return ta.ToFullString() == tb.ToFullString() ? null : $"at {position}: token '{Escape(ta.ToFullString())}' vs '{Escape(tb.ToFullString())}'";
            }
            int child = position;
            for (int i = 0; i < a.SlotCount; i++)
            {
                var ca = a.GetSlot(i);
                var cb = b.GetSlot(i);
                if (ca == null || cb == null)
                {
                    if (ca != cb)
                    {
                        return $"at {child}: slot {i} null in one tree";
                    }
                    continue;
                }
                var difference = FirstDifference(ca, cb, child);
                if (difference != null)
                {
                    return $"{(XsSyntaxKind)a.RawKind}[{i}] {difference}";
                }
                child += ca.FullWidth;
            }
            return null;
        }

        private static string DiagnosticsDump(XsSyntaxTree tree)
            => string.Join("\n", tree.GetParseDiagnostics().Select(d => d.Id + " " + d.Location.SourceSpan + " " + d.GetMessage()));

        private static string Escape(string text) => text.Replace("\r", "\\r").Replace("\n", "\\n");
    }
}
