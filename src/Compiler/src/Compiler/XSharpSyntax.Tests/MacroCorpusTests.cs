//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text;
using System.Text.RegularExpressions;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>The macros of the macro compiler tests (the string literals the test helpers compile).</summary>
    internal static class MacroCorpus
    {
        // TestMacro(mc, "...", ...), TestMacroU(...), EvalMacro(...): the first string argument; e"..." is decoded, other prefixes skipped
        private static readonly Regex s_call = new Regex(@"\b(?:TestMacroU?|EvalMacro)\s*\([^,()]*,\s*(?<prefix>[A-Za-z]*)""(?<text>(?:[^""\\]|\\.)*)""",
            RegexOptions.Compiled);

        // mc:Compile("...", ...), MCompile("...")
        private static readonly Regex s_compile = new Regex(@"\bM?Compile\s*\(\s*(?<prefix>[A-Za-z]*)""(?<text>(?:[^""\\]|\\.)*)""", RegexOptions.Compiled);

        /// <summary>The macros of <paramref name="prgPath"/>; <paramref name="skipped"/> counts the literals with another prefix.</summary>
        public static List<string> From(string prgPath, out int skipped)
        {
            var macros = new List<string>();
            skipped = 0;
            var text = File.ReadAllText(prgPath);
            foreach (var m in s_call.Matches(text).Cast<Match>().Concat(s_compile.Matches(text).Cast<Match>()))
            {
                var prefix = m.Groups["prefix"].Value;
                var body = m.Groups["text"].Value;
                if (prefix.Length == 0)
                {
                    // a plain literal has no escapes: a backslash is a character; it ends at the first quote
                    int quote = body.IndexOf('"');
                    macros.Add(quote < 0 ? body : body.Substring(0, quote));
                }
                else if (prefix == "e" || prefix == "E")
                {
                    macros.Add(Unescape(body));
                }
                else
                {
                    skipped++;
                }
            }
            return macros;
        }

        private static string Unescape(string s)
        {
            var sb = new StringBuilder(s.Length);
            for (int i = 0; i < s.Length; i++)
            {
                if (s[i] != '\\' || i + 1 == s.Length)
                {
                    sb.Append(s[i]);
                    continue;
                }
                char c = s[++i];
                sb.Append(c switch
                {
                    'n' => '\n',
                    'r' => '\r',
                    't' => '\t',
                    '0' => '\0',
                    _ => c,
                });
            }
            return sb.ToString();
        }
    }

    /// <summary>
    /// Every macro of the macro compiler tests, compiled with the full macro compiler's options: with the new parser the transformed
    /// tree equals ANTLR's for a macro ANTLR accepts, and a macro ANTLR rejects is rejected too.
    /// </summary>
    public class MacroCorpusTests
    {
        private static string PathOf(string file) => Path.Combine(CorpusFiles.RepoRoot, file.Replace('/', Path.DirectorySeparatorChar));

        /// <summary>
        /// Macros the new parser reads as the macro compiler tests expect and ANTLR does not (the parse of the compiler's source code
        /// differs the same way). A native type that is a soft keyword in front of '(' (CHAR, DECIMAL, NINT, ...): ANTLR's prediction
        /// takes a method call (test: char(65) is the CHAR 65), the new parser the conversion. The field of a late alias
        /// ((a)->&amp;b := 1): ANTLR's Field=expression takes the assignment into the field name (__FieldGetWa(a, b = 1)), the new
        /// parser assigns the field (test: FieldSet).
        /// </summary>
        private static readonly HashSet<string> s_knownDifferences = new HashSet<string>
        {
            "char(65)",
            "{|a,b| (a)->&b := 321}",
            "{|a,b| (a)->&b[1] := 123}",
            "{|a,b| (a)->&(b[1]) := 123}",
            "{|a,b,c| (a)->&(b+c) := 321}",
        };

        [Theory]
        [InlineData("src/Runtime/MacroCompiler.Example/VoTests.prg", "VO", 300)]
        [InlineData("src/Runtime/MacroCompiler.Example/VoTests.prg", "Vulcan", 300)]
        [InlineData("src/Runtime/MacroCompiler.Example/FoxTests.prg", "VO", 50)]
        [InlineData("src/Compiler/src/Compiler/TestMacroCompiler/TestMacro.prg", "VO", 300)]
        public void Corpus_SameTransformedTree(string file, string dialectName, int floor)
        {
            var dialect = dialectName == "VO" ? XSharpDialect.VO : XSharpDialect.Vulcan;
            var macros = MacroCorpus.From(PathOf(file), out _).Distinct().ToList();
            Assert.True(macros.Count > floor, $"{macros.Count} macros in {file}");
            var differing = new List<string>();
            foreach (var macro in macros)
            {
                var antlr = MacroParserModeTests.Transformed(macro, dialect, "antlr");
                var xs = MacroParserModeTests.Transformed(macro, dialect, "xs");
                bool antlrError = MacroParserModeTests.HasErrors(macro, dialect, "antlr");
                bool same = antlrError ? MacroParserModeTests.HasErrors(macro, dialect, "xs") : antlr == xs;
                if (s_knownDifferences.Contains(macro))
                {
                    // still a difference (else the list is out of date), and the new parser's result compiles
                    Assert.False(same, "no longer different: " + macro);
                    Assert.False(MacroParserModeTests.HasErrors(macro, dialect, "xs"), macro);
                }
                else if (!same)
                {
                    differing.Add(macro);
                }
            }
            Assert.True(differing.Count == 0, $"{differing.Count} of {macros.Count} differ:\n" + string.Join("\n", differing));
        }
    }
}
