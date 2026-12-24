//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using System.Runtime.ExceptionServices;
using System.Threading;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The whole compile, from the source to the DLL and the PDB, of code nested as deeply as the parser allows
    /// (XsLanguageParser.MaxNestingDepth), on a thread with a 1 MB stack. The parser's levels are there for the steps behind it, which do
    /// not check the stack: when a construct takes too few of them, the stack overflow ends this test process.
    /// Aliases with an expression (CUST->(CUST->(x))), nested queries and lambdas in the arguments of an overloaded method are not here:
    /// the time to compile them doubles with each nest, with both parsers.
    /// </summary>
    [Collection(nameof(CompilerLexerEnvironmentCollection))]
    public class NestingLimitTests
    {
        /// <summary>
        /// The kinds of nesting: what opens a nest, the innermost text, what closes a nest; "#" stands for the number of the nest. Text
        /// that ends in a line break is a statement, other text the right side of an assignment to a USUAL.
        /// </summary>
        private static readonly Dictionary<string, (string Open, string Inner, string Close)> s_nests = new()
        {
            ["parentheses"] = ("(", "u", ")"),
            ["operator"] = ("(u + ", "u", ")"),
            ["right operand"] = ("u * (u - ", "u", ")"),
            ["logic operator"] = ("(b .AND. ", "b", ")"),
            ["unary"] = ("- ", "u", ""),
            ["typed parentheses"] = ("(", "i", ")"),
            ["cast"] = ("(INT) ", "i", ""),
            ["conversion"] = ("INT(", "i", ")"),
            ["assignment"] = ("u := ", "u", ""),
            ["IIF"] = ("IIF(b, u, ", "u", ")"),
            ["call"] = ("Id(", "u", ")"),
            ["CLIPPER call"] = ("Clip(", "u", ")"),
            ["method call"] = ("n:M(", "u", ")"),
            ["constructor"] = ("Node{", "u", "}"),
            ["initializer"] = ("Node{}{P := ", "u", "}"),
            ["index"] = ("a[", "i", "]"),
            ["array"] = ("{", "u", "}"),
            ["array with elements"] = ("{u, ", "u", "}"),
            ["typed array"] = ("<OBJECT>{", "u", "}"),
            ["tuple"] = ("TUPLE{u, ", "u", "}"),
            ["macro"] = ("&(", "s", ")"),
            ["codeblock"] = ("{|| ", "u", "}"),
            ["codeblock with parameter"] = ("{|p#| ", "u", "}"),
            ["block codeblock"] = ("{|| \r\nRETURN ", "u", "\r\n}"),
            ["lambda"] = ("(System.Func<USUAL>) { => ", "u", "}"),
            ["lambda with parameter"] = ("(System.Func<INT,OBJECT>) {p# => ", "u", "}"),
            ["block lambda"] = ("(System.Func<USUAL>) { => \r\nRETURN ", "u", "\r\n}"),
            ["lambda in arguments"] = ("Call({ => ", "u", "})"),
            ["IF"] = ("IF b\r\n", "i := 1\r\n", "ENDIF\r\n"),
            ["IF ELSE"] = ("IF b\r\ni := 2\r\nELSE\r\n", "i := 1\r\n", "ENDIF\r\n"),
            ["IF with LOCAL"] = ("IF b\r\nLOCAL l# := 1 AS INT\r\n", "i := 1\r\n", "ENDIF\r\n"),
            ["DO WHILE"] = ("DO WHILE b\r\n", "i := 1\r\n", "ENDDO\r\n"),
            ["DO WHILE with LOCAL"] = ("DO WHILE b\r\nLOCAL l# := 1 AS INT\r\n", "i := 1\r\n", "ENDDO\r\n"),
            ["REPEAT"] = ("REPEAT\r\n", "i := 1\r\n", "UNTIL b\r\n"),
            ["FOR"] = ("FOR i := 1 TO 2\r\n", "i := 1\r\n", "NEXT\r\n"),
            ["FOR VAR"] = ("FOR VAR i# := 1 TO 3\r\n", "i := 1\r\n", "NEXT\r\n"),
            ["FOR LOCAL"] = ("FOR LOCAL i# := 1 AS USUAL TO u\r\n", "i := 1\r\n", "NEXT\r\n"),
            ["FOREACH"] = ("FOREACH VAR c# IN \"ab\"\r\n", "i := 1\r\n", "NEXT\r\n"),
            ["FOREACH array"] = ("FOREACH VAR c# IN a\r\n", "i := 1\r\n", "NEXT\r\n"),
            ["DO CASE"] = ("DO CASE\r\nCASE b\r\n", "i := 1\r\n", "ENDCASE\r\n"),
            ["SWITCH"] = ("SWITCH i\r\nCASE 1\r\n", "i := 1\r\n", "END SWITCH\r\n"),
            ["TRY"] = ("TRY\r\n", "i := 1\r\n", "CATCH e# AS System.Exception\r\ni := 2\r\nFINALLY\r\ni := 3\r\nEND TRY\r\n"),
            ["BEGIN SEQUENCE"] = ("BEGIN SEQUENCE\r\n", "i := 1\r\n", "RECOVER USING u\r\ni := 2\r\nEND SEQUENCE\r\n"),
            ["BEGIN USING"] = ("BEGIN USING VAR m# := System.IO.MemoryStream{}\r\n", "i := 1\r\n", "END USING\r\n"),
            ["BEGIN LOCK"] = ("BEGIN LOCK o\r\n", "i := 1\r\n", "END LOCK\r\n"),
            ["WITH"] = ("WITH n\r\n", "i := 1\r\n", "END WITH\r\n"),
            ["AWAIT in IF"] = ("IF b\r\n", "AWAIT t\r\n", "ENDIF\r\n"),
            ["AWAIT in FOR"] = ("FOR VAR i# := 1 TO 3\r\n", "AWAIT t\r\n", "NEXT\r\n"),
            ["AWAIT in SWITCH"] = ("SWITCH i\r\nCASE 1\r\n", "AWAIT t\r\n", "END SWITCH\r\n"),
            ["AWAIT in FOREACH"] = ("FOREACH VAR c# IN l\r\n", "AWAIT t\r\n", "NEXT\r\n"),
            ["AWAIT in BEGIN USING"] = ("BEGIN USING VAR m# := System.IO.MemoryStream{}\r\n", "AWAIT t\r\n", "END USING\r\n"),
            ["AWAIT in TRY"] = ("TRY\r\n", "AWAIT t\r\n", "CATCH\r\nAWAIT t\r\nFINALLY\r\nAWAIT t\r\nEND TRY\r\n"),
            ["AWAIT in BEGIN SEQUENCE"] = ("BEGIN SEQUENCE\r\n", "AWAIT t\r\n", "RECOVER\r\nAWAIT t\r\nEND SEQUENCE\r\n"),
            ["AWAIT in CATCH only"] = ("TRY\r\n", "i := 1\r\n", "CATCH\r\nAWAIT t\r\nEND TRY\r\n"),
            ["AWAIT of FOREACH"] = ("FOREACH AWAIT VAR c# IN e\r\n", "i := 1\r\n", "NEXT\r\n"),
            ["AWAIT in FOREACH AWAIT"] = ("FOREACH AWAIT VAR c# IN e\r\n", "AWAIT t\r\n", "NEXT\r\n"),
            ["AWAIT of FOREACH in TRY"] = ("TRY\r\nFOREACH AWAIT VAR c# IN e\r\n", "i := 1\r\n", "NEXT\r\nFINALLY\r\ni := 1\r\nEND TRY\r\n"),
            ["AWAIT of USING"] = ("BEGIN USING AWAIT VAR c# := d\r\n", "i := 1\r\n", "END USING\r\n"),
            ["YIELD in FOREACH AWAIT"] = ("FOREACH AWAIT VAR c# IN e\r\n", "YIELD RETURN 1\r\n", "NEXT\r\n"),
            ["YIELD in FOR"] = ("FOR VAR i# := 1 TO 3\r\n", "YIELD RETURN 1\r\n", "NEXT\r\n"),
            ["YIELD in FOREACH"] = ("FOREACH VAR c# IN l\r\n", "YIELD RETURN 1\r\n", "NEXT\r\n"),
            ["YIELD in TRY"] = ("TRY\r\n", "YIELD RETURN 1\r\n", "FINALLY\r\ni := 1\r\nEND TRY\r\n"),
            ["LOCAL FUNCTION"] = ("LOCAL FUNCTION L#() AS INT\r\n", "RETURN 1\r\n", "RETURN 1\r\nEND FUNCTION\r\n"),
        };

        private static string Source(string kind, int depth)
        {
            var (open, inner, close) = s_nests[kind];
            var nest = string.Concat(Enumerable.Range(0, depth).Select(n => open.Replace("#", n.ToString()))) + inner
                + string.Concat(Enumerable.Range(0, depth).Reverse().Select(n => close.Replace("#", n.ToString())));
            if (kind == "LOCAL FUNCTION")
            {
                nest = nest.Replace("RETURN 1\r\nRETURN 1\r\n", "RETURN 1\r\n");
            }
            const string parameters = "(b AS LOGIC, i AS INT, l AS System.Collections.Generic.List<INT>, t AS System.Threading.Tasks.Task, e AS System.Collections.Generic.IAsyncEnumerable<INT>, d AS System.IAsyncDisposable)";
            if (kind.StartsWith("AWAIT"))
            {
                return "ASYNC FUNCTION F" + parameters + " AS System.Threading.Tasks.Task\r\n" + nest + "RETURN\r\n";
            }
            if (kind == "YIELD in FOREACH AWAIT")
            {
                return "ASYNC FUNCTION F" + parameters + " AS System.Collections.Generic.IAsyncEnumerable<INT>\r\n" + nest + "YIELD BREAK\r\n";
            }
            if (kind.StartsWith("YIELD"))
            {
                return "FUNCTION F" + parameters + " AS System.Collections.Generic.IEnumerable<INT>\r\n" + nest + "YIELD BREAK\r\n";
            }
            return "USING System.Linq\r\nFUNCTION F(u AS USUAL, b AS LOGIC, i AS INT, s AS STRING, a AS ARRAY, n AS Node, o AS OBJECT) AS USUAL\r\nLOCAL v := NIL AS USUAL\r\n"
                + (open.EndsWith("\r\n") && !open.StartsWith("{") ? nest : (kind is "tuple" or "lambda" or "lambda with parameter" or "block lambda" ? "o := " : "v := ") + nest + "\r\n")
                + "RETURN v\r\n"
                + "FUNCTION Id(p AS USUAL) AS USUAL\r\nRETURN p\r\nFUNCTION Clip(p) CLIPPER\r\nRETURN p\r\n"
                + "FUNCTION Call(p AS System.Func<USUAL>) AS USUAL\r\nRETURN p()\r\n"
                + "CLASS Node\r\nPROPERTY P AS USUAL AUTO\r\nCONSTRUCTOR()\r\nCONSTRUCTOR(p AS USUAL)\r\nMETHOD M(p AS USUAL) AS USUAL\r\nRETURN p\r\nEND CLASS\r\n";
        }

        public static IEnumerable<object[]> Kinds() => s_nests.Keys.Select(kind => new object[] { kind });

        /// <summary>
        /// Code at the limit compiles or gives an error of a later step ("too long or complex"), without and with debug code, which
        /// needs more stack for some statements; one nest more is the parser's error. The bridge checks the stack and may refuse the
        /// deepest code of some kinds in this build; then the deepest code that it lets through is compiled.
        /// </summary>
        [Theory]
        [MemberData(nameof(Kinds))]
        public void AtTheLimit_CompilesOnAnOrdinaryStack(string kind)
        {
            int limit = Limit(kind);
            foreach (var debug in new[] { "/debug-", "/debug+" })
            {
                // the kind itself is valid code
                Assert.Empty(Errors(Source(kind, 2), debug));
                int depth = limit;
                var errors = Errors(Source(kind, depth), debug);
                while (errors.Count == 1 && errors[0].Contains("too deeply for the stack") && depth > 100)
                {
                    depth -= depth / 12;
                    errors = Errors(Source(kind, depth), debug);
                }
                Assert.True(errors.All(e => e.StartsWith("XS8078")), kind + " " + depth + " " + debug + ": " + string.Join("\n", errors.Take(3)));
                Assert.Contains("nested too deeply", Assert.Single(Errors(Source(kind, limit + 1), debug)));
            }
        }

        /// <summary>The deepest nesting of <paramref name="kind"/> without the XS9002 of the parser.</summary>
        private static int Limit(string kind)
        {
            int allowed = 1, beyond = 2000;
            while (beyond - allowed > 1)
            {
                int depth = (allowed + beyond) / 2;
                var tree = XsSyntaxTree.ParseText(SourceText.From(Source(kind, depth)), LexParity.OptionsFor("VO", null, noStdDef: true), XsParseMode.Compiler);
                if (tree.GetParseDiagnostics().Any(d => d.GetMessage().Contains("nested too deeply")))
                {
                    beyond = depth;
                }
                else
                {
                    allowed = depth;
                }
            }
            return allowed;
        }

        /// <summary>
        /// The levels are measured for the Release build. A Debug build of the compiler, with its larger stack frames (no inlining, a
        /// slot for each temporary), needs far more stack for a level, so it gets a larger stack and only the errors are tested there.
        /// </summary>
#if DEBUG
        private const int StackSize = 64 * 1024 * 1024;
#else
        private const int StackSize = 1024 * 1024;
#endif

        private static List<string> Errors(string source, params string[] options)
        {
            var errors = new List<string>();
            Exception? failure = null;
            var thread = new Thread(() =>
            {
                try
                {
                    errors = TestCompiler.Compile(source, "VO", out _, options);
                }
                catch (Exception e)
                {
                    failure = e;
                }
            }, StackSize);
            thread.Start();
            thread.Join();
            if (failure != null)
            {
                ExceptionDispatchInfo.Capture(failure).Throw();
            }
            return errors;
        }
    }
}
