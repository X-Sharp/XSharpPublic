//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Linq;
using System.Runtime.ExceptionServices;
using System.Threading;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// A long operator chain nests one binary expression per operand (a string built over thousands of continued lines,
    /// "..." + CRLF; per line). Every walk over the tree must cope with that depth on an ordinary 1 MB thread stack: a stack
    /// overflow cannot be caught and kills the editor. The chain ends in a multi-line codeblock with an IF block, so the walks
    /// that skip through expressions must still find the statements inside them.
    /// </summary>
    public class DeepExpressionTests
    {
        private const int Terms = 5000;

        private static readonly string s_source = CreateSource();

        private static string CreateSource()
        {
            var sb = new System.Text.StringBuilder();
            sb.Append("FUNCTION Start(x AS LOGIC) AS STRING\r\n    LOCAL c AS STRING\r\n    c := \"a\" + CRLF;\r\n");
            for (int i = 0; i < Terms; i++)
            {
                sb.Append("        + \"line ").Append(i).Append("\" + CRLF;\r\n");
            }
            sb.Append("        + Eval({||\r\n            IF x\r\n                ? 1\r\n            ENDIF\r\n            RETURN \"b\"\r\n            })\r\n    RETURN c\r\n");
            return sb.ToString();
        }

        /// <summary>Runs <paramref name="action"/> on a thread with a 1 MB stack (the default of a Windows thread) and rethrows its exception.</summary>
        private static void OnOrdinaryStack(Action action) => OnStack(1024 * 1024, action);

        /// <summary>Runs <paramref name="action"/> on a thread with a stack of <paramref name="stackSize"/> bytes and rethrows its exception.</summary>
        private static void OnStack(int stackSize, Action action)
        {
            Exception? error = null;
            var thread = new Thread(() =>
            {
                try
                {
                    action();
                }
                catch (Exception e)
                {
                    error = e;
                }
            }, stackSize);
            thread.Start();
            thread.Join();
            if (error != null)
            {
                ExceptionDispatchInfo.Capture(error).Throw();
            }
        }

        [Fact]
        public void Parse_BothModes_LosslessWithoutDiagnostics()
        {
            OnOrdinaryStack(() =>
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var tree = XsSyntaxTree.ParseText(SourceText.From(s_source), XSharpParseOptions.Default, mode);
                    Assert.Equal(s_source, tree.Root.ToFullString());
                    Assert.Empty(tree.GetParseDiagnostics());
                }
            });
        }

        [Fact]
        public void IdeAdapter_FindsTheBlockBehindTheChain()
        {
            OnOrdinaryStack(() =>
            {
                var file = XsIdeAdapter.Build(s_source, "deep.prg", new IdeOptions { Dialect = "Core", Blocks = true, Locals = true });
                Assert.True(string.IsNullOrEmpty(file.Crash), file.Crash);
                Assert.Empty(file.Unsupported);
                var block = Assert.Single(file.Blocks);
                Assert.Equal("IF", s_source.Substring(block.Token.Start, 2));
                Assert.Equal(new[] { "c" }, file.LocalsByEntity.Values.Single().Select(l => l.Name));
            });
        }

        /// <summary>
        /// The facade the VS integration calls on the walker's, the thread pool's and the UI thread: the
        /// chain of this class parsed and updated on a 1 MB stack.
        /// </summary>
        [Fact]
        public void Facade_DeepChain_OneMegabyteStack() => AssertFacadeSurvives(s_source, 1024 * 1024);

        /// <summary>
        /// Deep nesting on a 1 MB stack, with every option set of the VS integration: before the nesting budget these were the depths the stack guard
        /// let through (about 80% of the measured Debug maxima: IF 511, DO WHILE 630, parentheses 717, codeblocks 555, lambdas
        /// 598, generic type arguments 405, namespaces 860). Now the nesting budget (XsLanguageParser.MaxNestingDepth) ends each of them
        /// with the depth diagnostic before the stack runs short; every parse and update succeeds.
        /// </summary>
        [Theory]
        [InlineData("if", 100)]
        [InlineData("if", 400)]
        [InlineData("dowhile", 500)]
        [InlineData("parens", 550)]
        [InlineData("codeblocks", 450)]
        [InlineData("lambdas", 450)]
        [InlineData("generic", 300)]
        [InlineData("namespace", 650)]
        public void Facade_DeepNesting_OneMegabyteStack(string shape, int depth)
            => AssertFacadeSurvives(NestedSource(shape, depth), 1024 * 1024, options => ExpectedDepthDiagnostics(shape, depth, options.SkipBodies));

        /// <summary>The nesting budget of the parser (XsLanguageParser.MaxNestingDepth).</summary>
        private const int MaxNestingDepth = 1100;

        /// <summary>The argument of the XS9002 that the parser reports when the budget runs out.</summary>
        private const string DepthMessage = "the code is nested too deeply here; split the expression or move code to another function";

        /// <summary>
        /// The deepest level of <see cref="NestedSource"/> as XsLanguageParser counts levels (MaxNestingDepth): three per member and per
        /// statement block (the function body and each IF / DO WHILE block), two per sub-expression (the statement's expression, the right
        /// operand of :=, each parenthesis, prefix operand, AWAIT and alias), nine per codeblock or lambda with its expression, six per
        /// generic argument list. The function is level 3, its body 6, so RETURN 1 in a body nested <c>n</c> blocks deep is level 3n + 8
        /// and the innermost x of <c>u := ...</c> nested <c>n</c> parentheses deep is level 2n + 10. A dotted name is a loop, no nesting.
        /// </summary>
        private static int Levels(string shape, int depth) => shape switch
        {
            "if" or "dowhile" => (3 * depth) + 8,               // FUNCTION, its body, one block per level, RETURN 1's expression
            "namespace" => (3 * depth) + 8,                     // one member per namespace, FUNCTION Inner, its body, RETURN 1's expression
            "generic" => (6 * depth) + 6,                       // FUNCTION, its body, one generic argument list per level
            "dotted" => 14,                                     // FUNCTION, its body, the LOCAL's value, the object creation's arguments
            "codeblocks" or "lambdas" => (9 * depth) + 10,      // as below, each with the levels of its expression
            _ => (2 * depth) + 10,                              // FUNCTION, its body, u := ..., its right operand, one per level
        };

        /// <summary>The deepest level with skimmed bodies (IdeParseOptions.SkipBodies): only the members are parsed.</summary>
        private static int SkimLevels(string shape, int depth) => shape == "namespace" ? (3 * depth) + 3 : 3;

        /// <summary>The number of depth diagnostics a parse of <see cref="NestedSource"/> has: one beyond the budget, none within it.</summary>
        private static int ExpectedDepthDiagnostics(string shape, int depth, bool skipBodies)
            => (skipBodies ? SkimLevels(shape, depth) : Levels(shape, depth)) > MaxNestingDepth ? 1 : 0;

        private static int DepthDiagnostics(XsSyntaxTree tree)
            => tree.GetParseDiagnostics().Count(d => d.Id == "XS9002" && d.GetMessage().Contains(DepthMessage));

        /// <summary>
        /// Beyond the budget each nesting kind ends with exactly one diagnostic (XS9002, <see cref="DepthMessage"/>), the
        /// tree keeps the whole text, nothing crashes; with both parse modes and with every option set of the VS integration (skimmed
        /// bodies are not parsed, so only the namespaces count there).
        /// </summary>
        [Theory]
        [InlineData("if", 365)]
        [InlineData("if", 1000)]
        [InlineData("if", 10000)]
        [InlineData("dowhile", 365)]
        [InlineData("dowhile", 1000)]
        [InlineData("dowhile", 10000)]
        [InlineData("parens", 546)]
        [InlineData("parens", 1000)]
        [InlineData("parens", 10000)]
        [InlineData("codeblocks", 122)]
        [InlineData("codeblocks", 1000)]
        [InlineData("codeblocks", 10000)]
        [InlineData("lambdas", 122)]
        [InlineData("lambdas", 1000)]
        [InlineData("lambdas", 10000)]
        [InlineData("generic", 183)]
        [InlineData("generic", 1000)]
        [InlineData("generic", 10000)]
        [InlineData("namespace", 365)]
        [InlineData("namespace", 1000)]
        [InlineData("namespace", 10000)]
        public void DepthLimit_EachKind_BeyondLimit_OneDiagnostic(string shape, int depth)
        {
            var source = NestedSource(shape, depth);
            OnOrdinaryStack(() =>
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var tree = XsSyntaxTree.ParseText(SourceText.From(source), XSharpParseOptions.Default, mode);
                    Assert.Equal(source, tree.Root.ToFullString());
                    var diagnostic = Assert.Single(tree.GetParseDiagnostics());
                    Assert.Equal("XS9002", diagnostic.Id);
                    Assert.Contains(DepthMessage, diagnostic.GetMessage(), StringComparison.Ordinal);
                }
                foreach (var options in FacadeOptions())
                {
                    var doc = XsIdeDocument.Parse(source, options);
                    Assert.True(string.IsNullOrEmpty(doc.Current.File.Crash), doc.Current.File.Crash);
                    Assert.Equal(source, doc.Tree.Root.ToFullString());
                    Assert.Equal(ExpectedDepthDiagnostics(shape, depth, options.SkipBodies), DepthDiagnostics(doc.Tree));
                }
            });
        }

        /// <summary>The deepest nesting of each kind within the budget: no diagnostic on a 1 MB stack, in both modes.</summary>
        [Theory]
        [InlineData("if", 364)]
        [InlineData("dowhile", 364)]
        [InlineData("parens", 545)]
        [InlineData("codeblocks", 121)]
        [InlineData("lambdas", 121)]
        [InlineData("generic", 182)]
        [InlineData("namespace", 364)]
        public void DepthLimit_EachKind_AtLimit_NoDiagnostic(string shape, int depth)
        {
            Assert.InRange(Levels(shape, depth), 1, MaxNestingDepth);
            Assert.True(Levels(shape, depth + 1) > MaxNestingDepth);
            var source = NestedSource(shape, depth);
            OnOrdinaryStack(() =>
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var tree = XsSyntaxTree.ParseText(SourceText.From(source), XSharpParseOptions.Default, mode);
                    Assert.Equal(source, tree.Root.ToFullString());
                    Assert.Empty(tree.GetParseDiagnostics());
                }
            });
        }

        /// <summary>A deep FUNCTION keeps its entity, and the member behind it parses as without the deep one (one diagnostic only).</summary>
        [Fact]
        public void DepthLimit_NextMemberIntact()
        {
            var source = NestedSource("if", 1000) + "FUNCTION g() AS INT\r\n    RETURN 1\r\n";
            OnOrdinaryStack(() =>
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var tree = XsSyntaxTree.ParseText(SourceText.From(source), XSharpParseOptions.Default, mode);
                    Assert.Equal(source, tree.Root.ToFullString());
                    Assert.Equal(2, tree.Root.Members.Count);
                    Assert.Equal("Nested", Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]).Identifier.Text);
                    var g = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
                    Assert.Equal("g", g.Identifier.Text);
                    Assert.IsType<ReturnStatementSyntax>(Assert.Single(g.Body.Statements));
                    var diagnostic = Assert.Single(tree.GetParseDiagnostics());
                    Assert.Contains(DepthMessage, diagnostic.GetMessage(), StringComparison.Ordinal);
                }
            });
        }

        /// <summary>
        /// The other member forms around a deep construct: a body with its END line, a deep accessor body (the property keeps its
        /// header), a local function in a deep body, and the members that end as a whole (a deep header type, a deep GLOBAL initializer, a
        /// deep enum value: the run includes the member's own END line). Each has one diagnostic, the text is kept, and the FUNCTION
        /// behind it parses intact.
        /// </summary>
        [Theory]
        [InlineData("FUNCTION f(x AS LOGIC) AS INT\r\n{ifs}RETURN 1\r\n{endifs}RETURN 0\r\nEND FUNCTION\r\n")]
        [InlineData("CLASS C\r\nPROPERTY P AS INT\r\n    GET\r\n{ifs}RETURN 1\r\n{endifs}RETURN 0\r\n    END GET\r\nEND PROPERTY\r\nEND CLASS\r\n")]
        [InlineData("FUNCTION f(x AS LOGIC) AS INT\r\n    LOCAL FUNCTION inner() AS INT\r\n        RETURN 2\r\n    END FUNCTION\r\n{ifs}RETURN 1\r\n{endifs}RETURN 0\r\nEND FUNCTION\r\n")]
        [InlineData("FUNCTION f() AS {generic}\r\n    RETURN NULL\r\nEND FUNCTION\r\n")]
        [InlineData("GLOBAL g := {parens}\r\n")]
        [InlineData("ENUM E\r\n    A := {parens}\r\n    B\r\nEND ENUM\r\n")]
        public void DepthLimit_MemberForms_OneDiagnostic(string template)
        {
            var ifs = new System.Text.StringBuilder();
            var endifs = new System.Text.StringBuilder();
            for (int i = 0; i < 700; i++)
            {
                ifs.Append("IF x\r\n");
                endifs.Append("ENDIF\r\n");
            }
            var source = template.Replace("{ifs}", ifs.ToString()).Replace("{endifs}", endifs.ToString())
                .Replace("{generic}", string.Concat(Enumerable.Repeat("List<", 200)) + "INT" + string.Concat(Enumerable.Repeat(" >", 200)))
                .Replace("{parens}", new string('(', 700) + "1" + new string(')', 700))
                + "FUNCTION g() AS INT\r\n    RETURN 1\r\n";
            OnOrdinaryStack(() =>
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var tree = XsSyntaxTree.ParseText(SourceText.From(source), XSharpParseOptions.Default, mode);
                    Assert.Equal(source, tree.Root.ToFullString());
                    var diagnostic = Assert.Single(tree.GetParseDiagnostics());
                    Assert.Contains(DepthMessage, diagnostic.GetMessage(), StringComparison.Ordinal);
                    var g = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Last());
                    Assert.Equal("g", g.Identifier.Text);
                    Assert.IsType<ReturnStatementSyntax>(Assert.Single(g.Body.Statements));
                    if (template.StartsWith("FUNCTION f(x", StringComparison.Ordinal) || template.StartsWith("CLASS", StringComparison.Ordinal))
                    {
                        Assert.Equal(2, tree.Root.Members.Count);       // the deep member keeps its header and its END line
                    }
                }
            });
        }

        /// <summary>
        /// The budget is shared by all kinds: a namespace, a function in it, an IF block in its body, a codeblock in the RETURN of
        /// that block and parentheses in the codeblock. Levels (Levels above): BEGIN NAMESPACE 3, FUNCTION 6, its body 9, the IF block 12,
        /// the RETURN's expression 14, the codeblock 21, its expression 23, and two per parenthesis.
        /// </summary>
        [Fact]
        public void DepthLimit_MixedKinds_Boundary()
        {
            const int LevelsAroundParentheses = 23;
            const int ParenthesesAtLimit = (MaxNestingDepth - LevelsAroundParentheses) / 2;     // 538: the innermost x is level 1099
            static string Source(int parentheses)
                => "BEGIN NAMESPACE N\r\nFUNCTION F(x AS LOGIC) AS USUAL\r\n    IF x\r\n        RETURN {|| " + new string('(', parentheses) + "x"
                    + new string(')', parentheses) + " }\r\n    ENDIF\r\n    RETURN NIL\r\nEND NAMESPACE\r\n";
            OnOrdinaryStack(() =>
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var atLimit = XsSyntaxTree.ParseText(SourceText.From(Source(ParenthesesAtLimit)), XSharpParseOptions.Default, mode);
                    Assert.Empty(atLimit.GetParseDiagnostics());
                    var beyond = XsSyntaxTree.ParseText(SourceText.From(Source(ParenthesesAtLimit + 1)), XSharpParseOptions.Default, mode);
                    Assert.Equal(Source(ParenthesesAtLimit + 1), beyond.Root.ToFullString());
                    var diagnostic = Assert.Single(beyond.GetParseDiagnostics());
                    Assert.Contains(DepthMessage, diagnostic.GetMessage(), StringComparison.Ordinal);
                }
            });
        }

        /// <summary>
        /// A deep METHOD in a class, edited incrementally inside its body, at its header, just behind it and in the next
        /// method: every incremental tree equals the full parse of its text, the depth diagnostic included (the slice parser starts at
        /// the depth of the class).
        /// </summary>
        [Fact]
        public void DepthLimit_IncrementalEqualsFull_InClass()
        {
            var sb = new System.Text.StringBuilder("CLASS C\r\nMETHOD Deep(x AS LOGIC) AS INT\r\n");
            for (int i = 0; i < 1000; i++)
            {
                sb.Append(' ', i % 40).Append("IF x\r\n");
            }
            sb.Append("RETURN 1\r\n");
            for (int i = 999; i >= 0; i--)
            {
                sb.Append(' ', i % 40).Append("ENDIF\r\n");
            }
            sb.Append("RETURN 0\r\nMETHOD Next() AS INT\r\n    RETURN 2\r\nEND CLASS\r\n");
            var source = sb.ToString();
            OnOrdinaryStack(() =>
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var options = XSharpParseOptions.Default;
                    var tree = XsSyntaxTree.ParseText(SourceText.From(source), options, mode);
                    Assert.Equal(1, DepthDiagnostics(tree));
                    var edits = new Func<string, (int Position, int Delete, string Insert)>[]
                    {
                        text => (text.IndexOf("RETURN 1", StringComparison.Ordinal), 0, " "),                 // inside the deep body
                        text => (text.IndexOf("IF x", 2000, StringComparison.Ordinal) + 4, 0, " .AND. x"),    // an IF line inside it
                        text => (text.IndexOf("Deep(", StringComparison.Ordinal) + 4, 0, "er"),               // its header
                        text => (text.IndexOf("METHOD Next", StringComparison.Ordinal), 0, "\r\n"),           // just behind it
                        text => (text.IndexOf("RETURN 2", StringComparison.Ordinal) + 8, 0, "3"),             // in the next method
                        text => (text.IndexOf("RETURN 0", StringComparison.Ordinal) + 8, 0, "\r\n    y := 1"),  // the last line of the deep body
                    };
                    foreach (var edit in edits)
                    {
                        var (position, delete, insert) = edit(tree.Text.ToString());
                        Assert.True(position >= 0);
                        tree = IncrementalTests.Edit(tree, position, delete, insert);
                        IncrementalTests.AssertEqualsFullParse(tree, options);
                        Assert.Equal(1, DepthDiagnostics(tree));
                    }
                }
            });
        }

        /// <summary>
        /// Edits that take a member across the budget and back, incrementally: a value in an enum (its members are no ParseMember, so the
        /// slice parser lets the exception out and the enum is re-parsed as a whole) and a statement in a method of a namespace's class.
        /// </summary>
        [Fact]
        public void DepthLimit_IncrementalEqualsFull_EditsCrossTheLimit()
        {
            const string Source = "BEGIN NAMESPACE N\r\nENUM E\r\n    A := 1\r\n    B\r\nEND ENUM\r\nCLASS C\r\nMETHOD M() AS INT\r\n    RETURN 1\r\nEND CLASS\r\nEND NAMESPACE\r\n";
            string open = new string('(', 700), close = new string(')', 700);
            OnOrdinaryStack(() =>
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var options = XSharpParseOptions.Default;
                    var tree = XsSyntaxTree.ParseText(SourceText.From(Source), options, mode);
                    foreach (var anchor in new[] { "A := ", "RETURN " })
                    {
                        int position = tree.Text.ToString().IndexOf(anchor, StringComparison.Ordinal) + anchor.Length;
                        tree = IncrementalTests.Edit(tree, position + 1, 0, close);      // behind the value 1
                        tree = IncrementalTests.Edit(tree, position, 0, open);           // in front of it: now beyond the budget
                        IncrementalTests.AssertEqualsFullParse(tree, options);
                        Assert.Equal(1, DepthDiagnostics(tree));
                        tree = IncrementalTests.Edit(tree, position, open.Length, "");   // back within it
                        tree = IncrementalTests.Edit(tree, position + 1, close.Length, "");
                        IncrementalTests.AssertEqualsFullParse(tree, options);
                        Assert.Empty(tree.GetParseDiagnostics());
                    }
                }
            });
        }

        /// <summary>
        /// 10,000 nested IF blocks parse in linear time (before the budget the block terminators made it quadratic: 3–4 s in Debug).
        /// Asserts the growth from 1,000 to 10,000 levels (linear about 10x, quadratic about 100x) rather than a wall clock, so a slow or
        /// throttled machine (hosted CI runners, E-cores) does not fail it; each size takes the best of three runs.
        /// </summary>
        [Fact]
        public void DepthLimit_Linear()
        {
            var small = NestedSource("if", 1000);
            var large = NestedSource("if", 10000);
            OnOrdinaryStack(() =>
            {
                XsSyntaxTree.ParseText(SourceText.From(NestedSource("if", 200)), XSharpParseOptions.Default).GetParseDiagnostics();     // JIT
                double smallTicks = BestOfThree(small);
                double largeTicks = BestOfThree(large);
                double ratio = largeTicks / Math.Max(smallTicks, 1);
                Assert.True(ratio < 40, "1,000 -> 10,000 nested IF blocks grew " + ratio.ToString("F1") + "x ("
                    + (smallTicks / System.Diagnostics.Stopwatch.Frequency * 1000).ToString("F1") + " ms -> "
                    + (largeTicks / System.Diagnostics.Stopwatch.Frequency * 1000).ToString("F1") + " ms)");
            });

            static double BestOfThree(string source)
            {
                long best = long.MaxValue;
                for (int i = 0; i < 3; i++)
                {
                    var watch = System.Diagnostics.Stopwatch.StartNew();
                    var tree = XsSyntaxTree.ParseText(SourceText.From(source), XSharpParseOptions.Default);
                    int count = DepthDiagnostics(tree);
                    watch.Stop();
                    Assert.Equal(1, count);
                    best = Math.Min(best, watch.ElapsedTicks);
                }
                return best;
            }
        }

        /// <summary>
        /// A function whose body nests <paramref name="depth"/> levels of <paramref name="shape"/>: statement blocks (IF, DO WHILE), or
        /// one expression of nested parentheses, codeblocks, lambdas, unary minus, AWAIT or aliases (a-&gt;a-&gt;x), nested generic type
        /// arguments, a dotted name of <paramref name="depth"/> parts (as a type and as a constructor call), or nested namespaces.
        /// </summary>
        internal static string NestedSource(string shape, int depth)
        {
            var sb = new System.Text.StringBuilder();
            switch (shape)
            {
                case "if":
                case "dowhile":
                    sb.Append("FUNCTION Nested(x AS LOGIC) AS INT\r\n");
                    for (int i = 0; i < depth; i++)
                    {
                        sb.Append(' ', i % 40).Append(shape == "if" ? "IF x\r\n" : "DO WHILE x\r\n");
                    }
                    sb.Append("RETURN 1\r\n");
                    for (int i = depth - 1; i >= 0; i--)
                    {
                        sb.Append(' ', i % 40).Append(shape == "if" ? "ENDIF\r\n" : "ENDDO\r\n");
                    }
                    sb.Append("RETURN 0\r\n");
                    break;
                case "namespace":
                    for (int i = 0; i < depth; i++)
                    {
                        sb.Append("BEGIN NAMESPACE N").Append(i).Append("\r\n");
                    }
                    sb.Append("FUNCTION Inner() AS INT\r\n    RETURN 1\r\n");
                    for (int i = 0; i < depth; i++)
                    {
                        sb.Append("END NAMESPACE\r\n");
                    }
                    break;
                case "generic":
                    sb.Append("FUNCTION Nested() AS INT\r\n    LOCAL x AS ");
                    for (int i = 0; i < depth; i++)
                    {
                        sb.Append("List<");
                    }
                    sb.Append("INT");
                    for (int i = 0; i < depth; i++)
                    {
                        sb.Append(" >");
                    }
                    sb.Append("\r\n    RETURN 0\r\n");
                    break;
                case "dotted":
                    {
                        // a qualified type name and a constructor call on a dotted name: left deep trees, one level per dot
                        var name = new System.Text.StringBuilder("a");
                        for (int i = 1; i < depth; i++)
                        {
                            name.Append(".a");
                        }
                        sb.Append("FUNCTION Nested() AS INT\r\n    LOCAL x AS ").Append(name).Append("\r\n    LOCAL u := ").Append(name).Append("{}\r\n    RETURN 0\r\n");
                        break;
                    }
                default:
                    {
                        // one expression; the innermost operand is x
                        string open = shape switch { "parens" => "(", "codeblocks" => "{|| ", "lambdas" => "{ => ", "unary" => "- ", "await" => "AWAIT ", "alias" => "a->", _ => throw new ArgumentException(shape) };
                        string close = shape switch { "parens" => ")", "codeblocks" or "lambdas" => " }", _ => "" };
                        sb.Append("FUNCTION Nested(x AS INT) AS USUAL\r\n    LOCAL u AS USUAL\r\n    u := ");
                        for (int i = 0; i < depth; i++)
                        {
                            sb.Append(open);
                        }
                        sb.Append('x');
                        for (int i = 0; i < depth; i++)
                        {
                            sb.Append(close);
                        }
                        sb.Append("\r\n    RETURN u\r\n");
                        break;
                    }
            }
            return sb.ToString();
        }

        /// <summary>The option sets of the VS integration: the classifier's full model, the incremental member fragments (Locals off) and the walker's skim.</summary>
        private static IdeParseOptions[] FacadeOptions() => new[]
        {
            new IdeParseOptions { Dialect = "Core", Blocks = true, Locals = true, Comments = true },
            new IdeParseOptions { Dialect = "VO", Blocks = true, Comments = true },
            new IdeParseOptions { Dialect = "Core", Unsupported = false, SkipBodies = true },
        };

        /// <summary>
        /// The result succeeded and its tree has <paramref name="depthDiagnostics"/> depth diagnostics; with
        /// <paramref name="allowStackGuard"/> it may instead have failed with the stack guard's exception (IdeFile.Crash). With
        /// <paramref name="walkTokens"/> a successful result's token view (what the VS colorizer reads through TreeTokenSource) is walked
        /// over every line. Returns whether it succeeded.
        /// </summary>
        private static bool AssertSurvived(XsIdeDocument doc, IdeParseResult result, int depthDiagnostics, bool walkTokens, bool allowStackGuard)
        {
            var crash = result.File.Crash;
            if (string.IsNullOrEmpty(crash))
            {
                Assert.Equal(depthDiagnostics, DepthDiagnostics(doc.Tree));
                var view = result.Tokens;
                for (int line = 0; walkTokens && line < view.LineCount; line++)
                {
                    view.PiecesOnLine(line, false);
                    view.PiecesOnLine(line, true);
                }
                view.PieceAt(0);
                return true;
            }
            Assert.True(allowStackGuard, crash);
            Assert.Contains(nameof(InsufficientExecutionStackException), crash, StringComparison.Ordinal);
            Assert.Null(result.Tokens);
            return false;
        }

        /// <summary>
        /// Parses <paramref name="source"/> with the facade on a stack of <paramref name="stackSize"/> bytes, then updates it twice: an edit
        /// in the innermost line (the incremental path) and an append at the end. Every result succeeds with the depth diagnostics
        /// <paramref name="depthDiagnostics"/> gives for its options (none when null); with <paramref name="allowStackGuard"/> (a stack
        /// smaller than the 1 MB of every VS thread) a result may be a crash with the stack guard's exception instead.
        /// </summary>
        private static void AssertFacadeSurvives(string source, int stackSize, Func<IdeParseOptions, int>? depthDiagnostics = null, bool allowStackGuard = false)
        {
            int inner = source.IndexOf("RETURN 1", StringComparison.Ordinal);
            if (inner < 0)
            {
                int assignment = source.IndexOf(":=", StringComparison.Ordinal);
                inner = assignment < 0 ? -1 : source.IndexOf('x', assignment);
            }
            if (inner < 0)
            {
                inner = source.IndexOf("INT >", StringComparison.Ordinal);      // the innermost generic argument
            }
            if (inner < 0)
            {
                inner = source.Length / 2;
            }
            OnStack(stackSize, () =>
            {
                bool walkTokens = true;     // the token view of one successful result per source: the views of one text are walked alike
                foreach (var options in FacadeOptions())
                {
                    int expected = depthDiagnostics?.Invoke(options) ?? 0;
                    var doc = XsIdeDocument.Parse(source, options);
                    walkTokens &= !AssertSurvived(doc, doc.Current, expected, walkTokens, allowStackGuard);
                    AssertSurvived(doc, doc.Update(new[] { new IdeTextChange(inner, 0, " ") }), expected, walkTokens: false, allowStackGuard);
                    AssertSurvived(doc, doc.Update(new[] { new IdeTextChange(source.Length + 1, 0, "// end\r\n") }), expected, walkTokens: false, allowStackGuard);
                }
            });
        }

        /// <summary>
        /// Deep nesting never overflows the stack. Before the stack guard, 300 nested IF blocks overflowed a 1 MB stack
        /// in the adapter's BlockBuilder and ended the test host (a stack overflow cannot be caught; in VS it ends the IDE); with the
        /// guard alone they ended as IdeFile.Crash. Now the nesting budget ends every nesting kind with the depth diagnostic and every
        /// parse and update succeeds. A dotted name is no nesting but a flat chain: it has no depth diagnostic, and
        /// the walks over its left-deep tree (the parser's IsTypeLike and AsName, the adapter's TypeNodeText) are loops, so it parses
        /// without the stack guard too.
        /// </summary>
        [Theory]
        [InlineData("if", 300)]
        [InlineData("if", 1000)]
        [InlineData("if", 10000)]
        [InlineData("dowhile", 300)]
        [InlineData("dowhile", 1000)]
        [InlineData("dowhile", 10000)]
        [InlineData("parens", 10000)]
        [InlineData("codeblocks", 10000)]
        [InlineData("lambdas", 10000)]
        [InlineData("unary", 10000)]
        [InlineData("await", 10000)]
        [InlineData("alias", 10000)]
        [InlineData("dotted", 10000)]
        [InlineData("generic", 10000)]
        [InlineData("namespace", 10000)]
        public void Facade_VeryDeepNesting_SurvivesOnOneMegabyteStack(string shape, int depth)
            => AssertFacadeSurvives(NestedSource(shape, depth), 1024 * 1024, options => ExpectedDepthDiagnostics(shape, depth, options.SkipBodies));

        /// <summary>
        /// A thread with a smaller stack than the 1 MB of every VS thread that parses: 1,000 nested IF blocks on a 256 KB stack.
        /// The budget is sized for 1 MB, so here the stack guard may still end a parse as IdeFile.Crash; the process survives.
        /// </summary>
        [Fact]
        public void Facade_DeepNesting_QuarterMegabyteStack_Survives()
            => AssertFacadeSurvives(NestedSource("if", 1000), 256 * 1024, options => ExpectedDepthDiagnostics("if", 1000, options.SkipBodies), allowStackGuard: true);

        /// <summary>
        /// A left associative operator chain is parsed by a loop, not by recursion (ParseBinaryTail), and every walk over the tree keeps
        /// its own stack: 50,000 operands parse without a crash even on a 256 KB stack, where a recursion per operand would not fit.
        /// </summary>
        [Fact]
        public void Facade_LongOperatorChain_IsNoRecursion()
        {
            var sb = new System.Text.StringBuilder("FUNCTION Chain(a AS INT) AS INT\r\n    RETURN a");
            for (int i = 0; i < 50000; i++)
            {
                sb.Append(" + a");
            }
            sb.Append("\r\n");
            AssertFacadeSurvives(sb.ToString(), 256 * 1024);
        }

        [Fact]
        public void Oracle_Agrees()
        {
            OnOrdinaryStack(() =>
            {
                var result = XsOracle.Check(s_source, "", "Core");
                Assert.Equal(OracleVerdict.Ok, result.Antlr);
                Assert.Equal(OracleVerdict.Ok, result.New);
            });
        }

        /// <summary>
        /// A stray ')' in the middle of the chain: the walks that follow only the subtrees with an error mark (the diagnostics,
        /// the parser's HasReportedError) reach it at the depth of the chain.
        /// </summary>
        [Fact]
        public void SyntaxErrorInsideTheChain_IsReported()
        {
            int position = s_source.IndexOf("line " + (Terms / 2) + "\"", StringComparison.Ordinal) + ("line " + (Terms / 2) + "\"").Length;
            var broken = s_source.Insert(position, " )");
            OnOrdinaryStack(() =>
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var tree = XsSyntaxTree.ParseText(SourceText.From(broken), XSharpParseOptions.Default, mode);
                    Assert.Equal(broken, tree.Root.ToFullString());
                    Assert.NotEmpty(tree.GetParseDiagnostics());
                    var changed = (XsSyntaxTree)tree.WithChangedText(tree.Text.WithChanges(new TextChange(new TextSpan(position, 0), "x")));
                    Assert.Equal(broken.Insert(position, "x"), changed.Root.ToFullString());
                }
                var file = XsIdeAdapter.Build(broken, "deep.prg", new IdeOptions { Dialect = "Core", Blocks = true, Locals = true });
                Assert.True(string.IsNullOrEmpty(file.Crash), file.Crash);
                Assert.Equal(XsOracle.Check(broken, "", "Core").Antlr, XsOracle.Check(broken, "", "Core").New);
            });
        }

        [Fact]
        public void IncrementalReparse_InsideTheChain()
        {
            OnOrdinaryStack(() =>
            {
                var tree = XsSyntaxTree.ParseText(SourceText.From(s_source), XSharpParseOptions.Default);
                int position = s_source.IndexOf("line " + (Terms / 2), StringComparison.Ordinal);
                var changed = (XsSyntaxTree)tree.WithChangedText(tree.Text.WithChanges(new TextChange(new TextSpan(position, 0), "x")));
                Assert.Equal(s_source.Insert(position, "x"), changed.Root.ToFullString());
                Assert.Empty(changed.GetParseDiagnostics());
            });
        }

        /// <summary>A FoxPro DECLARE line whose return type nests 250 generic levels (deeper than the budget on its own).</summary>
        private static readonly string DeepDeclareLine = "DECLARE " + string.Concat(Enumerable.Repeat("List<", 250)) + "INT"
            + string.Join("", Enumerable.Repeat(" >", 250)) + " Foo IN bar\r\n";

        /// <summary>
        /// The recovery scans of a member or body beyond the budget (ParseTooDeepBody, ParseTooDeepMember) look ahead at each line
        /// for a block end or a member boundary; on a FoxPro DECLARE line that look-ahead scans the return type, which counts nesting
        /// levels. A type deeper than the budget made the scan throw out of the handler and the parse end as IdeFile.Crash. Now such a
        /// line is no boundary for the scan: the parse ends normally, the text is kept, and there is a depth diagnostic.
        /// </summary>
        [Theory]
        [InlineData("FUNCTION f(x AS LOGIC) AS INT\r\n{ifs}RETURN 1\r\n{endifs}{declare}RETURN 0\r\nENDFUNC\r\nFUNCTION g() AS INT\r\n    RETURN 2\r\nENDFUNC\r\n")]
        [InlineData("GLOBAL g := {parens}\r\n{declare}FUNCTION h() AS INT\r\n    RETURN 2\r\nENDFUNC\r\n")]
        public void DepthLimit_DeepTypeInRecoveryScan_NoCrash(string template)
        {
            var ifs = new System.Text.StringBuilder();
            var endifs = new System.Text.StringBuilder();
            for (int i = 0; i < 700; i++)
            {
                ifs.Append("IF x\r\n");
                endifs.Append("ENDIF\r\n");
            }
            var source = template.Replace("{ifs}", ifs.ToString()).Replace("{endifs}", endifs.ToString())
                .Replace("{parens}", new string('(', 700) + "1" + new string(')', 700)).Replace("{declare}", DeepDeclareLine);
            var options = ParserFoxClassTests.FoxOptions;
            OnOrdinaryStack(() =>
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var tree = XsSyntaxTree.ParseText(SourceText.From(source), options, mode);
                    Assert.Equal(source, tree.Root.ToFullString());
                    Assert.True(DepthDiagnostics(tree) >= 1);
                }
                var doc = XsIdeDocument.Parse(source, new IdeParseOptions { Dialect = "FoxPro" });
                Assert.True(string.IsNullOrEmpty(doc.Current.File.Crash), doc.Current.File.Crash);
            });
        }

        /// <summary>A generic type 200 levels deep (beyond the budget in a type header).</summary>
        private static readonly string DeepGeneric = string.Concat(Enumerable.Repeat("List<", 200)) + "INT" + string.Join("", Enumerable.Repeat(" >", 200));

        /// <summary>
        /// A type that runs out of the budget in its header or nested beyond the budget is skipped as a whole: its members and
        /// nested types up to its own END line (balanced like namespaces), or for a type without END line up to the line that ends it
        /// (the next type or a line that ends every type). One depth diagnostic, its members do not become members of the enclosing
        /// container, the FUNCTION behind it parses intact, and incremental edits give the full parse.
        /// </summary>
        [Theory]
        [InlineData("nested")]
        [InlineData("header")]
        [InlineData("headerNoEnd")]
        public void DepthLimit_DeepType_SkippedAsAWhole(string shape)
        {
            var sb = new System.Text.StringBuilder();
            switch (shape)
            {
                case "nested":
                    for (int i = 0; i < 700; i++)
                    {
                        sb.Append("CLASS C").Append(i).Append("\r\n");
                    }
                    sb.Append("METHOD M() AS INT\r\n    RETURN 1\r\n");
                    for (int i = 0; i < 700; i++)
                    {
                        sb.Append("END CLASS\r\n");
                    }
                    break;
                case "header":
                    sb.Append("CLASS C INHERIT ").Append(DeepGeneric).Append("\r\nMETHOD M() AS INT\r\n    RETURN 1\r\nMETHOD N() AS INT\r\n    RETURN 2\r\nEND CLASS\r\n");
                    break;
                case "headerNoEnd":
                    sb.Append("CLASS C INHERIT ").Append(DeepGeneric).Append("\r\nMETHOD M() AS INT\r\n    RETURN 1\r\nMETHOD N() AS INT\r\n    RETURN 2\r\n");
                    break;
            }
            sb.Append("FUNCTION g() AS INT\r\n    RETURN 3\r\n");
            var source = sb.ToString();
            OnOrdinaryStack(() =>
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var options = XSharpParseOptions.Default;
                    var tree = XsSyntaxTree.ParseText(SourceText.From(source), options, mode);
                    Assert.Equal(source, tree.Root.ToFullString());
                    Assert.Equal(1, DepthDiagnostics(tree));
                    var members = tree.Root.Members;
                    var g = Assert.IsType<FunctionDeclarationSyntax>(members[members.Count - 1]);
                    Assert.Equal("g", g.Identifier.Text);
                    // the deep type (whole, or the outer classes around one skipped run) and g; no method at the top level
                    Assert.DoesNotContain(members, m => m is MethodDeclarationSyntax);
                    if (shape != "nested")
                    {
                        Assert.Equal(2, members.Count);
                    }
                    foreach (var anchor in new[] { "RETURN 1", "RETURN 3" })
                    {
                        int position = tree.Text.ToString().IndexOf(anchor, StringComparison.Ordinal) + anchor.Length;
                        tree = IncrementalTests.Edit(tree, position, 0, "1");
                        IncrementalTests.AssertEqualsFullParse(tree, options);
                        Assert.Equal(1, DepthDiagnostics(tree));
                    }
                }
            });
        }

        /// <summary>
        /// The incremental parser's type-scan check (TypeScanEvents, a sub-parser at depth 0) passes the same
        /// look-ahead over the lines behind an edit in a type without END line; a DECLARE line deeper than the budget made it throw out
        /// of the incremental parse. Now the edit is parsed as the full parse of the new text.
        /// </summary>
        [Fact]
        public void DepthLimit_DeepTypeInIncrementalTypeScan_EqualsFull()
        {
            var source = "CLASS C\r\nMETHOD M() AS INT\r\n    RETURN 1\r\n" + DeepDeclareLine + "FUNCTION g() AS INT\r\n    RETURN 2\r\n";
            var options = ParserFoxClassTests.FoxOptions;
            OnOrdinaryStack(() =>
            {
                var tree = XsSyntaxTree.ParseText(SourceText.From(source), options, XsParseMode.Ide);
                foreach (var anchor in new[] { "RETURN 1", "RETURN 2" })
                {
                    int position = tree.Text.ToString().IndexOf(anchor, StringComparison.Ordinal) + anchor.Length;
                    tree = IncrementalTests.Edit(tree, position, 0, "1");
                    IncrementalTests.AssertEqualsFullParse(tree, options);
                }
            });
        }
    }
}
