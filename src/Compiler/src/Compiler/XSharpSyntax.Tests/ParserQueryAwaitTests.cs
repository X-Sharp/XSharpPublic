//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// LINQ queries (XSharp.g4 primary #queryExpression, linqQuery 1181..1215) and AWAIT (expression #awaitExpression).
    /// The shapes follow the ANTLR parser's reading, probed with the oracle on scratch files (probes p1/p2), except
    /// where a query clause keyword stands behind a parenthesized value: the clause keywords end a clause expression and are never the
    /// operand of a cast (ANTLR's full-context prediction casts <c>(l) WHERE (c)</c> when the rest of the query still parses).
    /// Every test runs in the Core and VO dialects and in both parse modes unless it says otherwise.
    /// </summary>
    public class ParserQueryAwaitTests
    {
        private static readonly XsParseMode[] Modes = { XsParseMode.Ide, XsParseMode.Compiler };

        private static readonly XSharpParseOptions[] Dialects = { XSharpParseOptions.Default, TestParser.VO };

        private static string Diagnostics(XsSyntaxTree tree)
            => string.Join("; ", tree.GetParseDiagnostics().Select(d => $"{d.Code}@{d.Location.SourceSpan.Start}+{d.Location.SourceSpan.Length}"));

        /// <summary>Parses the source in every dialect and mode (round trip, no diagnostics) and returns the trees.</summary>
        private static List<XsSyntaxTree> ParseAll(string src)
        {
            var trees = new List<XsSyntaxTree>();
            foreach (var options in Dialects)
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.True(!tree.GetParseDiagnostics().Any(), options.Dialect + " " + mode + " '" + src + "': " + Diagnostics(tree));
                    Assert.Equal(src, tree.Root.ToFullString());
                    trees.Add(tree);
                }
            }
            return trees;
        }

        /// <summary>The line inside a function has a diagnostic in every dialect and mode (as ANTLR reports it) and round-trips.</summary>
        private static void AssertError(string line)
        {
            var src = "FUNCTION F() AS USUAL\r\n" + line + "\r\n";
            foreach (var options in Dialects)
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.True(tree.GetParseDiagnostics().Any(), options.Dialect + " " + mode + " '" + line + "': no diagnostic");
                    Assert.Equal(src, tree.Root.ToFullString());
                }
            }
        }

        /// <summary>The single statement of a function body with <paramref name="line"/>; its shape is equal in every dialect and mode.</summary>
        private static StatementSyntax Statement(string line)
        {
            var statements = ParseAll("FUNCTION F() AS USUAL\r\n" + line + "\r\n")
                .Select(t => Assert.IsType<FunctionDeclarationSyntax>(t.Root.Members.Single()).Body.Statements.Single())
                .ToList();
            string ShapeOf(StatementSyntax s) => TreeDump.Shape(s) + " / " + TreeDump.Shape(ExpressionOf(s));
            Assert.All(statements, s => Assert.Equal(ShapeOf(statements[0]), ShapeOf(s)));
            return statements[0];
        }

        /// <summary>The expression of the statement: a declarator's initializer, the value of RETURN, or the expression itself.</summary>
        private static ExpressionSyntax? ExpressionOf(StatementSyntax statement) => statement switch
        {
            LocalDeclarationStatementSyntax l => l.Declarators.Single().Initializer,
            ReturnStatementSyntax r => r.Expression,
            ExpressionStatementSyntax e => e.Expressions.Single(),
            _ => null,
        };

        private static string Shape(string line) => TreeDump.Shape(ExpressionOf(Statement(line)));

        /// <summary>The query that is the initializer of <c>VAR q := ...</c>.</summary>
        private static QueryExpressionSyntax Query(string query)
            => Assert.IsType<QueryExpressionSyntax>(ExpressionOf(Statement("VAR q := " + query)));

        /// <summary>XSharp.g4 linqQuery: FROM, LET, WHERE, JOIN (with INTO), ORDERBY, SELECT, GROUP, continuations (probes p1 q01..q26).</summary>
        [Fact]
        public void Query_Forms()
        {
            // the U row of XSharp.Core/Functions/FileSearch.prg (the operand of the cast is the parenthesized sum)
            Assert.Equal("Query[From(DirectoryInfo IN Name), Where(Binary(!=)[Paren[Binary(&)[MemberAccess(:)[Name, Name], Cast[Id(FileAttributes), Paren[Binary(+)[Name, Name]]]]], Literal]), Select(Name)]",
                TreeDump.Shape(Query("FROM DirectoryInfo IN directories WHERE (DirectoryInfo:Attributes & (FileAttributes) (attributes + FA_NORMAL) ) != 0 SELECT DirectoryInfo")));

            var q = Query("FROM d IN dirs WHERE (d:Attributes & x) != 0 SELECT d");
            Assert.Equal("Query[From(d IN Name), Where(Binary(!=)[Paren[Binary(&)[MemberAccess(:)[Name, Name], Name]], Literal]), Select(Name)]", TreeDump.Shape(q));
            Assert.Equal(XsSyntaxKind.QueryExpression, q.Kind());
            Assert.Equal(XsSyntaxKind.FromClause, q.FromClause.Kind());
            Assert.Equal(XsSyntaxKind.FROM, q.FromClause.FromKeyword.Kind());
            Assert.Equal("d", q.FromClause.Identifier.Text);
            Assert.Equal(XsSyntaxKind.None, q.FromClause.AsKeyword.Kind());
            Assert.Null(q.FromClause.Type);
            Assert.Equal(XsSyntaxKind.IN, q.FromClause.InKeyword.Kind());
            Assert.Equal(XsSyntaxKind.QueryBody, q.Body.Kind());
            var where = Assert.IsType<WhereClauseSyntax>(q.Body.Clauses.Single());
            Assert.Equal(XsSyntaxKind.WhereClause, where.Kind());
            Assert.Equal(XsSyntaxKind.WHERE, where.WhereKeyword.Kind());
            var select = Assert.IsType<SelectClauseSyntax>(q.Body.SelectOrGroup);
            Assert.Equal(XsSyntaxKind.SelectClause, select.Kind());
            Assert.Equal(XsSyntaxKind.SELECT, select.SelectKeyword.Kind());
            Assert.Null(q.Body.Continuation);

            var typed = Query("FROM c AS Customer IN list ORDERBY c:Name DESCENDING SELECT c:Name");
            Assert.Equal("Query[From(c AS Id(Customer) IN Name), OrderBy(MemberAccess(:)[Name, Name] DESCENDING), Select(MemberAccess(:)[Name, Name])]", TreeDump.Shape(typed));
            Assert.Equal(XsSyntaxKind.AS, typed.FromClause.AsKeyword.Kind());
            var orderBy = Assert.IsType<OrderByClauseSyntax>(typed.Body.Clauses.Single());
            Assert.Equal(XsSyntaxKind.OrderByClause, orderBy.Kind());
            Assert.Equal(XsSyntaxKind.Ordering, orderBy.Orderings.Single().Kind());
            Assert.Equal(XsSyntaxKind.DESCENDING, orderBy.Orderings.Single().AscendingOrDescendingKeyword.Kind());

            var join = Query("FROM a IN x JOIN b IN y ON a:Id EQUALS b:Id INTO g SELECT g");
            Assert.Equal("Query[From(a IN Name), Join(b IN Name ON MemberAccess(:)[Name, Name] EQUALS MemberAccess(:)[Name, Name] INTO g), Select(Name)]", TreeDump.Shape(join));
            var joinClause = Assert.IsType<JoinClauseSyntax>(join.Body.Clauses.Single());
            Assert.Equal(XsSyntaxKind.JoinClause, joinClause.Kind());
            Assert.Equal(XsSyntaxKind.ON, joinClause.OnKeyword.Kind());
            Assert.Equal(XsSyntaxKind.EQUALS, joinClause.EqualsKeyword.Kind());
            Assert.Equal(XsSyntaxKind.INTO, joinClause.IntoKeyword.Kind());
            Assert.Equal("g", joinClause.IntoIdentifier.Text);
            Assert.Equal("Query[From(x IN Name), Join(y AS Id(Foo) IN Name ON Name EQUALS Name), Select(Name)]",
                TreeDump.Shape(Query("FROM x IN l JOIN y AS Foo IN m ON x EQUALS y SELECT x")));

            var let = Query("FROM a IN x LET b := a * 2 WHERE b > 1 SELECT b");
            Assert.Equal("Query[From(a IN Name), Let(b := Binary(*)[Name, Literal]), Where(Binary(>)[Name, Literal]), Select(Name)]", TreeDump.Shape(let));
            Assert.Equal(XsSyntaxKind.LetClause, let.Body.Clauses[0].Kind());

            var group = Query("FROM c IN list GROUP c BY c:City");
            Assert.Equal("Query[From(c IN Name), Group(Name BY MemberAccess(:)[Name, Name])]", TreeDump.Shape(group));
            var groupClause = Assert.IsType<GroupClauseSyntax>(group.Body.SelectOrGroup);
            Assert.Equal(XsSyntaxKind.GroupClause, groupClause.Kind());
            Assert.Equal(XsSyntaxKind.BY, groupClause.ByKeyword.Kind());

            // continuations, a second FROM, several orderings, typed range variables
            var into = Query("FROM x IN l GROUP x BY x:K INTO g SELECT g");
            Assert.Equal("Query[From(x IN Name), Group(Name BY MemberAccess(:)[Name, Name]), Into(g: Select(Name))]", TreeDump.Shape(into));
            Assert.Equal(XsSyntaxKind.QueryContinuation, into.Body.Continuation!.Kind());
            Assert.Equal("Query[From(x IN Name), Select(Name), Into(y: Where(Name), Select(Name))]", TreeDump.Shape(Query("FROM x IN l SELECT x INTO y WHERE y SELECT y")));
            Assert.Equal("Query[From(x IN Name), From(y IN MemberAccess(:)[Name, Name]), Select(Name)]", TreeDump.Shape(Query("FROM x IN l FROM y IN x:Items SELECT y")));
            Assert.Equal("Query[From(x IN Name), OrderBy(MemberAccess(:)[Name, Name] ASCENDING, MemberAccess(:)[Name, Name]), Select(Name)]",
                TreeDump.Shape(Query("FROM x IN l ORDERBY x:A ASCENDING, x:B SELECT x")));
            Assert.Equal("Query[From(x AS INT IN Name), Select(Name)]", TreeDump.Shape(Query("FROM x AS INT IN l SELECT x")));
            Assert.Equal("Query[From(x AS Generic(List)<INT> IN Name), Select(Name)]", TreeDump.Shape(Query("FROM x AS List<INT> IN l SELECT x")));
            Assert.Equal("Query[From(x IN Name), Select(Anonymous{MemberAccess(:)[Name, Name], B := MemberAccess(:)[Name, Name]})]",
                TreeDump.Shape(Query("FROM x IN l SELECT CLASS {x:A, B := x:B}")));
            Assert.Equal("Query[From(x IN Name), Select(Binary(+)[Invocation[MemberAccess(:)[Name, Name], Args(0)], Literal])]",
                TreeDump.Shape(Query("FROM x IN l SELECT x:ToString() + \"a\"")));
            // a clause keyword is a range variable or a name inside a clause (probes c01, c02)
            Assert.Equal("Query[From(where IN Name), Select(Name)]", TreeDump.Shape(Query("FROM where IN l SELECT where")));
            Assert.Equal("Query[From(x IN Name), Where(Name), Select(Invocation[MemberAccess(:)[Name, Name], Args(1)])]", TreeDump.Shape(Query("FROM x IN l WHERE x SELECT x:Foo(SELECT)")));
            // a query is a primary: in a QOUT statement, as an argument, in parentheses with a member behind them
            Assert.Equal("?[Query[From(x IN Name), Select(Name)]]", TreeDump.Shape(Statement("? FROM x IN l SELECT x")));
            Assert.Equal("Invocation[Name, Args(2)]", Shape("Foo(FROM x IN l SELECT x, 2)"));
            Assert.Equal("Invocation[MemberAccess(:)[Paren[Query[From(x IN Name), Select(Name)]], Name], Args(0)]", Shape("VAR q := (FROM x IN l SELECT x):ToList()"));
        }

        /// <summary>
        /// The query clause keywords end a clause expression and are never the operand of a cast (a known LINQ divergence):
        /// <c>WHERE (c) SELECT (a)</c>, <c>ORDERBY (x) DESCENDING</c> keep the parenthesized values. ANTLR agrees where a cast would
        /// leave the query without its SELECT (probes q08, q19, c10, c15..c20); where the rest still parses it casts (q06, q07, q20,
        /// c21: <c>IN (l) WHERE (c)</c> is the cast of the call WHERE(c) there), both readings parse without an error.
        /// </summary>
        [Fact]
        public void Query_ClauseKeywordsEndTheClauseExpression()
        {
            Assert.Equal("Query[From(x IN Name), Where(Paren[Name]), Select(Name)]", TreeDump.Shape(Query("FROM x IN l WHERE (c) SELECT x")));
            Assert.Equal("Query[From(x IN Paren[Name]), Where(Paren[Name]), Select(Paren[Name])]", TreeDump.Shape(Query("FROM x IN (l) WHERE (c) SELECT (a)")));
            Assert.Equal("Query[From(x IN Paren[Name]), Where(Paren[Binary(>)[Name, Literal]]), Select(Name)]", TreeDump.Shape(Query("FROM x IN (l) WHERE (y > 1) SELECT x")));
            Assert.Equal("Query[From(x IN Name), OrderBy(Paren[Name] DESCENDING), Select(Name)]", TreeDump.Shape(Query("FROM x IN l ORDERBY (x) DESCENDING SELECT x")));
            Assert.Equal("Query[From(x IN Name), OrderBy(Paren[Name] ASCENDING), Select(Name)]", TreeDump.Shape(Query("FROM x IN l ORDERBY (x) ASCENDING SELECT x")));
            Assert.Equal("Query[From(x IN Name), Where(Paren[Name]), Group(Name BY Name)]", TreeDump.Shape(Query("FROM x IN l WHERE (x) GROUP x BY x")));
            Assert.Equal("Query[From(x IN Name), Where(Paren[Name]), OrderBy(Name), Select(Name)]", TreeDump.Shape(Query("FROM x IN l WHERE (x) ORDERBY x SELECT x")));
            Assert.Equal("Query[From(x IN Name), Where(Paren[Name]), Let(y := Literal), Select(Name)]", TreeDump.Shape(Query("FROM x IN l WHERE (x) LET y := 1 SELECT x")));
            Assert.Equal("Query[From(x IN Name), Where(Paren[Name]), Join(y IN Name ON Name EQUALS Name), Select(Name)]",
                TreeDump.Shape(Query("FROM x IN l WHERE (x) JOIN y IN m ON x EQUALS y SELECT x")));
            Assert.Equal("Query[From(x IN Name), Where(Paren[Name]), From(y IN Name), Select(Name)]", TreeDump.Shape(Query("FROM x IN l WHERE (x) FROM y IN m SELECT x")));
            Assert.Equal("Query[From(x IN Name), Select(Paren[Name]), Into(g: Select(Name))]", TreeDump.Shape(Query("FROM x IN l SELECT (x) INTO g SELECT g")));
            Assert.Equal("Query[From(x IN Name), Group(Paren[Name] BY Paren[Name]), Into(g: Select(Name))]", TreeDump.Shape(Query("FROM x IN l GROUP (x) BY (x) INTO g SELECT g")));
            Assert.Equal("Query[From(x IN Name), Join(y IN Paren[Name] ON Paren[Name] EQUALS Paren[Name]), Select(Name)]",
                TreeDump.Shape(Query("FROM x IN l JOIN y IN (m) ON (x) EQUALS (y) SELECT x")));
            // a cast of a value that is no clause keyword stays a cast inside a clause
            Assert.Equal("Query[From(x IN Name), Where(Cast[LOGIC, Name]), Select(Cast[INT, Name])]", TreeDump.Shape(Query("FROM x IN l WHERE (LOGIC) x SELECT (INT) x")));
            // inside parentheses, brackets and lambda bodies no clause ends: the soft keyword is the operand of the cast there (probe d04)
            Assert.Equal("Query[From(x IN Name), Where(Invocation[MemberAccess(:)[Name, Name], Args(1)]), Select(Name)]",
                TreeDump.Shape(Query("FROM x IN l WHERE x:Any({ y => (T) select }) SELECT x")));
            var lambda = Assert.IsType<LambdaExpressionSyntax>(Assert.IsType<InvocationExpressionSyntax>(
                Assert.IsType<WhereClauseSyntax>(Query("FROM x IN l WHERE x:Any({ y => (T) select }) SELECT x").Body.Clauses.Single()).Condition).Arguments.Single().Expression);
            Assert.Equal("Lambda[Params(1), Cast[Id(T), Name]]", TreeDump.Shape(lambda));
            Assert.Equal("Query[From(x IN Name), Where(Invocation[Name, Args(1)]), Select(Paren[Cast[Id(T), Name]])]", TreeDump.Shape(Query("FROM x IN l WHERE Foo((T) where) SELECT ((T) select)")));
            // AWAIT in a clause: the operator before a name, a name before a clause keyword (probes d05, d06)
            Assert.Equal("Query[From(x IN Name), Select(Await[Name])]", TreeDump.Shape(Query("FROM x IN l SELECT AWAIT x")));
            Assert.Equal("Query[From(x IN Name), Where(Name), Select(Name)]", TreeDump.Shape(Query("FROM x IN l WHERE AWAIT SELECT x")));
            // outside a query WHERE and SELECT after a parenthesized name are the operand of a cast, as before
            Assert.Equal("Assignment[Name, Cast[Id(a), Invocation[Name, Args(1)]]]", Shape("x := (a) SELECT(1)"));
            Assert.Equal("Assignment[Name, Cast[Id(a), Name]]", Shape("x := (a) WHERE"));
        }

        /// <summary>
        /// C1 splits on valid code found by review (ANTLR ok, the new parser had an error; probes
        /// k01..k20, n01..n05, q05, q07, q10, q11). (a) A soft-keyword operand of a cast (record, value, await) directly before a query
        /// clause keyword, ON, EQUALS or BY is complete: the cast takes it. (b) Inside tuples, object and collection initializers and
        /// anonymous types no clause ends, so a clause keyword is the operand of a cast there. (d) A clause keyword behind a cast is the
        /// operand when the expression ends right behind it (SELECT (INT) group at the end of the query), as no clause can start there.
        /// </summary>
        [Fact]
        public void Query_SoftKeywordCastOperands()
        {
            foreach (var (query, shape) in new[]
            {
                ("FROM c IN l WHERE (LOGIC) record SELECT c", "Query[From(c IN Name), Where(Cast[LOGIC, Name]), Select(Name)]"),
                ("FROM c IN l WHERE (LOGIC) value SELECT c", "Query[From(c IN Name), Where(Cast[LOGIC, Name]), Select(Name)]"),
                ("FROM c IN l WHERE (LOGIC) await SELECT c", "Query[From(c IN Name), Where(Cast[LOGIC, Name]), Select(Name)]"),
                ("FROM c IN l ORDERBY (INT) value DESCENDING SELECT c", "Query[From(c IN Name), OrderBy(Cast[INT, Name] DESCENDING), Select(Name)]"),
                ("FROM c IN (OBJECT[]) record SELECT c", "Query[From(c IN Cast[ArrayType(OBJECT)[], Name]), Select(Name)]"),
                ("FROM c IN l JOIN e IN l ON (INT) record EQUALS d SELECT c", "Query[From(c IN Name), Join(e IN Name ON Cast[INT, Name] EQUALS Name), Select(Name)]"),
                ("FROM c IN l LET y := (INT) record SELECT y", "Query[From(c IN Name), Let(y := Cast[INT, Name]), Select(Name)]"),
                ("FROM c IN l GROUP c BY (INT) record INTO g SELECT g", "Query[From(c IN Name), Group(Name BY Cast[INT, Name]), Into(g: Select(Name))]"),
                ("FROM c IN l GROUP (INT) record BY c", "Query[From(c IN Name), Group(Cast[INT, Name] BY Name)]"),
                ("FROM c IN l WHERE (LOGIC) record ORDERBY c SELECT c", "Query[From(c IN Name), Where(Cast[LOGIC, Name]), OrderBy(Name), Select(Name)]"),
                // (b)
                ("FROM c IN l SELECT CLASS { A := (INT) select }", "Query[From(c IN Name), Select(Anonymous{A := Cast[INT, Name]})]"),
                ("FROM c IN l SELECT TUPLE{ (INT) select, 1 }", "Query[From(c IN Name), Select(Tuple{Cast[INT, Name], Literal})]"),
                // (d)
                ("FROM c IN l SELECT (INT) group", "Query[From(c IN Name), Select(Cast[INT, Name])]"),
                ("FROM c IN l SELECT (INT) select", "Query[From(c IN Name), Select(Cast[INT, Name])]"),
                ("FROM c IN l SELECT (c) into", "Query[From(c IN Name), Select(Cast[Id(c), Name])]"),
                ("FROM c IN l GROUP c BY (INT) into", "Query[From(c IN Name), Group(Name BY Cast[INT, Name])]"),
            })
            {
                Assert.Equal(shape, TreeDump.Shape(Query(query)));
                var src = "FUNCTION F(l AS OBJECT, record AS OBJECT, value AS OBJECT, await AS OBJECT, d AS INT) AS VOID\n    LOCAL q := " + query + "\n    RETURN\n";
                var oracle = XSharp.Syntax.Ide.XsOracle.Check(src, "", "Core");
                Assert.True(oracle.Antlr == XSharp.Syntax.Ide.OracleVerdict.Ok && oracle.Agree, query + ": " + oracle.Antlr + "/" + oracle.New);
            }
            // (b) object and collection initializers, the query as an argument
            foreach (var query in new[] { "FROM c IN l SELECT Foo{}{ A := (INT) select }", "FROM c IN l SELECT Foo{}{ (INT) select }" })
            {
                Assert.Contains("Cast[INT, Name]", TreeDump.Shape(Query(query)));
            }
            Assert.Equal("Invocation[Name, Args(1)]", Shape("Foo(FROM c IN l SELECT (INT) group)"));
            // ASCENDING / DESCENDING end an ordering with nothing behind them: the operand only of a cast to a type keyword, which is no value itself
            Assert.Equal("Query[From(c IN Name), OrderBy(Paren[Name] DESCENDING), Select(Name)]", TreeDump.Shape(Query("FROM c IN l ORDERBY (d) descending SELECT c")));
            Assert.Equal("Query[From(c IN Name), OrderBy(Cast[INT, Name]), Select(Name)]", TreeDump.Shape(Query("FROM c IN l ORDERBY (INT) descending SELECT c")));
            Assert.Equal("Query[From(c IN Name), OrderBy(Cast[INT, Name] DESCENDING), Select(Name)]", TreeDump.Shape(Query("FROM c IN l ORDERBY (INT) descending DESCENDING SELECT c")));
        }

        /// <summary>A query starts only at FROM followed by an identifier and IN (or AS type IN); otherwise FROM is a name (probes q12, q13, q24).</summary>
        [Fact]
        public void From_StaysName()
        {
            Assert.Equal("Assignment[Name, Literal]", Shape("from := 1"));
            Assert.Equal("Invocation[Name, Args(1)]", Shape("Foo(from)"));
            Assert.Equal("Invocation[MemberAccess(:)[Name, Name], Args(0)]", Shape("from:Foo()"));
            Assert.Equal("Assignment[Name, Binary(+)[Name, Literal]]", Shape("x := from + 1"));
            Assert.Equal("Assignment[Name, Name]", Shape("x := from"));
            Assert.Equal("Assignment[Name, ElementAccess[Name, Args(1)]]", Shape("x := from[1]"));
            Assert.Empty(ParseAll("FUNCTION F() AS USUAL\r\nVAR x := from := 1\r\n")[0].Root.DescendantNodes().OfType<QueryExpressionSyntax>());
            // the query itself in error forms: missing SELECT, missing range variable (ANTLR reports them too: probes q23, c22, c04)
            AssertError("VAR q := FROM x IN l WHERE x > 1");
            AssertError("VAR q := FROM x IN l WHERE x SELECT x INTO");
            AssertError("VAR q := FROM x IN l WHERE x IN y SELECT x");
            var missing = Parse("FUNCTION F() AS USUAL\r\nVAR q := FROM x IN l WHERE x > 1\r\n", XSharpParseOptions.Default, XsParseMode.Ide);
            var query = missing.Root.DescendantNodes().OfType<QueryExpressionSyntax>().Single();
            var select = Assert.IsType<SelectClauseSyntax>(query.Body.SelectOrGroup);
            Assert.True(select.SelectKeyword.IsMissing);
        }

        /// <summary>XSharp.g4 #awaitExpression: AWAIT expr at its precedence level (probes p1 a01..a21, p2 b01..b18).</summary>
        [Fact]
        public void Await_Forms()
        {
            // the U row of C856 (AWAIT ... {=> ...})
            var c856 = Assert.IsType<AwaitExpressionSyntax>(ExpressionOf(Statement("var result := AWAIT System.Threading.Tasks.Task.Run({=> SELF:CallCreateActionFile(loActionFileObject)})")));
            Assert.Equal("Await[Invocation[MemberAccess(.)[MemberAccess(.)[MemberAccess(.)[MemberAccess(.)[Name, Name], Name], Name], Name], Args(1)]]", TreeDump.Shape(c856));
            var await = Assert.IsType<AwaitExpressionSyntax>(ExpressionOf(Statement("VAR r := AWAIT Task.Run({=> f()})")));
            Assert.Equal(XsSyntaxKind.AwaitExpression, await.Kind());
            Assert.Equal(XsSyntaxKind.AWAIT, await.AwaitKeyword.Kind());
            Assert.Equal("Invocation[MemberAccess(.)[Name, Name], Args(1)]", TreeDump.Shape(await.Expression));
            Assert.Equal("Await[Name]", Shape("AWAIT t"));
            Assert.Equal("Await[Paren[Name]]", Shape("AWAIT(t)"));
            Assert.Equal("Assignment[Name, Await[Paren[Name]]]", Shape("x := AWAIT (t)"));
            // the operand binds as #awaitExpression (896): member accesses, calls and postfix ++ belong to it, binary operators and IS do not
            Assert.Equal("Assignment[Name, Binary(+)[Await[Name], Literal]]", Shape("x := AWAIT t + 1"));
            Assert.Equal("Assignment[Name, Binary(^)[Await[Name], Literal]]", Shape("x := AWAIT t ^ 2"));
            Assert.Equal("Assignment[Name, Await[Invocation[MemberAccess(:)[Name, Name], Args(0)]]]", Shape("x := AWAIT t:Foo()"));
            Assert.Equal("Assignment[Name, Await[Postfix(++)[Name]]]", Shape("x := AWAIT t++"));
            Assert.Equal("Assignment[Name, Is[Await[Name], INT]]", Shape("x := AWAIT t IS INT"));
            Assert.Equal("Assignment[Name, Unary(-)[Await[Name]]]", Shape("x := -AWAIT t"));
            Assert.Equal("Assignment[Name, Await[Await[Name]]]", Shape("x := AWAIT AWAIT t"));
            Assert.Equal("Assignment[Name, Cast[INT, Await[Name]]]", Shape("x := (INT) AWAIT t"));
            Assert.Equal("Assignment[Name, Await[Unary(@)[Name]]]", Shape("x := AWAIT @t"));
            Assert.Equal("Assignment[Name, Await[Lambda[Params(0), Literal]]]", Shape("x := AWAIT {=> 1}"));
            Assert.Equal("Assignment[Name, Await[Invocation[MemberAccess(:)[Name, Name], Args(0)]]]", Shape("x := AWAIT SELF:Foo()"));
            Assert.Equal("Assignment[Name, Await[Invocation[Name, Args(1)]]]", Shape("x := AWAIT SELECT(1)"));
            Assert.Equal("Assignment[Name, Binary(+)[Await[Name], Literal]]", Shape("x := AWAIT nInt + 1"));
            Assert.Equal("Assignment[Name, Await[Name]]", Shape("x := AWAIT from"));
            Assert.Equal("Assignment[Name, Lambda[Params(0), Await[Name]]]", Shape("x := { => AWAIT t }"));
            Assert.Equal("?[Await[Name], Literal]", TreeDump.Shape(Statement("? AWAIT t, 1")));
        }

        /// <summary>
        /// AWAIT is the operator, as in ANTLR, in front of a token that continues an expression but also starts an operand: a prefix
        /// operator and the ':' or '.' of an implicit member (WITH, SELF).
        /// </summary>
        [Theory]
        [InlineData("await:Foo()", "Await[Invocation[ImplicitMember(:)[Name], Args(0)]]")]
        [InlineData("AWAIT :Foo()", "Await[Invocation[ImplicitMember(:)[Name], Args(0)]]")]
        [InlineData("AWAIT .Foo()", "Await[Invocation[ImplicitMember(.)[Name], Args(0)]]")]
        [InlineData("x := await - 1", "Assignment[Name, Await[Unary(-)[Literal]]]")]
        [InlineData("x := await ++n", "Assignment[Name, Await[Unary(++)[Name]]]")]
        public void Await_PrefixOrImplicitMemberOperand(string line, string shape) => Assert.Equal(shape, Shape(line));

        /// <summary>
        /// AWAIT is a name when the token behind it continues an expression and cannot start an operand: an assignment, a binary or
        /// postfix operator, '[', '->' or the end of the expression, and in front of a '.' without white space (the lexer makes it a name).
        /// </summary>
        [Fact]
        public void Await_StaysName()
        {
            Assert.Equal("Assignment[Name, Literal]", Shape("await := 1"));
            Assert.Equal("Assignment[Name, Literal]", Shape("await += 1"));
            Assert.Equal("Name", Shape("AWAIT"));
            Assert.Equal("Assignment[Name, Name]", Shape("x := await"));
            Assert.Equal("Invocation[Name, Args(1)]", Shape("Foo(await)"));
            Assert.Equal("Assignment[Name, ElementAccess[Name, Args(1)]]", Shape("x := await[1]"));
            Assert.Equal("Assignment[Name, MemberAccess(.)[Name, Name]]", Shape("x := await.Foo"));
            Assert.Equal("Postfix(++)[Name]", Shape("await++"));
            Assert.Equal("Assignment[Name, Binary(*)[Name, Literal]]", Shape("x := await * 2"));
            Assert.Equal("Assignment[Name, Binary(==)[Name, Literal]]", Shape("x := await == 1"));
            Assert.Equal("Assignment[Name, Binary(&)[Name, Literal]]", Shape("x := await & 1"));
            Assert.Equal("Assignment[Name, Is[Name, INT]]", Shape("x := await IS INT"));
            Assert.Equal("Assignment[Name, Binary(->)[Name, Name]]", Shape("x := await->x"));
        }
    }
}
