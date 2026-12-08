//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using System;
using System.Collections.Generic;
using System.Linq;
using System.Threading;
using LanguageService.SyntaxTree;
using XSharp.LanguageService.FindReferences;
using XSharpModel;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    public class FindReferencesEngineTests
    {
        [Fact]
        public void FailingFileDoesNotEndTheSearch()
        {
            var stats = new FindReferencesStats();
            var searched = new List<string>();
            FindReferencesEngine.SearchEach(new[] { "a.prg", "missing.prg", "c.prg" }, path =>
            {
                if (path == "missing.prg")
                    throw new System.IO.FileNotFoundException(path);
                searched.Add(path);
            }, stats, CancellationToken.None);
            Assert.Equal(new[] { "a.prg", "c.prg" }, searched);
            Assert.Equal(1, stats.Failed);
        }

        [Fact]
        public void FailedItemsAreReported()
        {
            var stats = new FindReferencesStats();
            var failed = new List<string>();
            FindReferencesEngine.SearchEach(new[] { "a", "missing", "c" }, item =>
            {
                if (item == "missing")
                    throw new System.IO.IOException(item);
            }, stats, CancellationToken.None, failed.Add);
            Assert.Equal(new[] { "missing" }, failed);
            Assert.Equal(1, stats.Failed);
        }

        // A; B refs A; C refs B; D refs nothing
        private static readonly string[] Projects = { "A", "B", "C", "D" };
        private static IEnumerable<string> RefsOf(string project)
        {
            switch (project)
            {
                case "B": return new[] { "A" };
                case "C": return new[] { "B" };
                default: return Array.Empty<string>();
            }
        }

        [Fact]
        public void ScopeFollowsDirectReferences()
        {
            Assert.Equal(new[] { "A", "B" }, FindReferencesEngine.ProjectsInScope("A", Projects, RefsOf, false));
        }

        [Fact]
        public void ScopeFollowsTransitiveReferences()
        {
            Assert.Equal(new[] { "A", "B", "C" }, FindReferencesEngine.ProjectsInScope("A", Projects, RefsOf, true));
        }

        // The code models of a cross targeting project: A and B target net472 and net10, C targets one framework.
        // B:net10 references A:net10, C references whichever model of B it found (here B:net10).
        private static readonly string[] TargetModels = { "A:net472", "A:net10", "B:net472", "B:net10", "C", "D" };
        private static IEnumerable<string> TargetRefsOf(string project)
        {
            switch (project)
            {
                case "B:net472": return new[] { "A:net472" };
                case "B:net10": return new[] { "A:net10" };
                case "C": return new[] { "B:net10" };
                default: return Array.Empty<string>();
            }
        }
        private static object ProjectFileOf(string model) => model.Split(':')[0];

        [Fact]
        public void ScopeTreatsTheModelsOfOneProjectAsOne()
        {
            Assert.Equal(new[] { "A:net472", "A:net10", "B:net472", "B:net10" },
                FindReferencesEngine.ProjectsInScope("A:net472", TargetModels, TargetRefsOf, false, ProjectFileOf));
            Assert.Equal(new[] { "B:net472", "B:net10", "C" },
                FindReferencesEngine.ProjectsInScope("B:net472", TargetModels, TargetRefsOf, false, ProjectFileOf));
        }

        [Fact]
        public void TransitiveScopeTreatsTheModelsOfOneProjectAsOne()
        {
            Assert.Equal(new[] { "A:net472", "A:net10", "B:net472", "B:net10", "C" },
                FindReferencesEngine.ProjectsInScope("A:net472", TargetModels, TargetRefsOf, true, ProjectFileOf));
        }

        [Fact]
        public void SymbolLiteralsAreCollectedForTypesAndFunctionsWhenRenaming()
        {
            var foo = new XSourceTypeSymbol("Foo", Kind.Class, Modifiers.Public, new TextRange(1, 1, 10, 1), new TextInterval(0, 100), null, null);
            var close = new XSourceMemberSymbol("Close", Kind.Method, Modifiers.Public, new TextRange(2, 1, 3, 1), new TextInterval(50, 60), "", null);
            foo.AddMember(close);
            var start = new XSourceMemberSymbol("Start", Kind.Function, Modifiers.Public, new TextRange(2, 1, 3, 1), new TextInterval(50, 60), "", null);
            var rename = ReferenceSearchOptions.ForRename(false, false);
            Assert.True(FindReferencesEngine.CollectsSymbolLiterals(foo, rename));      // CreateInstance(#Foo)
            Assert.True(FindReferencesEngine.CollectsSymbolLiterals(start, rename));
            Assert.True(FindReferencesEngine.CollectsSymbolLiterals(close, rename));
            Assert.False(FindReferencesEngine.CollectsSymbolLiterals(foo, ReferenceSearchOptions.ForFindReferences(true)));
            Assert.True(FindReferencesEngine.CollectsSymbolLiterals(close, ReferenceSearchOptions.ForFindReferences(true)));
            Assert.False(FindReferencesEngine.CollectsSymbolLiterals(close, ReferenceSearchOptions.ForFindReferences(false)));
        }

        [Fact]
        public void OptionsForRenameIncludeEverythingUncertain()
        {
            var o = ReferenceSearchOptions.ForRename(comments: true, strings: false);
            Assert.True(o.IncludeUncertain);
            Assert.True(o.TransitiveProjects);
            Assert.Equal(TextTokenKinds.Comments, o.IncludeText);
            var far = ReferenceSearchOptions.ForFindReferences(true);
            Assert.False(far.IncludeUncertain);
            Assert.True(far.IncludeLateBound);
            Assert.False(far.TransitiveProjects);
            Assert.Equal(TextTokenKinds.None, far.IncludeText);
        }

        [Fact]
        public void CancellationStillEndsTheSearch()
        {
            var stats = new FindReferencesStats();
            using (var cts = new CancellationTokenSource())
            {
                Assert.Throws<OperationCanceledException>(() =>
                    FindReferencesEngine.SearchEach(new[] { "a.prg", "b.prg" }, path =>
                    {
                        cts.Cancel();
                        cts.Token.ThrowIfCancellationRequested();
                    }, stats, cts.Token));
            }
            Assert.Equal(0, stats.Failed);
        }

        private static XSourceMemberSymbol Member(string text, string declaration)
        {
            int start = text.IndexOf(declaration);
            int stop = text.IndexOf('\n', start);
            int line = text.Substring(0, start).Count(c => c == '\n');
            return new XSourceMemberSymbol("Run", Kind.Method, Modifiers.Public, new TextRange(line, 0, line + 1, 0),
                new TextInterval(start, stop + 20 > text.Length ? text.Length - 1 : stop + 20), "VOID", null);
        }

        [Fact]
        public void DeclaredEntityIsTheEntityWhoseNameTheTokenIs()
        {
            var text = "CLASS Over\nMETHOD Run(n AS INT) AS VOID\n    SELF:Run(\"a\")\nMETHOD Run(s AS STRING) AS VOID\n    RETURN\n";
            var number = Member(text, "METHOD Run(n");
            var name = Member(text, "METHOD Run(s");
            var entities = new List<XSourceEntity> { number, name };
            var tokens = TestLexer.Lex(text);
            var declarationOfString = tokens.First(t => t.StartIndex == text.IndexOf("Run(s"));
            var call = tokens.First(t => t.StartIndex == text.IndexOf("Run(\"a\")"));
            Assert.Same(name, FindReferencesEngine.DeclaredEntity(entities, declarationOfString));
            Assert.Null(FindReferencesEngine.DeclaredEntity(entities, call));
        }

        private static XSourceMemberSymbol Constructor(string text, string declaration)
        {
            var member = Member(text, declaration);
            return new XSourceMemberSymbol(".ctor", Kind.Constructor, Modifiers.Public, member.Range, member.Interval, "", null);
        }

        [Fact]
        public void DeclaredEntityOfTheConstructorKeyword()
        {
            var text = "CLASS Foo\nCONSTRUCTOR(n AS INT)\n    x := Foo{}\nCLASS Bar\nCONSTRUCTOR()\n    RETURN\n";
            var foo = Constructor(text, "CONSTRUCTOR(n");
            var bar = Constructor(text, "CONSTRUCTOR()");
            var entities = new List<XSourceEntity> { foo, bar };
            var tokens = TestLexer.Lex(text);
            Assert.Same(foo, FindReferencesEngine.DeclaredEntity(entities, tokens.First(t => t.StartIndex == text.IndexOf("CONSTRUCTOR(n"))));
            Assert.Same(bar, FindReferencesEngine.DeclaredEntity(entities, tokens.First(t => t.StartIndex == text.IndexOf("CONSTRUCTOR()"))));
            Assert.Null(FindReferencesEngine.DeclaredEntity(entities, tokens.First(t => t.StartIndex == text.IndexOf("Foo{"))));
        }

        [Fact]
        public void CreationResolvesToTheConstructors()
        {
            var text = "x := Shape{1}\ny := Shape\nz := Plain{}\n";
            var tokens = TestLexer.Lex(text);
            var shape = new XSourceTypeSymbol("Shape", Kind.Class, Modifiers.Public, new TextRange(1, 1, 10, 1), new TextInterval(0, 100), null, null);
            var ctor = new XSourceMemberSymbol(".ctor", Kind.Constructor, Modifiers.Public, new TextRange(2, 1, 3, 1), new TextInterval(50, 60), "", null);
            shape.AddMember(ctor);
            var plain = new XSourceTypeSymbol("Plain", Kind.Class, Modifiers.Public, new TextRange(1, 1, 10, 1), new TextInterval(200, 300), null, null);
            var creation = tokens.First(t => t.StartIndex == text.IndexOf("Shape{"));
            var typeOnly = tokens.First(t => t.StartIndex == text.IndexOf("Shape\n"));
            var plainCreation = tokens.First(t => t.StartIndex == text.IndexOf("Plain{"));
            Assert.Equal(new IXSymbol[] { ctor }, SymbolResolver.ForCreation(new IXSymbol[] { shape }, tokens, creation));
            Assert.Equal(new IXSymbol[] { shape }, SymbolResolver.ForCreation(new IXSymbol[] { shape }, tokens, typeOnly));
            // no declared constructor: the class itself
            Assert.Equal(new IXSymbol[] { plain }, SymbolResolver.ForCreation(new IXSymbol[] { plain }, tokens, plainCreation));
        }

        [Fact]
        public void GenericCreationResolvesToTheConstructors()
        {
            var text = "x := Shape<INT>{1}\ny := Shape<INT>.Default\n";
            var tokens = TestLexer.Lex(text);
            var shape = new XSourceTypeSymbol("Shape", Kind.Class, Modifiers.Public, new TextRange(1, 1, 10, 1), new TextInterval(0, 100), null, null);
            var ctor = new XSourceMemberSymbol(".ctor", Kind.Constructor, Modifiers.Public, new TextRange(2, 1, 3, 1), new TextInterval(50, 60), "", null);
            shape.AddMember(ctor);
            var creation = tokens.First(t => t.StartIndex == text.IndexOf("Shape<INT>{"));
            var typeOnly = tokens.First(t => t.StartIndex == text.IndexOf("Shape<INT>."));
            Assert.Equal(new IXSymbol[] { ctor }, SymbolResolver.ForCreation(new IXSymbol[] { shape }, tokens, creation));
            Assert.Equal(new IXSymbol[] { shape }, SymbolResolver.ForCreation(new IXSymbol[] { shape }, tokens, typeOnly));
        }

        [Fact]
        public void GroupOfAMemberIsItsDeclaration()
        {
            var foo = new XSourceTypeSymbol("Foo", Kind.Class, Modifiers.Public, new TextRange(1, 1, 10, 1), new TextInterval(0, 100), null, null);
            foo.Namespace = "Test";
            var bar = new XSourceTypeSymbol("Bar", Kind.Class, Modifiers.Public, new TextRange(1, 1, 10, 1), new TextInterval(200, 300), null, null);
            bar.Namespace = "Test";
            var fooClose = new XSourceMemberSymbol("Close", Kind.Method, Modifiers.Public, new TextRange(2, 1, 3, 1), new TextInterval(50, 60), "", null);
            foo.AddMember(fooClose);
            var barClose = new XSourceMemberSymbol("Close", Kind.Method, Modifiers.Public, new TextRange(2, 1, 3, 1), new TextInterval(250, 260), "", null);
            bar.AddMember(barClose);
            Assert.Contains("Test.Foo.Close", FindReferencesEngine.GroupOf(fooClose));
            Assert.NotEqual(FindReferencesEngine.GroupOf(fooClose), FindReferencesEngine.GroupOf(barClose));
            // ACCESS, ASSIGN and PROPERTY with one name are one property: one group
            var access = new XSourceMemberSymbol("Name", Kind.Access, Modifiers.Public, new TextRange(4, 1, 5, 1), new TextInterval(70, 80), "", null);
            foo.AddMember(access);
            var assign = new XSourceMemberSymbol("Name", Kind.Assign, Modifiers.Public, new TextRange(6, 1, 7, 1), new TextInterval(85, 95), "", null);
            foo.AddMember(assign);
            Assert.Equal(FindReferencesEngine.GroupOf(access), FindReferencesEngine.GroupOf(assign));
        }

        [Fact]
        public void OnlySourceSymbolsCanBeSearched()
        {
            var file = new XFile(@"C:\Test\A.prg", null);
            var type = new XSourceTypeSymbol("Foo", Kind.Class, Modifiers.Public, new TextRange(1, 1, 10, 1), new TextInterval(0, 100), file, null);
            var close = new XSourceMemberSymbol("Close", Kind.Method, Modifiers.Public, new TextRange(2, 1, 3, 1), new TextInterval(50, 60), "", null);
            type.AddMember(close);
            var orphan = new XSourceMemberSymbol("Close", Kind.Method, Modifiers.Public, new TextRange(2, 1, 3, 1), new TextInterval(50, 60), "", null);
            Assert.True(FindReferencesEngine.IsInSource(type));
            Assert.True(FindReferencesEngine.IsInSource(close));
            Assert.False(FindReferencesEngine.IsInSource(orphan));
            Assert.False(FindReferencesEngine.IsInSource(new XKeywordSymbol("IF")));
        }

        [Fact]
        public void SearchNameOfAConstructorIsItsClass()
        {
            var type = new XSourceTypeSymbol("Foo", Kind.Class, Modifiers.Public, new TextRange(1, 1, 10, 1), new TextInterval(0, 100), null, null);
            var ctor = new XSourceMemberSymbol(".ctor", Kind.Constructor, Modifiers.Public, new TextRange(2, 1, 3, 1), new TextInterval(50, 60), "", null);
            type.AddMember(ctor);
            var run = new XSourceMemberSymbol("Run", Kind.Method, Modifiers.Public, new TextRange(4, 1, 5, 1), new TextInterval(70, 80), "", null);
            type.AddMember(run);
            Assert.Equal("Foo", FindReferencesEngine.SearchName(ctor));
            Assert.Equal("Run", FindReferencesEngine.SearchName(run));
            Assert.Equal("Foo", FindReferencesEngine.SearchName(type));
        }

        [Fact]
        public void SearchNameOfAGenericTypeHasNoArity()
        {
            // CLASS Box<T> is stored as Box`1; the source says Box
            var type = new XSourceTypeSymbol("Box`1", Kind.Class, Modifiers.Public, new TextRange(1, 1, 10, 1), new TextInterval(0, 100), null, null);
            var ctor = new XSourceMemberSymbol(".ctor", Kind.Constructor, Modifiers.Public, new TextRange(2, 1, 3, 1), new TextInterval(50, 60), "", null);
            type.AddMember(ctor);
            Assert.Equal("Box", FindReferencesEngine.SearchName(type));
            Assert.Equal("Box", FindReferencesEngine.SearchName(ctor));
        }

        [Fact]
        public void DeclaredEntityOfAGenericType()
        {
            var text = "CLASS Box<T>\n    x := Box<INT>{}\n";
            var type = new XSourceTypeSymbol("Box`1", Kind.Class, Modifiers.Public, new TextRange(0, 0, 1, 0), new TextInterval(0, text.Length - 1), null, null);
            var tokens = TestLexer.Lex(text);
            var declaration = tokens.First(t => t.StartIndex == text.IndexOf("Box<T>"));
            var creation = tokens.First(t => t.StartIndex == text.IndexOf("Box<INT>"));
            Assert.Same(type, FindReferencesEngine.DeclaredEntity(new List<XSourceEntity> { type }, declaration));
            Assert.Null(FindReferencesEngine.DeclaredEntity(new List<XSourceEntity> { type }, creation));
        }

        [Fact]
        public void MembersCanBeReachedLateBound()
        {
            var type = new XSourceTypeSymbol("Foo", Kind.Class, Modifiers.Public, new TextRange(1, 1, 10, 1), new TextInterval(0, 100), null, null);
            XSourceMemberSymbol Add(string name, Kind kind)
            {
                var member = new XSourceMemberSymbol(name, kind, Modifiers.Public, new TextRange(2, 1, 3, 1), new TextInterval(50, 60), "", null);
                type.AddMember(member);
                return member;
            }
            Assert.True(FindReferencesEngine.CanBeLateBound(Add("Close", Kind.Method)));
            Assert.True(FindReferencesEngine.CanBeLateBound(Add("Name", Kind.Access)));
            Assert.True(FindReferencesEngine.CanBeLateBound(Add("Name", Kind.Assign)));
            Assert.True(FindReferencesEngine.CanBeLateBound(Add("Size", Kind.Property)));
            Assert.True(FindReferencesEngine.CanBeLateBound(Add("nCount", Kind.Field)));
            Assert.False(FindReferencesEngine.CanBeLateBound(Add(".ctor", Kind.Constructor)));
            Assert.False(FindReferencesEngine.CanBeLateBound(Add("gnCount", Kind.VOGlobal)));
            Assert.False(FindReferencesEngine.CanBeLateBound(Add("MAX_SIZE", Kind.VODefine)));
            Assert.False(FindReferencesEngine.CanBeLateBound(type));
            Assert.False(FindReferencesEngine.CanBeLateBound(new XSourceMemberSymbol("Start", Kind.Function, Modifiers.Public,
                new TextRange(2, 1, 3, 1), new TextInterval(50, 60), "", null)));
        }

        [Fact]
        public void LateBoundHitsHaveTheirOwnGroup()
        {
            var type = new XSourceTypeSymbol("Foo", Kind.Class, Modifiers.Public, new TextRange(1, 1, 10, 1), new TextInterval(0, 100), null, null);
            var close = new XSourceMemberSymbol("Close", Kind.Method, Modifiers.Public, new TextRange(2, 1, 3, 1), new TextInterval(50, 60), "", null);
            type.AddMember(close);
            var group = FindReferencesEngine.LateBoundGroup(close);
            Assert.Contains("Close", group);
            Assert.NotEqual(FindReferencesEngine.GroupOf(close), group);
        }

        /// <summary>
        /// The candidates of Find All References are the same over the bridge's whole-file token list
        /// (TreeTokenSource.WholeFile, what ReferenceDocumentSource.Lex returns on the new path) and over the old whole-file lex:
        /// identifiers, constructor calls, names in the expressions of interpolated strings (each expression lexed with the same
        /// lexer) and symbol literals, for a method, a property, a class, a local, a name in an interpolated string and a
        /// late-bound name.
        /// </summary>
        [Fact]
        public void Candidates_BridgeEqualsOld()
        {
            var values = new[] { "dialect:VO" };
            var text = string.Join("\r\n",
                "CLASS Foo",
                "    PROPERTY Baz AS INT AUTO",
                "    METHOD Bar(n AS INT) AS STRING",
                "        LOCAL loc AS INT",
                "        LOCAL o AS USUAL",
                "        loc := SELF:Baz + n   // Bar in a comment",
                "        o := Foo{}",
                "        o:Late(loc)",
                "        Send(o, #Late)",
                "        RETURN i\"{loc} and {SELF:Bar(loc)} {Baz} {Interp}\"",
                "END CLASS",
                "");
            IList<IToken> OldLex(string s) => SeamFixtures.LexWhole(s, values);
            IList<IToken> BridgeLex(string s) => Colorizer.TreeTokenSource.WholeFile(s, SeamFixtures.DocumentPath, "VO", values);
            var old = OldLex(text);
            var bridge = BridgeLex(text);
            string Spans(IEnumerable<IToken> tokens) => string.Join(" ", tokens.Select(t => t.StartIndex + ".." + t.StopIndex));

            foreach (var (name, identifiers, interpolated, symbols) in new[]
            {
                ("Bar", 1, 1, 0),       // method: the declaration, and the call in the string (the comment is no candidate)
                ("Baz", 2, 1, 0),       // property
                ("Foo", 2, 0, 0),       // class: the declaration and Foo{}
                ("loc", 3, 2, 0),       // local
                ("Interp", 0, 1, 0),    // a name only in an interpolated string
                ("Late", 1, 0, 1),      // late bound: the send and the symbol literal
            })
            {
                var oldIds = ReferenceCandidateScanner.FindIdentifierTokens(old, name);
                Assert.Equal(Spans(oldIds), Spans(ReferenceCandidateScanner.FindIdentifierTokens(bridge, name)));
                Assert.Equal(identifiers, oldIds.Count);

                var oldInterpolated = ReferenceCandidateScanner.FindInterpolatedTokens(old, name, OldLex, false).Select(c => c.Token).ToList();
                var bridgeInterpolated = ReferenceCandidateScanner.FindInterpolatedTokens(bridge, name, BridgeLex, false).Select(c => c.Token).ToList();
                Assert.Equal(Spans(oldInterpolated), Spans(bridgeInterpolated));
                Assert.Equal(interpolated, oldInterpolated.Count);

                var oldSymbols = ReferenceCandidateScanner.FindSymbolTokens(old, name);
                Assert.Equal(Spans(oldSymbols), Spans(ReferenceCandidateScanner.FindSymbolTokens(bridge, name)));
                Assert.Equal(symbols, oldSymbols.Count);
            }

            var oldConstructors = ReferenceCandidateScanner.FindConstructorTokens(old, "Foo");
            Assert.Single(oldConstructors);
            Assert.Equal(Spans(oldConstructors), Spans(ReferenceCandidateScanner.FindConstructorTokens(bridge, "Foo")));
        }
    }
}
