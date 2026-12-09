//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Runs LexerVerifyTests alone: they compare the process-wide <see cref="LexerVerify.Differences"/> counter before and after,
    /// which a verify-mode lex of another test running in parallel would change.
    /// </summary>
    [CollectionDefinition(nameof(LexerVerifyCounterCollection), DisableParallelization = true)]
    public class LexerVerifyCounterCollection
    {
    }

    /// <summary>
    /// <c>XSharpLexer</c> in verify mode ("native-verify") lexes with both engines, serves the
    /// old engine's tokens, flags and errors, and reports the first difference of a lexer as one line
    /// <c>"{file}: lexer: native differs: {detail}"</c> on the options' console output, counted in <see cref="LexerVerify.Differences"/>.
    /// The native side is lexed when the old engine returns its first EOF token. Tests that change the native tokens
    /// (<see cref="LexerVerify.MutateNativeForTests"/>) change only those of a file name of their own: other tests may lex in verify
    /// mode at the same time.
    /// </summary>
    [Collection(nameof(LexerVerifyCounterCollection))]
    public class LexerVerifyTests
    {
        private static XSharpParseOptions Options(string dialect) => LexParity.OptionsFor(dialect, null, noStdDef: false);

        private static XSharpParseOptions Verify(string dialect, TextWriter output)
            => Options(dialect).WithOutput(output).WithLexerMode("native-verify");

        private static IList<IToken> Tokens(XSharpLexer lexer) => lexer.GetTokenStream().GetTokens();

        private static string[] Lines(StringWriter output)
            => output.ToString().Split(new[] { "\r\n", "\n" }, StringSplitOptions.RemoveEmptyEntries);

        /// <summary>The tokens of the old engine for <paramref name="text"/>.</summary>
        private static IList<IToken> OldTokens(string text, string fileName, XSharpParseOptions options)
        {
            var old = XSharpLexer.Create(text, fileName, options);
            old.ForceOldEngine = true;
            return Tokens(old);
        }

        [Fact]
        public void Verify_NoDifference_OnFixtures()
        {
            var fixtures = Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal).ToList();
            Assert.NotEmpty(fixtures);
            var output = new StringWriter();
            var before = LexerVerify.Differences;
            foreach (var path in fixtures)
            {
                var text = File.ReadAllText(path);
                var options = Verify(IdeGoldenTests.DialectOf(path), output);
                var lexer = XSharpLexer.Create(text, path, options);
                var tokens = Tokens(lexer);
                Assert.Equal(CompilerLexerMode.NativeVerify, lexer.Engine);
                var difference = TokenParity.Compare(OldTokens(text, path, options), tokens);
                Assert.True(difference == null, path + ": " + difference);
            }
            Assert.Equal(string.Empty, output.ToString());
            Assert.Equal(before, LexerVerify.Differences);
        }

        [Fact]
        public void Verify_ReportsAndUsesOld()
        {
            const string text = "x := 1\r\ny := 2\r\n";
            var fileName = "verify-mutate-" + Guid.NewGuid().ToString("N") + ".prg";
            var output = new StringWriter();
            var options = Verify("VO", output);
            var before = LexerVerify.Differences;
            LexerVerify.MutateNativeForTests = tokens =>
            {
                if (tokens.Count == 0 || tokens[0].TokenSource?.SourceName != fileName)
                {
                    return tokens;
                }
                var copy = tokens.ToList();
                var changed = new XSharpToken(copy[2]);
                changed.Type = XSharpLexer.ID;
                copy[2] = changed;
                return copy;
            };
            IList<IToken> served;
            XSharpLexer lexer;
            try
            {
                lexer = XSharpLexer.Create(text, fileName, options);
                served = Tokens(lexer);
                // after the EOF token: no second comparison, no second line
                lexer.NextToken();
                lexer.NextToken();
            }
            finally
            {
                LexerVerify.MutateNativeForTests = null;
            }
            Assert.Equal(CompilerLexerMode.NativeVerify, lexer.Engine);
            var lines = Lines(output);
            Assert.Single(lines);
            Assert.StartsWith(fileName + ": lexer: native differs: token 2: old ", lines[0]);
            Assert.Equal(before + 1, LexerVerify.Differences);
            Assert.NotEqual(XSharpLexer.ID, served[2].Type);
            var difference = TokenParity.Compare(OldTokens(text, fileName, options), served);
            Assert.True(difference == null, difference);
            Assert.Equal(3, lexer.Line);        // the old engine ran: it has a position after the last line break (in native mode Line throws)
        }

        /// <summary>A console output that fails on every write.</summary>
        private sealed class ThrowingWriter : TextWriter
        {
            public override System.Text.Encoding Encoding => System.Text.Encoding.Unicode;

            public override void Write(char value) => throw new IOException("write failed");

            public override void WriteLine(string? value) => throw new IOException("write failed");
        }

        [Fact]
        public void Verify_ThrowingWriter_NeverThrows()
        {
            // the native engine has no debugger identifiers: a difference line is written, and the writer throws
            const string text = "$x := 1\r\n";
            var fileName = "verify-writer-" + Guid.NewGuid().ToString("N") + ".prg";
            var lexer = XSharpLexer.Create(text, fileName, Verify("VO", new ThrowingWriter()));
            lexer.AllowDebuggerIdentifiers = true;
            var served = Tokens(lexer);
            var old = XSharpLexer.Create(text, fileName, Options("VO"));
            old.ForceOldEngine = true;
            old.AllowDebuggerIdentifiers = true;
            var difference = TokenParity.Compare(Tokens(old), served);
            Assert.True(difference == null, difference);
        }

        [Fact]
        public void Verify_ResetBeforeEof_ComparesTheNewRun()
        {
            const string text = "x := 1\r\ny := 2\r\n";
            var fileName = "verify-reset-" + Guid.NewGuid().ToString("N") + ".prg";
            var output = new StringWriter();
            var before = LexerVerify.Differences;
            var lexer = XSharpLexer.Create(text, fileName, Verify("VO", output));
            lexer.NextToken();
            lexer.NextToken();
            lexer.Reset();
            Tokens(lexer);
            // without the reset clearing the collected tokens the first two would be counted twice: a count difference
            // (the served tokens are not compared with a fresh lex: the old engine's Reset keeps some lexer state, e.g. trivia)
            Assert.Equal(string.Empty, output.ToString());
            Assert.Equal(before, LexerVerify.Differences);
        }

        [Fact]
        public void Verify_NativeException_ReportedAndOldUsed()
        {
            // the native engine has no debugger identifiers: NotSupportedException, reported as a difference
            const string text = "$x := 1\r\n";
            var fileName = "verify-exception-" + Guid.NewGuid().ToString("N") + ".prg";
            var output = new StringWriter();
            var options = Verify("VO", output);
            var before = LexerVerify.Differences;
            var lexer = XSharpLexer.Create(text, fileName, options);
            lexer.AllowDebuggerIdentifiers = true;
            var served = Tokens(lexer);
            var lines = Lines(output);
            Assert.Single(lines);
            Assert.StartsWith(fileName + ": lexer: native differs: NotSupportedException: ", lines[0]);
            Assert.Equal(before + 1, LexerVerify.Differences);
            var old = XSharpLexer.Create(text, fileName, options);
            old.ForceOldEngine = true;
            old.AllowDebuggerIdentifiers = true;
            var difference = TokenParity.Compare(Tokens(old), served);
            Assert.True(difference == null, difference);
        }

        [Fact]
        public void Verify_LexErrorsAndFlags_OldEngines()
        {
            const string text = "#define X 1\r\nx := 1 /* open";
            var output = new StringWriter();
            var lexer = XSharpLexer.Create(text, "verify-errors.prg", Verify("VO", output));
            Tokens(lexer);
            Assert.Single(lexer.LexErrors);         // the old engine's error, not one per engine
            Assert.True(lexer.HasPPDefines);
            Assert.Equal(string.Empty, output.ToString());
        }

        [Fact]
        public void FirstDifference_ReportsLengthMismatch()
        {
            var tokens = OldTokens("x := 1", "verify-count.prg", Options("VO"));
            Assert.Null(LexerVerify.FirstDifference(tokens, tokens.ToList()));
            var shorter = tokens.Take(tokens.Count - 1).ToList();
            Assert.Equal("count: old " + tokens.Count + " native " + shorter.Count, LexerVerify.FirstDifference(tokens, shorter));
        }

        [Fact]
        public void FirstDifference_ReportsField()
        {
            var tokens = OldTokens("x := 1", "verify-field.prg", Options("VO"));
            var changed = tokens.ToList();
            var token = new XSharpToken(changed[1]);
            token.StopIndex += 1;
            changed[1] = token;
            var difference = LexerVerify.FirstDifference(tokens, changed);
            Assert.NotNull(difference);
            Assert.StartsWith("token 1: old ", difference);
            Assert.Contains(" native ", difference);
        }

        /// <summary>In native mode a failed native lex fails every later <c>NextToken</c> too, not the old engine.</summary>
        [Fact]
        public void NativeMode_FailedLex_RethrownOnLaterCalls()
        {
            var lexer = XSharpLexer.Create("$x := 1", "native-fail.prg", Options("VO").WithLexerMode("native"));
            lexer.AllowDebuggerIdentifiers = true;
            var first = Assert.Throws<NotSupportedException>(() => lexer.NextToken());
            var second = Assert.Throws<NotSupportedException>(() => lexer.NextToken());
            Assert.Equal(first.Message, second.Message);
            Assert.Equal(CompilerLexerMode.Native, lexer.Engine);
        }
    }
}
