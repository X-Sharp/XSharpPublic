//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Text;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.Syntax.Ide;

namespace XSharp.Syntax.Bench
{
    /// <summary>
    /// XSharp.Syntax.Bench --pp-dump &lt;list&gt; --out &lt;dir&gt; : the compiler-mode preprocessor output of
    /// every file of a list, so that a change to the shared preprocessor can be shown to leave the compiler unchanged (a SHA-256
    /// comparison of two dump folders). Per list line (<c>dialect TAB path [TAB option values]</c>, the format of
    /// XSharp.Syntax.Diff --write-lists; a relative path is relative to the repository root) the file is copied to
    /// <c>&lt;dir&gt;\&lt;index:D5&gt;.prg</c> and preprocessed there with the old constructor: the options are built from the values as
    /// the differential runner builds them (<see cref="XsIdeAdapter.ParseOptionsFor(string, IReadOnlyList{string})"/>), plus the
    /// original folder as an include path and the preprocessor output on, as /ppo sets it, so the preprocessor itself writes
    /// <c>&lt;index:D5&gt;.ppo</c> beside the copy. The bench also writes <c>&lt;index:D5&gt;.pp</c> (one line per output token: type,
    /// channel, line, column and text with CR and LF escaped) and <c>&lt;index:D5&gt;.err</c> (code, line, column and message of each
    /// lexer error and each preprocessor error). Only counts go to stdout; its <c>errors</c> count is the lines of all .err files. A
    /// file or list line that fails gets a <c>&lt;index:D5&gt;.crash</c> file. Exit code 0, 2 for a bad command line.
    /// </summary>
    public static class PreprocessorDump
    {
        public static int Execute(string[] args)
        {
            var listFile = Program.Value(args, "--pp-dump");
            var outDir = Program.Value(args, "--out");
            if (string.IsNullOrEmpty(listFile) || listFile.StartsWith("--", StringComparison.Ordinal) || !File.Exists(listFile) ||
                string.IsNullOrEmpty(outDir) || outDir.StartsWith("--", StringComparison.Ordinal))
            {
                Console.Error.WriteLine("--pp-dump needs an existing list file and --out <dir>");
                return 2;
            }
            outDir = Path.GetFullPath(outDir);
            Directory.CreateDirectory(outDir);
            int index = 0, tokens = 0, errors = 0, ppoFiles = 0, crashes = 0;
            foreach (var line in File.ReadAllLines(listFile))
            {
                if (line.Length == 0)
                {
                    continue;
                }
                var name = index.ToString("D5", CultureInfo.InvariantCulture);
                index++;
                try
                {
                    // a line without a TAB is a failure of that line (a .crash file), not of the run
                    var columns = line.Split('\t');
                    var dialect = columns[0];
                    var path = Path.IsPathRooted(columns[1]) ? columns[1] : Path.Combine(BenchCorpus.RepoRoot, columns[1]);
                    var values = columns.Skip(2).ToList();
                    var (tokenCount, errorCount) = DumpFile(dialect, path, values, outDir, name);
                    tokens += tokenCount;
                    errors += errorCount;
                    if (File.Exists(Path.Combine(outDir, name + ".ppo")))
                    {
                        ppoFiles++;
                    }
                }
                catch (Exception ex)
                {
                    crashes++;
                    File.WriteAllText(Path.Combine(outDir, name + ".crash"), ex.GetType().FullName + ": " + ex.Message + "\r\n", new UTF8Encoding(false));
                }
            }
            Console.WriteLine("files " + index + ", ppo " + ppoFiles + ", tokens " + tokens + ", errors " + errors + ", crashes " + crashes);
            return 0;
        }

        private static (int Tokens, int Errors) DumpFile(string dialect, string path, IReadOnlyList<string> values, string outDir, string name)
        {
            var copy = Path.Combine(outDir, name + ".prg");
            File.Copy(path, copy, true);
            var optionValues = new List<string>(values)
            {
                "i:" + Path.GetDirectoryName(Path.GetFullPath(path)),
                "ppo+",
            };
            var options = XsIdeAdapter.ParseOptionsFor(dialect, optionValues);
            var text = File.ReadAllText(copy);
            var lexer = XSharpLexer.Create(text, copy, options);
            lexer.ForceOldEngine = true;
            var stream = lexer.GetTokenStream();
            stream.Fill();
            var parseErrors = new List<ParseErrorData>();
            var pp = new XSharpPreprocessor(lexer, stream, options, copy, Encoding.UTF8, SourceHashAlgorithm.Sha1, parseErrors);
            IList<IToken> result;
            try
            {
                result = pp.PreProcess();
            }
            finally
            {
                pp.Close();
            }
            var dump = new StringBuilder();
            foreach (var t in result)
            {
                dump.Append(t.Type.ToString(CultureInfo.InvariantCulture)).Append('\t')
                    .Append(t.Channel.ToString(CultureInfo.InvariantCulture)).Append('\t')
                    .Append(t.Line.ToString(CultureInfo.InvariantCulture)).Append('\t')
                    .Append(t.Column.ToString(CultureInfo.InvariantCulture)).Append('\t')
                    .Append((t.Text ?? "").Replace("\r", "\\r").Replace("\n", "\\n")).Append("\r\n");
            }
            File.WriteAllText(Path.Combine(outDir, name + ".pp"), dump.ToString(), new UTF8Encoding(false));
            var err = new StringBuilder();
            foreach (var e in lexer.LexErrors.Concat(parseErrors))
            {
                var node = e.Node;
                err.Append(e.Code.ToString()).Append('\t')
                    .Append((node?.Line ?? 0).ToString(CultureInfo.InvariantCulture)).Append('\t')
                    .Append((node?.Column ?? 0).ToString(CultureInfo.InvariantCulture)).Append('\t')
                    .Append(Message(e).Replace("\r", "\\r").Replace("\n", "\\n")).Append("\r\n");
            }
            File.WriteAllText(Path.Combine(outDir, name + ".err"), err.ToString(), new UTF8Encoding(false));
            return (result.Count, lexer.LexErrors.Count + parseErrors.Count);
        }

        private static string Message(ParseErrorData e)
        {
            var format = ErrorFacts.GetMessage(e.Code, CultureInfo.InvariantCulture);
            try
            {
                return e.Args == null || e.Args.Length == 0 ? format : string.Format(CultureInfo.InvariantCulture, format, e.Args);
            }
            catch (FormatException)
            {
                return format + " | " + string.Join(" | ", e.Args);
            }
        }
    }
}
