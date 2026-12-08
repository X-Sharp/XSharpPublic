//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.IO;
using XSharp.Syntax.Diff;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>The command line of the runner (XSharp.Syntax.Diff); only argument checks that end before a run.</summary>
    public sealed class ProgramTests
    {
        [Fact]
        public void Program_InvalidOptions_ExitTwo()
        {
            var outDir = Path.Combine(Path.GetTempPath(), "xs-diffprogram-unused");
            Assert.Equal(2, Program.Run(new[] { "--accept", "x", "--out", outDir }));
            Assert.False(Directory.Exists(outDir), "a usage error starts no run");
        }

        [Fact]
        public void Program_OracleOptions_Parse()
        {
            var options = Program.Parse(new[] { "--no-oracle", "--oracle-allowlist", "my-oracle.json", "--out", "x" });
            Assert.True(options.NoOracle);
            Assert.Equal("my-oracle.json", options.OracleAllowlistPath);

            var defaults = Program.Parse(new[] { "--out", "x" });
            Assert.False(defaults.NoOracle);
            Assert.Null(defaults.OracleAllowlistPath);
        }

        /// <summary>--native-lexer on|off sets the new side's lexer (default on); another value or none is a usage error that starts no run.</summary>
        [Fact]
        public void DiffArgs_NativeLexer_Parsed()
        {
            Assert.True(Program.Parse(new[] { "--out", "x" }).NativeLexer);
            Assert.True(Program.Parse(new[] { "--native-lexer", "on", "--out", "x" }).NativeLexer);
            Assert.False(Program.Parse(new[] { "--native-lexer", "off", "--out", "x" }).NativeLexer);
            Assert.Throws<System.ArgumentException>(() => Program.Parse(new[] { "--native-lexer", "maybe", "--out", "x" }));
            Assert.Throws<System.ArgumentException>(() => Program.Parse(new[] { "--out", "x", "--native-lexer" }));
            var outDir = Path.Combine(Path.GetTempPath(), "xs-diffprogram-unused");
            Assert.Equal(2, Program.Run(new[] { "--native-lexer", "maybe", "--out", outDir }));
            Assert.False(Directory.Exists(outDir), "a usage error starts no run");
        }

        [Fact]
        public void Program_ScopeAndGateOptions_Parse()
        {
            var options = Program.Parse(new[] { "--gate", "--scope", "my-scope.json", "--out", "x" });
            Assert.True(options.Gate);
            Assert.Equal("my-scope.json", options.ScopePath);

            var defaults = Program.Parse(new[] { "--out", "x" });
            Assert.False(defaults.Gate);
            Assert.Null(defaults.ScopePath);
        }

        /// <summary>
        /// A gate run always runs the oracle, so --gate with --no-oracle or --self-check is a
        /// usage error that starts no run.
        /// </summary>
        [Theory]
        [InlineData("--no-oracle")]
        [InlineData("--self-check")]
        public void Program_GateWithoutOracle_ExitTwo(string option)
        {
            Assert.Throws<System.ArgumentException>(() => Program.Parse(new[] { "--gate", option, "--out", "x" }));
            var outDir = Path.Combine(Path.GetTempPath(), "xs-diffprogram-unused");
            Assert.Equal(2, Program.Run(new[] { "--gate", option, "--out", outDir }));
            Assert.Equal(2, Program.Run(new[] { option, "--out", outDir, "--gate" }));
            Assert.False(Directory.Exists(outDir), "a usage error starts no run");
        }

        /// <summary>An explicitly given --scope file that does not exist is a setup error, as --baseline.</summary>
        [Fact]
        public void Program_MissingScopeFile_ExitTwo()
        {
            // its own folder: should the check regress, the run it starts must not leave the folder the usage tests look at
            var outDir = Path.Combine(Path.GetTempPath(), "xs-diffprogram-missing-scope");
            var missing = Path.Combine(Path.GetTempPath(), "xs-diffprogram-no-such-scope.json");
            Assert.False(File.Exists(missing));
            try
            {
                Assert.Equal(2, Program.Run(new[] { "--scope", missing, "--out", outDir }));
                Assert.False(Directory.Exists(outDir), "a setup error starts no run");
            }
            finally
            {
                if (Directory.Exists(outDir))
                {
                    Directory.Delete(outDir, true);
                }
            }
        }

        [Fact]
        public void Program_ScopeWithoutValue_ExitTwo()
        {
            var outDir = Path.Combine(Path.GetTempPath(), "xs-diffprogram-unused");
            Assert.Equal(2, Program.Run(new[] { "--out", outDir, "--scope" }));
            Assert.False(Directory.Exists(outDir), "a usage error starts no run");
        }

        [Fact]
        public void Program_OracleAllowlistWithoutValue_ExitTwo()
        {
            var outDir = Path.Combine(Path.GetTempPath(), "xs-diffprogram-unused");
            Assert.Equal(2, Program.Run(new[] { "--out", outDir, "--oracle-allowlist" }));
            Assert.False(Directory.Exists(outDir), "a usage error starts no run");
        }

        [Theory]
        [InlineData("0")]
        [InlineData("-3")]
        [InlineData("x")]
        [InlineData("1.5")]
        public void Program_InvalidThreads_ExitTwo(string value)
        {
            var outDir = Path.Combine(Path.GetTempPath(), "xs-diffprogram-unused");
            Assert.Equal(2, Program.Run(new[] { "--threads", value, "--out", outDir }));
            Assert.False(Directory.Exists(outDir), "a usage error starts no run");
        }

        /// <summary>
        /// --write-lists writes the selected files as the old side's list and their scope class (the gate
        /// view's CorpusScope classification) for "XsParserBaseline colorseam scope=&lt;file&gt;", and compares nothing.
        /// </summary>
        [Fact]
        public void Program_WriteLists_ListAndScopeOfTheSelectedFiles()
        {
            var outDir = Path.Combine(Path.GetTempPath(), "xs-diffprogram-lists-" + System.Guid.NewGuid().ToString("N"));
            try
            {
                Assert.True(Program.Parse(new[] { "--write-lists", "--out", "x" }).WriteLists);
                Assert.Equal(0, Program.Run(new[] { "--write-lists", "--files", "src/CompilerTests/Applications/C72*/**", "--out", outDir }));
                var list = File.ReadAllLines(Path.Combine(outDir, DiffRun.ListFileName));
                var scope = File.ReadAllLines(Path.Combine(outDir, DiffRun.ScopeFileName));
                Assert.Equal(list.Length, scope.Length);
                // C726 is a FoxPro project: it is parsed as FoxPro with its project's options, and in scope
                Assert.Contains("FoxPro\tsrc/CompilerTests/Applications/C726/Prg/C726.prg\tdialect:FoxPro\tmemvar+\tallowdot+\tnostddefs-", list);
                Assert.Contains("VO\tsrc/CompilerTests/Applications/C720/Prg/C720.prg", list);
                Assert.Contains(scope, l => l.StartsWith("src/CompilerTests/Applications/C726/Prg/C726.prg\tin-scope\t", System.StringComparison.Ordinal));
                Assert.Contains(scope, l => l.StartsWith("src/CompilerTests/Applications/C727/", System.StringComparison.Ordinal) && l.Contains("\tin-scope\t"));
                Assert.False(Directory.Exists(Path.Combine(outDir, "old")), "nothing is compared");
            }
            finally
            {
                if (Directory.Exists(outDir))
                {
                    Directory.Delete(outDir, true);
                }
            }
        }
    }
}
