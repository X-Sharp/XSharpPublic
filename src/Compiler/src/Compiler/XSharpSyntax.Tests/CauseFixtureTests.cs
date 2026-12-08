//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text;
using XSharp.Syntax.Diff;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The cause rules on fixtures with a real old side: each fixture's XsParser golden against the
    /// adapter output, compared as the diff runner compares the external code bases (blocks and locals on, the repository's
    /// allowlist.json, whose generic entries take the quirks without a cause rule, such as Q10) and attributed; every Mismatch
    /// must have one of the quirks the fixture is written for.
    /// </summary>
    public class CauseFixtureTests
    {
        internal static string RunnerAllowlistPath
            => Path.Combine(Corpus.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Diff", "allowlist.json");

        /// <summary>The Mismatch diffs of fixture <paramref name="name"/>, attributed by <see cref="CauseAttributor"/>.</summary>
        internal static IReadOnlyList<IdeDiff> AttributedMismatches(string name)
        {
            var (golden, actual) = IdeAdapterTests.Build(name, new IdeOptions { Blocks = true, Locals = true });
            var source = Path.Combine(IdeGoldenTests.FixtureDir, name + ".prg");
            var facts = new Lazy<OldFacts>(() => OldFacts.Build(golden, File.ReadAllText(source, Encoding.UTF8), source));
            var diffs = IdeComparer.Compare(golden, actual, Allowlist.Load(RunnerAllowlistPath), IdeArea.All, facts);
            CauseAttributor.Attribute(diffs, golden, actual, facts.Value);
            return diffs.Where(d => d.Category == DiffCategory.Mismatch).ToList();
        }

        [Theory]
        [InlineData("oi130_if_region", "xsparser:Q42")]
        [InlineData("oi130_locals_shift", "xsparser:Q53")]
        [InlineData("oi130_localfunc_in_block", "xsparser:Q83;xsparser:Q14c")]
        [InlineData("oi130_locals_else_branch", "xsparser:Q84")]
        [InlineData("oi130_span_end_gap", "xsparser:Q85;xsparser:Q86;xsparser:Q3/Q12")]
        [InlineData("oi130_type_texts", "xsparser:Q22;xsparser:Q16;xsparser:Q69")]
        [InlineData("oi130_names", "xsparser:Q89;xsparser:Q90;xsparser:Q16")]
        [InlineData("oi130_statements", "xsparser:Q91;xsparser:Q16;xsparser:Q50;xsparser:Q59;xsparser:Q64;xsparser:Q71")]
        [InlineData("oi130_entity_texts", "xsparser:Q42;xsparser:Q81;xsparser:Q82;xsparser:Q23;xsparser:Q22;xsparser:Q84")]
        public void Fixture_MismatchesHaveTheirQuirks(string name, string causes)
        {
            var expected = causes.Split(';');
            var mismatches = AttributedMismatches(name);

            Assert.NotEmpty(mismatches);
            var wrong = mismatches.Where(d => !expected.Contains(d.Cause)).ToList();
            Assert.True(wrong.Count == 0, name + ": mismatches without an expected cause\n"
                + string.Join("\n", wrong.Select(d => d.Cause + "  " + d.Area + " " + d.Rule + " " + d.Key + " " + d.Field + " " + d.Old + " -> " + d.New + " (line " + d.Line + ")")));
            foreach (var cause in expected)
            {
                Assert.True(mismatches.Any(d => d.Cause == cause), name + ": no mismatch with the cause " + cause);
            }
        }
    }
}
