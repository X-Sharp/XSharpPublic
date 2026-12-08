//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using XSharp.LanguageService.Colorizer;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>The oldlex hook of XDocument (XDocument itself needs a VS text buffer).</summary>
    public class OldLexProbeTests
    {
        [Fact]
        public void Unset_CountsAndLogsNothing()
        {
            var log = new List<string>();
            var probe = new OldLexProbe(null, log.Add);
            Assert.False(probe.IsSet);
            Assert.False(probe.Count("Tokens"));
            Assert.Empty(log);
        }

        [Fact]
        public void Set_CountsEveryRead_LogsTheFirstCallerOnce()
        {
            var counters = new TokenSeamCounters();
            var log = new List<string>();
            var probe = new OldLexProbe(m => OldLexProbe.IsDeclaredIn(m, typeof(OldLexProbe)), log.Add);
            probe.Set(counters.CountOldLex);
            Assert.True(probe.IsSet);
            Assert.True(probe.Count("Tokens"));
            Assert.True(probe.Count("GetTokensInLineAndFollowing"));
            Assert.Equal(2, counters.OldLex);
            Assert.Equal(0, counters.LineLex);
            var line = Assert.Single(log);
            Assert.Contains("oldlex first read accessor=Tokens", line);
            Assert.Contains("caller=" + typeof(OldLexProbeTests).FullName + "." + nameof(Set_CountsEveryRead_LogsTheFirstCallerOnce), line);
        }

        [Fact]
        public void Cleared_CountsNothing_FirstReadStaysLoggedOnce()
        {
            var counters = new TokenSeamCounters();
            var log = new List<string>();
            var probe = new OldLexProbe(null, log.Add);
            probe.Set(counters.CountOldLex);
            probe.Count("Tokens");
            probe.Set(null);
            Assert.False(probe.Count("TokensPerLine"));
            probe.Set(counters.CountOldLex);
            probe.Count("TokensPerLine");
            Assert.Equal(2, counters.OldLex);
            Assert.Single(log);
        }

        [Fact]
        public void IsDeclaredIn_NestedTypes_Lambdas()
        {
            System.Reflection.MethodBase inLambda = null;
            System.Action probe = () => inLambda = System.Reflection.MethodBase.GetCurrentMethod();
            probe();
            Assert.True(OldLexProbe.IsDeclaredIn(inLambda, typeof(OldLexProbeTests)));
            Assert.False(OldLexProbe.IsDeclaredIn(inLambda, typeof(OldLexProbe)));
            Assert.False(OldLexProbe.IsDeclaredIn(null, typeof(OldLexProbe)));
        }
    }
}
