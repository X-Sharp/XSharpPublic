//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;

namespace XSharp.LanguageService.FindReferences
{
    internal sealed class ReferenceHit
    {
        internal string FilePath { get; set; }
        internal string ProjectName { get; set; }
        /// <summary>0 based</summary>
        internal int Line { get; set; }
        /// <summary>0 based</summary>
        internal int Column { get; set; }
        internal int Length { get; set; }
        internal string LineText { get; set; }
        /// <summary>Editor classifications of the line, relative to the line start</summary>
        internal IReadOnlyList<ClassifiedRange> Classifications { get; set; }
        internal bool IsDefinition { get; set; }
        /// <summary>The declaration the hit belongs to: the target or a member of its override family</summary>
        internal string Group { get; set; }
        /// <summary>Position in the file text</summary>
        internal int Start { get; set; }
        /// <summary>None: the place surely refers to the target</summary>
        internal ReferenceUncertainty Uncertainty { get; set; }
        /// <summary>Comments or Strings when the hit is the name in a comment or string, otherwise None</summary>
        internal TextTokenKinds InText { get; set; }
    }

    /// <summary>Why a place may, or may not, refer to the target.</summary>
    internal enum ReferenceUncertainty
    {
        None,
        /// <summary>o:Name that the lookup cannot resolve</summary>
        LateBound,
        /// <summary>#Name</summary>
        Symbol,
        /// <summary>The name that the lookup cannot resolve at all</summary>
        Unresolved,
        /// <summary>Another overload fits the arguments as well</summary>
        AmbiguousOverload,
        /// <summary>The name in an excluded #ifdef block</summary>
        InactiveCode,
        /// <summary>The file could not be searched</summary>
        FileNotRead
    }

    internal readonly struct ClassifiedRange
    {
        internal ClassifiedRange(int start, int length, string classification)
        {
            Start = start;
            Length = length;
            Classification = classification;
        }
        internal int Start { get; }
        internal int Length { get; }
        /// <summary>Name of the classification type, e.g. "keyword"</summary>
        internal string Classification { get; }

        public override string ToString() => $"{Start},{Length},{Classification}";
    }

    internal interface IReferenceSink
    {
        void Add(IReadOnlyList<ReferenceHit> batch);
    }

    internal sealed class FindReferencesStats
    {
        internal int FilesInScope { get; set; }
        internal int FilesLexed { get; set; }
        internal int Candidates { get; set; }
        internal int Resolved { get; set; }
        internal int Unresolved { get; set; }
        internal int Hits { get; set; }
        /// <summary>Files (or other items) that could not be searched</summary>
        internal int Failed { get; set; }
        internal TimeSpan Elapsed { get; set; }
        /// <summary>Stopwatch ticks per phase of the search (the phase names of <see cref="PhaseNames"/>)</summary>
        internal readonly long[] PhaseTicks = new long[PhaseNames.Length];
        /// <summary>document: the scratch document of a lexed file</summary>
        internal static readonly string[] PhaseNames = { "scope", "read", "lex", "scan", "entities", "resolve", "overload", "document" };
        internal const int Scope = 0, Read = 1, Lex = 2, Scan = 3, Entities = 4, Resolve = 5, Overload = 6, Document = 7;

        /// <summary>Adds the ticks since <paramref name="start"/> to <paramref name="phase"/> and returns the current timestamp.</summary>
        internal long AddPhase(int phase, long start)
        {
            var now = System.Diagnostics.Stopwatch.GetTimestamp();
            PhaseTicks[phase] += now - start;
            return now;
        }

        /// <summary>The phase times as "scope=1.2 read=..." in milliseconds</summary>
        internal string Phases()
        {
            var parts = new string[PhaseNames.Length];
            for (int i = 0; i < parts.Length; i++)
                parts[i] = FormattableString.Invariant($"{PhaseNames[i]}={PhaseTicks[i] * 1000.0 / System.Diagnostics.Stopwatch.Frequency:F1}");
            return string.Join(" ", parts);
        }

        public override string ToString()
        {
            return $"files in scope {FilesInScope}, lexed {FilesLexed}, candidates {Candidates}, resolved {Resolved}, unresolved {Unresolved}, hits {Hits}, failed {Failed}, {Elapsed.TotalMilliseconds:F0} ms";
        }
    }
}
