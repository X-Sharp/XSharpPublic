//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System.Threading;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The process-wide count of whole-file lexes per <see cref="XsLexRoute"/>:<see cref="XsLex.File"/> counts
    /// every call once (a native lex that throws as <see cref="XsLexRoute.AntlrInternalFailure"/>); the bench and the log analysis read
    /// the sums, so <see cref="Native"/> + <see cref="Antlr"/> is the number of whole-file lexes. The incremental parser's slice lexes are no whole-file lexes: a native slice lex that fails
    /// (it returns a default array and the parser reparses in full) counts in <see cref="SliceFallbacks"/> only, never in a route (so <c>lexantlr</c> holds no slice failures).
    /// </summary>
    internal static class XsLexCounters
    {
        private static readonly int[] s_counts = new int[XsLexRoutes.Count];

        private static int s_sliceFallbacks;

        internal static void Count(XsLexRoute r) => Interlocked.Increment(ref s_counts[(int)r]);

        internal static int Get(XsLexRoute r) => Volatile.Read(ref s_counts[(int)r]);

        /// <summary>
        /// The files lexed natively: every route for which <see cref="XsLexRoutes.IsNative"/> is true (<c>native</c>, <c>native:cond</c>
        /// and <c>native:pp</c>).
        /// </summary>
        internal static int Native => Sum(native: true);

        /// <summary>
        /// Every other route: the files lexed on today's path with the switch off (<c>antlr:off</c>), and the native lexes that threw
        /// (<c>antlr:failure</c>: counted, then rethrown). With the switch on nothing else counts here.
        /// </summary>
        internal static int Antlr => Sum(native: false);

        /// <summary>The native slice lexes (<see cref="XsLex.Slice"/>) that failed (default array, the parser reparses in full).</summary>
        internal static int SliceFallbacks => Volatile.Read(ref s_sliceFallbacks);

        internal static void CountSliceFallback() => Interlocked.Increment(ref s_sliceFallbacks);

        private static int Sum(bool native)
        {
            int sum = 0;
            for (int i = 0; i < s_counts.Length; i++)
            {
                if (XsLexRoutes.IsNative((XsLexRoute)i) == native)
                {
                    sum += Volatile.Read(ref s_counts[i]);
                }
            }
            return sum;
        }

        internal static void Reset()
        {
            for (int i = 0; i < s_counts.Length; i++)
            {
                Interlocked.Exchange(ref s_counts[i], 0);
            }
            Interlocked.Exchange(ref s_sliceFallbacks, 0);
        }
    }
}
