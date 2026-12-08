//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;

// The syntax tests link this file (OncePerGenerationTests); a namespace XSharp.LanguageService there would hide the
// LanguageService.CodeAnalysis namespace in all their files (and they compile with nullable reference types)
#if ONCEPERGENERATION_TESTS
#nullable disable
namespace XSharp.Syntax.Tests
#else
namespace XSharp.LanguageService
#endif
{
    /// <summary>
    /// One parse per lex generation (a counter the classifier bumps for every lex result that replaces the tokens of
    /// its XDocument; the token list itself is refilled in place, so it cannot be the key). <see cref="Take"/> hands a caller
    /// the parse of its generation that is running or completed, or starts one, so a second caller of a generation awaits the
    /// first one's parse instead of parsing again and still returns only when the results are there. A failed parse does
    /// not count: the next caller of that generation starts a new one. A caller of another generation always starts its own
    /// parse (an older parse runs on, as before); only the newest generation is remembered. VS-free (the parse is a type
    /// parameter), so the syntax tests link and test it.
    /// </summary>
    internal sealed class OncePerGeneration<TParse> where TParse : class
    {
        private readonly object _lock = new object();
        private readonly Func<TParse, bool> _failed;
        private long _generation = long.MinValue;
        private TParse _parse;

        /// <param name="failed">True when a completed parse failed (faulted or canceled); false while it runs.</param>
        internal OncePerGeneration(Func<TParse, bool> failed)
        {
            _failed = failed;
        }

        /// <summary>
        /// The parse of <paramref name="generation"/> to await: the running or successfully completed one, else a new one from
        /// <paramref name="start"/> (<paramref name="started"/> true then). <paramref name="start"/> runs under the lock: it
        /// must only start the parse, not run it inline.
        /// </summary>
        internal TParse Take(long generation, Func<TParse> start, out bool started)
        {
            lock (_lock)
            {
                if (_parse != null && generation == _generation && !_failed(_parse))
                {
                    started = false;
                    return _parse;
                }
                var parse = start();
                started = true;
                if (generation >= _generation)
                {
                    _generation = generation;
                    _parse = parse;
                }
                return parse;
            }
        }
    }
}
