//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;

// The syntax tests link this file (HandedOverParseTests), in their namespace as OncePerGeneration.cs (see there)
#if ONCEPERGENERATION_TESTS
#nullable disable
namespace XSharp.Syntax.Tests
#else
namespace XSharp.LanguageService
#endif
{
    /// <summary>
    /// The parse of the version that a buffer's new-parser document (IdeDocumentState) handed over
    /// last, keyed by that state and that version (both by reference). A second caller of the same version under the same
    /// state awaits it (<see cref="TryJoin"/>) instead of returning before its conversion and apply are done. A new version or
    /// a new state is another key and parses; a failed parse is not taken as done (<see cref="TryJoin"/> is false
    /// then, so the caller parses the version again). VS-free (the parse is a type parameter), so the syntax tests link and
    /// test it. Not thread-safe: the classifier calls it under _ideGate, with the hand-over it records.
    /// </summary>
    internal sealed class HandedOverParse<TParse> where TParse : class
    {
        private readonly Func<TParse, bool> _failed;
        private object _state;
        private object _version;
        private TParse _parse;

        /// <param name="failed">True when a completed parse failed (faulted or canceled); false while it runs.</param>
        internal HandedOverParse(Func<TParse, bool> failed)
        {
            _failed = failed;
        }

        /// <summary>The running or successfully completed parse of <paramref name="version"/> under <paramref name="state"/>.</summary>
        internal bool TryJoin(object state, object version, out TParse parse)
        {
            if (_parse != null && ReferenceEquals(state, _state) && ReferenceEquals(version, _version) && !_failed(_parse))
            {
                parse = _parse;
                return true;
            }
            parse = null;
            return false;
        }

        /// <summary>
        /// Records the parse that the hand-over of <paramref name="version"/> under <paramref name="state"/> started. Returns the
        /// last parse of the replaced state when <paramref name="state"/> is a new one, and the last parse of the same
        /// version when that version is handed over again (the full reparse after a pending UDC rule build,
        /// IdeDocumentState.ForceFullParse; or a parse after a failed one), else null: the new parse runs after it, so the
        /// earlier parse (a lenient model of the same version, a replaced state) cannot finish last.
        /// </summary>
        internal TParse Set(object state, object version, TParse parse)
        {
            var replaced = _parse != null && (!ReferenceEquals(state, _state) || ReferenceEquals(version, _version)) ? _parse : null;
            _state = state;
            _version = version;
            _parse = parse;
            return replaced;
        }

        /// <summary>
        /// <paramref name="state"/> made the last hand-over. False when a new state (project or options change) replaced
        /// it: a parse of the replaced state does not install or apply.
        /// </summary>
        internal bool IsCurrentState(object state)
        {
            return _parse != null && ReferenceEquals(state, _state);
        }
    }
}
