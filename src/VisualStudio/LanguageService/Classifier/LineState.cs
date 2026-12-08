//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using System;
using Microsoft.VisualStudio.Text;

namespace XSharp.LanguageService
{
    // LineFlags: Colorizer\LineFlags.cs
    /// <summary>
    /// This class keeps the state for 0 based line numbers
    /// </summary>
    internal class XSharpLineState: XSharpLineInfo<LineFlags>
    {

        internal XSharpLineState() : base()
        {

        }

        /// <summary>
        /// The lexical flags of a line (new path). <paramref name="final"/> is true when they come from the token
        /// source of this line state's own version (they are kept), false for provisional flags (the version's source is
        /// not installed yet; they are returned, not kept).
        /// </summary>
        internal delegate LineFlags FlagsProvider(int line, out bool final);

        // New path: the lexical flags of a line come on demand from the version's token source; the
        // entity flags are set as before (RegisterEntityBoundaries). A line's final lexical flags are computed once and OR-ed
        // into the dictionary, so Get and SetFlags see lexical | entity flags as the old path does. Lines holds only the
        // lines computed so far (every line that Get or SetFlags touched, so every entity line); the line separators read
        // only the entity flags from it. The provider never lexes (no whole-file lex for line flags).
        private volatile FlagsProvider _provider;
        private readonly System.Collections.Concurrent.ConcurrentDictionary<int, bool> _computed = new System.Collections.Concurrent.ConcurrentDictionary<int, bool>();

        /// <summary>
        /// The source of the lexical flags of this version's lines (the provider must not throw). A new provider keeps the
        /// lines computed before: both describe the same text.
        /// </summary>
        internal void SetProvider(FlagsProvider provider)
        {
            _provider = provider;
        }

        internal override bool Get(int line, out LineFlags value)
        {
            var provider = _provider;
            if (provider != null && line >= 0 && !_computed.ContainsKey(line))
            {
                var flags = provider(line, out var final);
                if (!final)
                {
                    // provisional: this version's source is not installed yet
                    var found = base.Get(line, out value);
                    value |= flags;
                    return found || flags != LineFlags.None;
                }
                // The provider ran outside the lock; the merge and the mark are one step under lock(dict), as SetFlags'
                // read-modify-write is, so neither loses the other's flags; only the first final result of a line is OR-ed in
                lock (dict)
                {
                    if (!_computed.ContainsKey(line))
                    {
                        if (flags != LineFlags.None)
                        {
                            base.Get(line, out var old);
                            dict[line] = old | flags;
                        }
                        _computed[line] = true;
                    }
                }
            }
            return base.Get(line, out value);
        }
        internal void Clear()
        {
            lock (dict)
            {
                dict.Clear();
                _computed.Clear();
            }
        }
        // Lock order: classifier gate -> XDocument (lock this) -> XSharpLineState (lock dict); XDocument._lazyGate ->
        // XDocument (lock this). The provider reads the installed token source (and, on a tree source's exception, lexes
        // that version once), so it never runs under lock(dict): the methods below compute the line's lexical flags first
        // (Get) and read the dictionary only inside the lock.
        internal void SetFlags(int line, LineFlags flags)
        {
            Get(line, out _);
            lock (dict)
            {
                base.Get(line, out var oldFlags);
                Set(line, oldFlags | flags);
            }
        }

        internal bool IsComment(int line)
        {
            Get(line, out var flags);
            return flags.HasFlag(LineFlags.SingleLineComments) ||
                flags.HasFlag(LineFlags.MultiLineComments) ||
                flags.HasFlag(LineFlags.DocComments);
        }
        internal void RemoveFlags(int line, LineFlags flags)
        {
            Get(line, out _);
            lock (dict)
            {
                if (dict.ContainsKey(line))
                {
                    base.Get(line, out var oldflags);
                    Set(line, oldflags &= ~flags);
                }
            }
        }

    }




}
