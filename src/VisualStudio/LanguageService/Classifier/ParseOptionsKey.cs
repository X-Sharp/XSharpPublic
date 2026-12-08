//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;

// The syntax tests link this file (ParseOptionsKeyTests), in their namespace as OncePerGeneration.cs (see there)
#if ONCEPERGENERATION_TESTS
#nullable disable
namespace XSharp.Syntax.Tests
#else
namespace XSharp.LanguageService
#endif
{
    /// <summary>
    /// What a buffer's new-parser document (IdeDocumentState) was built for: the file's project and the values of its
    /// parse options (dialect and option values, as SourceWalker.NewDocument hands them to the new parser). The classifier
    /// starts a new document, and so a full parse, when the key of the next parse is not the same: after a project switch in
    /// the dropdown, or when the project's options were replaced (e.g. its defines changed). Immutable.
    /// </summary>
    internal sealed class ParseOptionsKey
    {
        internal ParseOptionsKey(object project, string options)
        {
            Project = project;
            Options = options;
        }

        /// <summary>The project the document was built for (compared by reference).</summary>
        internal object Project { get; }

        /// <summary>The parse options as text (<see cref="Describe"/>); null without options.</summary>
        internal string Options { get; }

        /// <summary>Same project and equal option values (the options object itself may be another one).</summary>
        internal bool SameAs(ParseOptionsKey other)
        {
            return other != null && ReferenceEquals(Project, other.Project) && string.Equals(Options, other.Options, StringComparison.Ordinal);
        }

        /// <summary>The dialect and option values as one text; a separator no value contains, so other splits differ.</summary>
        internal static string Describe(string dialect, IEnumerable<string> values)
        {
            return dialect + "\0" + (values == null ? "" : string.Join("\0", values));
        }
    }

    /// <summary>
    /// The <see cref="ParseOptionsKey"/> of a project and its options object, cached for the last pair of references, so
    /// the parse of every version (the same project and options object) neither describes the options again nor allocates.
    /// Not thread-safe: the classifier calls it under _ideGate.
    /// </summary>
    internal sealed class ParseOptionsKeys<TOptions> where TOptions : class
    {
        private readonly Func<TOptions, string> _describe;
        private object _project;
        private TOptions _options;
        private ParseOptionsKey _key;

        /// <param name="describe">The options as text (with <see cref="ParseOptionsKey.Describe"/>); not called for null.</param>
        internal ParseOptionsKeys(Func<TOptions, string> describe)
        {
            _describe = describe;
        }

        internal ParseOptionsKey KeyOf(object project, TOptions options)
        {
            if (_key == null || !ReferenceEquals(project, _project) || !ReferenceEquals(options, _options))
            {
                _key = new ParseOptionsKey(project, options == null ? null : _describe(options));
                _project = project;
                _options = options;
            }
            return _key;
        }
    }
}
