//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;

namespace XSharp.Syntax.Diff
{
    public enum DiffCategory { Crash, Unsupported, Allowlisted, Mismatch }

    public enum DiffRule { MissingInNew, ExtraInNew, Value }

    [Flags]
    public enum IdeArea { Entities = 1, Blocks = 2, Locals = 4, All = 7 }

    /// <summary>One difference between the old and the new parser model of a file.</summary>
    public sealed class IdeDiff
    {
        public string File { get; set; }
        public IdeArea Area { get; set; }
        public DiffCategory Category { get; set; }
        public DiffRule Rule { get; set; }
        /// <summary>Entity key; "block|&lt;token start&gt;" for blocks; entity key + "|local|Name|occurrence" for locals.</summary>
        public string Key { get; set; }
        /// <summary>JSON property name, with a path for nested values (parameters[1].typeName, span.stop). Null for MissingInNew/ExtraInNew.</summary>
        public string Field { get; set; }
        public string Old { get; set; }
        public string New { get; set; }
        /// <summary>The unsupported construct that covers this diff (Category Unsupported only).</summary>
        public string Construct { get; set; }
        /// <summary>1-based source line of the old-side element if present, else the new-side element; 0 for file-level diffs.</summary>
        public int Line { get; set; }
        /// <summary>Index of the allowlist entry that matched (Category Allowlisted only).</summary>
        public int? AllowlistIndex { get; set; }
        /// <summary>
        /// Category Allowlisted by an entry with "when": the diff is frozen in the baseline as an "A" line and classified
        /// like a Mismatch (new, changed, known, stale), because the entry does not constrain the new parser's value.
        /// </summary>
        public bool Frozen { get; set; }
        /// <summary>Cause tag of a Mismatch diff (null otherwise).</summary>
        public string Cause { get; set; }
        /// <summary>Baseline status of the diff: "new", "changed", "known" or "stale"; null when the run has no baseline result for it.</summary>
        public string Baseline { get; set; }
        /// <summary>The scope class of the file the diff belongs to (decision D3); set by the run.</summary>
        public ScopeClass Scope { get; set; }
    }
}
