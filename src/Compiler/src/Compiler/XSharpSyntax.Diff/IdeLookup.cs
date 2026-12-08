//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using XSharp.Syntax.Ide;

namespace XSharp.Syntax.Diff
{
    /// <summary>Finds the model element a diff key refers to (report excerpts, allowlist predicate anchors).</summary>
    public static class IdeLookup
    {
        /// <summary>Entity key "parent|kind|name|occurrence".</summary>
        public static IdeEntity Entity(IdeFile f, string entityKey)
        {
            var counts = new Dictionary<string, int>(StringComparer.Ordinal);
            foreach (var e in f.Entities)
            {
                var prefix = (e.ParentPath ?? "") + "|" + (e.Kind ?? "") + "|" + (e.Name ?? "");
                counts.TryGetValue(prefix, out int occurrence);
                counts[prefix] = occurrence + 1;
                if (IdeKeys.EntityKey(e, occurrence) == entityKey)
                {
                    return e;
                }
            }
            return null;
        }

        /// <summary>Block key "block|&lt;start&gt;" or "block|&lt;start&gt;|&lt;occurrence&gt;".</summary>
        public static IdeBlock Block(IdeFile f, string blockKey)
        {
            if (blockKey == null) return null;
            var parts = blockKey.Split('|');
            if (parts.Length < 2 || !int.TryParse(parts[1], NumberStyles.Integer, CultureInfo.InvariantCulture, out int start))
            {
                return null;
            }
            int occurrence = parts.Length > 2 && int.TryParse(parts[2], NumberStyles.Integer, CultureInfo.InvariantCulture, out int o) ? o : 0;
            return f.Blocks.Where(b => b.Token != null && b.Token.Start == start).Skip(occurrence).FirstOrDefault();
        }

        /// <summary>Local key "&lt;entity key: 4 parts&gt;|local|&lt;name&gt;|&lt;occurrence&gt;".</summary>
        public static IdeLocal Local(IdeFile f, string localKey)
        {
            if (localKey == null) return null;
            var parts = localKey.Split('|');
            if (parts.Length != 7 || parts[4] != "local" || !int.TryParse(parts[6], NumberStyles.Integer, CultureInfo.InvariantCulture, out int occurrence))
            {
                return null;
            }
            var entityKey = string.Join("|", parts, 0, 4);
            if (!f.LocalsByEntity.TryGetValue(entityKey, out var locals))
            {
                return null;
            }
            return locals.Where(l => (l.Name ?? "") == parts[5]).Skip(occurrence).FirstOrDefault();
        }

        /// <summary>Entities: the key; Locals: the first four parts of the key; Blocks (and no key): null.</summary>
        public static string EntityKeyOf(IdeDiff d)
        {
            if (d.Key == null) return null;
            switch (d.Area)
            {
                case IdeArea.Entities:
                    return d.Key;
                case IdeArea.Locals:
                    var parts = d.Key.Split('|');
                    return parts.Length >= 4 ? string.Join("|", parts, 0, 4) : null;
                default:
                    return null;
            }
        }

        /// <summary>The entity kind (second key part); null for blocks.</summary>
        public static string KindOf(IdeDiff d)
        {
            if (d.Area == IdeArea.Blocks || d.Key == null) return null;
            var parts = d.Key.Split('|');
            return parts.Length > 1 ? parts[1] : null;
        }
    }
}
