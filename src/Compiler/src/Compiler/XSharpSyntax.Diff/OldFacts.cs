//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Globalization;
using XSharp.Syntax.Ide;

namespace XSharp.Syntax.Diff
{
    /// <summary>
    /// The named predicates over the old element of a diff. JSON names: the member name with a
    /// lower-case first letter (<see cref="OldFacts.TryParse"/>). The first sixteen are allowlistable (XsParser quirks,
    /// among them OldCustomAttributesWithTrivia and the three end quirks
    /// OldStopAtEof, OldStopPastParentEnd and OldStopInExcludedCode); the rest describe new-parser issues or quirk
    /// shapes that need the whole file and exist for cause attribution only.
    /// </summary>
    public enum Fact
    {
        OldIsLastEntity,
        OldNextIsPseudo,
        OldNextHasOtherParent,
        OldStopBeforeStart,
        OldLocalUnnamed,
        OldSetCallBlock,
        OldSetCallValueLocal,
        LineShiftIsPrefixNewlines,
        OldHasXmlDoc,
        OldEndsBeforeNextType,
        OldNamespaceWithoutEnd,
        LineEndBeforeNextXmlDoc,
        OldCustomAttributesWithTrivia,
        OldStopAtEof,
        OldStopPastParentEnd,
        OldStopInExcludedCode,
        ParentKeyDiffers,
        OldStartsWithAttribute,
        InsideIfRegion,
        ContainsIfRegion,
        EnumMember,
        OldHasCustomAttributes,
        OldNamespacePopped,
        OnlyTriviaBeforeNextXmlDoc,
        OldLastTypeToEof,
    }

    /// <summary>
    /// A per-file index over the old (XsParser) dump that answers the <see cref="Fact"/> predicates about the old element
    /// of a diff. Built once per file from the old <see cref="IdeFile"/> and the source text.
    /// <para>
    /// Anchor: Entities → the old entity of the key; Locals → the old owner entity (the entity part of the
    /// key) plus the old local when there is one; Blocks → the old block of the key. A diff without an anchor makes every
    /// predicate false, except <see cref="Fact.InsideIfRegion"/>, which uses the diff's line (the new element's line when
    /// there is no old one). Entity predicates on a Locals diff are evaluated on the owner entity; on a Blocks diff they
    /// are false.
    /// </para>
    /// </summary>
    public sealed class OldFacts
    {
        // in the order of Fact
        private static readonly string[] JsonNames =
        {
            "oldIsLastEntity", "oldNextIsPseudo", "oldNextHasOtherParent", "oldStopBeforeStart", "oldLocalUnnamed",
            "oldSetCallBlock", "oldSetCallValueLocal", "lineShiftIsPrefixNewlines", "oldHasXmlDoc",
            "oldEndsBeforeNextType", "oldNamespaceWithoutEnd", "lineEndBeforeNextXmlDoc", "oldCustomAttributesWithTrivia",
            "oldStopAtEof", "oldStopPastParentEnd", "oldStopInExcludedCode", "parentKeyDiffers", "oldStartsWithAttribute", "insideIfRegion", "containsIfRegion", "enumMember",
            "oldHasCustomAttributes", "oldNamespacePopped", "onlyTriviaBeforeNextXmlDoc", "oldLastTypeToEof",
        };

        /// <summary>The kinds XsParser's types loop treats as types (XSourceTypeSymbol, XsParser.prg:368-380): Kind.IsType plus Namespace.</summary>
        private static readonly HashSet<string> TypeLoopKinds = new HashSet<string>(StringComparer.Ordinal)
        {
            "Class", "Structure", "Interface", "Delegate", "Enum", "VOStruct", "Union", "Namespace",
        };

        /// <summary>
        /// Entities that XsParser.ParsePPLine adds to the EntityList without WithEnd (XsParser.prg:502-575). The dump
        /// writes Kind names; YCommand/YTranslate come from the same code path as XCommand/XTranslate.
        /// </summary>
        private static readonly HashSet<string> PseudoKinds = new HashSet<string>(StringComparer.Ordinal)
        {
            "Include", "Define", "Undefine", "Command", "XCommand", "YCommand", "Translate", "XTranslate", "YTranslate",
        };

        /// <summary>Kind.IsPPSymbol (XSharpCodeModelXs Model/ExtensionMethods.prg:199-211): the pseudo kinds plus Attribute.</summary>
        private static readonly HashSet<string> PrefixKinds = new HashSet<string>(PseudoKinds, StringComparer.Ordinal) { "Attribute" };

        /// <summary>Kind.IsType (ExtensionMethods.prg:294-305): the kinds a parentPath segment can name.</summary>
        private static readonly HashSet<string> TypeKinds = new HashSet<string>(StringComparer.Ordinal)
        {
            "Class", "Structure", "Interface", "Delegate", "Enum", "VOStruct", "Union",
        };

        private readonly IdeFile file;
        private readonly string source;
        private readonly List<IdeEntity> entities;
        private readonly string[] keys;
        private readonly Dictionary<string, int> indexByKey = new Dictionary<string, int>(StringComparer.Ordinal);
        /// <summary>Index of the parent type entity, -1 when there is none (empty parentPath or not found).</summary>
        private readonly int[] parent;
        private readonly int[] prefixShift;
        private readonly int lastNonPseudo = -1;
        /// <summary>1-based (open, close) lines of the #if regions; close is int.MaxValue for an unclosed region.</summary>
        private readonly List<(int Open, int Close)> ifRegions = new List<(int Open, int Close)>();
        /// <summary>Token starts of the old blocks that are <see cref="Fact.OldSetCallBlock"/>.</summary>
        private readonly List<int> setCallStarts = new List<int>();
        private HashSet<string> missingOrExtraEntityKeys;
        /// <summary>The file has a BEGIN NAMESPACE entity without END tokens (Q26).</summary>
        private readonly bool hasNamespaceWithoutEnd;
        /// <summary>The first (BEGIN) line of the first BEGIN NAMESPACE entity without END tokens (Q26); int.MaxValue when there is none.</summary>
        private readonly int firstPoppedNamespaceLine = int.MaxValue;
        /// <summary>Start offset of each line (0-based line index).</summary>
        private readonly List<int> lineStarts = new List<int> { 0 };
        /// <summary>The file the preprocessor resolves #include against (its defines count); null or empty when there is none.</summary>
        private readonly string sourcePath;
        /// <summary>Per 0-based line: code the preprocessor excludes / an active token (<see cref="ScanPreprocessedLines"/>); built on first use.</summary>
        private bool[] excludedLines;
        private bool[] activeLines;

        private OldFacts(IdeFile oldFile, string sourceText, string path)
        {
            file = oldFile;
            source = sourceText ?? "";
            sourcePath = path;
            entities = oldFile.Entities;
            int n = entities.Count;
            keys = new string[n];
            parent = new int[n];
            prefixShift = new int[n];

            // keys (IdeKeys.EntityKey, counted as IdeLookup.Entity counts them), parents, the last non-pseudo entity
            var counts = new Dictionary<string, int>(StringComparer.Ordinal);
            var lastTypeByPath = new Dictionary<string, int>(StringComparer.Ordinal);
            for (int i = 0; i < n; i++)
            {
                var e = entities[i];
                var prefix = (e.ParentPath ?? "") + "|" + (e.Kind ?? "") + "|" + (e.Name ?? "");
                counts.TryGetValue(prefix, out int occurrence);
                counts[prefix] = occurrence + 1;
                keys[i] = IdeKeys.EntityKey(e, occurrence);
                indexByKey[keys[i]] = i;

                var parentPath = e.ParentPath ?? "";
                parent[i] = parentPath.Length > 0 && lastTypeByPath.TryGetValue(parentPath, out int p) ? p : -1;
                if (TypeKinds.Contains(e.Kind ?? ""))
                {
                    lastTypeByPath[parentPath.Length > 0 ? parentPath + "/" + e.Name : e.Name ?? ""] = i;
                }
                if (!IsPseudo(e))
                {
                    lastNonPseudo = i;
                }
                if (IsNamespaceWithoutEnd(e))
                {
                    hasNamespaceWithoutEnd = true;
                    firstPoppedNamespaceLine = Math.Min(firstPoppedNamespaceLine, e.Span?.StartLine ?? -1);
                }
            }
            for (int p = 0; p < source.Length; p++)
            {
                if (source[p] == '\n' || (source[p] == '\r' && (p + 1 >= source.Length || source[p + 1] != '\n')))
                {
                    lineStarts.Add(p + 1);
                }
            }

            ComputePrefixShifts();
            ScanIfRegions();
            foreach (var b in oldFile.Blocks)
            {
                if (IsSetCall(b))
                {
                    setCallStarts.Add(b.Token.Start);
                }
            }
        }

        /// <summary>
        /// Builds the index for one file: the old dump and the source text it was parsed from. <paramref name="sourcePath"/> is the
        /// file's absolute path, for the #include files whose defines decide which code an #if excludes
        /// (<see cref="Fact.OldStopInExcludedCode"/>); null when there is none.
        /// </summary>
        public static OldFacts Build(IdeFile oldFile, string sourceText, string sourcePath = null)
        {
            if (oldFile == null) throw new ArgumentNullException(nameof(oldFile));
            return new OldFacts(oldFile, sourceText, sourcePath);
        }

        /// <summary>The file's diffs, for <see cref="Fact.ParentKeyDiffers"/>: the keys of its Entities MissingInNew/ExtraInNew diffs.</summary>
        public void UseFileDiffs(IReadOnlyList<IdeDiff> fileDiffs)
        {
            var set = new HashSet<string>(StringComparer.Ordinal);
            if (fileDiffs != null)
            {
                foreach (var d in fileDiffs)
                {
                    if (d.Area == IdeArea.Entities && d.Key != null && (d.Rule == DiffRule.MissingInNew || d.Rule == DiffRule.ExtraInNew))
                    {
                        set.Add(d.Key);
                    }
                }
            }
            missingOrExtraEntityKeys = set;
        }

        /// <summary>
        /// The first nine predicates, the three XsParser-quirk predicates OldEndsBeforeNextType,
        /// OldNamespaceWithoutEnd and LineEndBeforeNextXmlDoc, OldCustomAttributesWithTrivia (Q34) and the three end quirks
        /// (OldStopAtEof, OldStopPastParentEnd, OldStopInExcludedCode) may appear in an allowlist entry's "when"; the
        /// rest may not.
        /// </summary>
        public static bool IsAllowlistable(Fact f)
        {
            return f >= Fact.OldIsLastEntity && f <= Fact.OldStopInExcludedCode;
        }

        /// <summary>The JSON name of a predicate (exact, case-sensitive spelling, e.g. "oldIsLastEntity").</summary>
        public static bool TryParse(string jsonName, out Fact f)
        {
            for (int i = 0; i < JsonNames.Length; i++)
            {
                if (string.Equals(JsonNames[i], jsonName, StringComparison.Ordinal))
                {
                    f = (Fact)i;
                    return true;
                }
            }
            f = default;
            return false;
        }

        /// <summary>
        /// The Q17 line shift of the locals of the entity with this key (0 for an unknown or null key): how many lines
        /// further down XsParser's SourceWalker.ParseLocals puts the locals than they are. Mirrors
        /// src/VisualStudio/XSharpCodeModelXs/Parser/SourceWalker.prg:
        /// <list type="bullet">
        /// <item>lines 113-122: for each entity of the file's EntityList in order, append the SourceCode of a Kind.IsPPSymbol
        /// entity (Attribute, Include, Define, Undefine, (X/Y)Command, (X/Y)Translate) as one line (++nLines), then stop at
        /// the first entity whose start line is at or after the member's start line (that entity is still counted when it
        /// is a PP entity);</item>
        /// <item>lines 124-126: when the member's parent is a type of Kind.Class (not the global type), append the class
        /// SourceCode as one line (nLines += 1);</item>
        /// <item>lines 128/140: move the locals back by nLines (startLine -= nLines).</item>
        /// </list>
        /// Each prefix counts as one line, so the shift is the number of line breaks inside those SourceCode strings.
        /// </summary>
        public int PrefixLineShift(string entityKey)
        {
            return entityKey != null && indexByKey.TryGetValue(entityKey, out int i) ? prefixShift[i] : 0;
        }

        /// <summary>The source text from offset <paramref name="start"/> to <paramref name="end"/> (exclusive), clipped to the source (Q85, Q86).</summary>
        public string Slice(int start, int end)
        {
            start = Math.Max(0, start);
            end = Math.Min(source.Length, end);
            return end > start ? source.Substring(start, end - start) : "";
        }

        /// <summary>
        /// The source text of the 0-based line <paramref name="line"/> including its line break (CRLF, LF or CR); null for a
        /// line outside the source. Used by the cause rules that check a quirk's mechanism in the source (Q43, Q51).
        /// </summary>
        public string LineText(int line)
        {
            if (line < 0 || line >= lineStarts.Count)
            {
                return null;
            }
            int end = line + 1 < lineStarts.Count ? lineStarts[line + 1] : source.Length;
            return source.Substring(lineStarts[line], end - lineStarts[line]);
        }

        /// <summary>
        /// Evaluates a predicate on the diff's anchor (class remarks). Definitions:
        /// <list type="bullet">
        /// <item><b>OldIsLastEntity</b>: the anchor entity is the last entity of the old order whose kind is not a pseudo kind.</item>
        /// <item><b>OldNextIsPseudo</b>: the next entity in old order exists and has a pseudo kind (Include, Define, Undefine,
        /// Command, XCommand, YCommand, Translate, XTranslate, YTranslate; not Using, not Attribute).</item>
        /// <item><b>OldNextHasOtherParent</b>: the anchor's parentPath is not empty, the next entity exists and its parentPath
        /// (null read as empty) differs ordinally.</item>
        /// <item><b>OldStopBeforeStart</b>: the anchor entity's span.stop &lt; span.start.</item>
        /// <item><b>OldLocalUnnamed</b>: a Locals diff whose old local exists and has a null or empty name.</item>
        /// <item><b>OldSetCallBlock</b>: a Blocks diff whose old block has keyword SET (ordinal ignore case) and the first
        /// character after token start + 3 that is not a space or tab is "(" (a line break ends the search).</item>
        /// <item><b>OldSetCallValueLocal</b>: a Locals diff whose old local is named Value (ordinal ignore case) and the
        /// token start of an OldSetCallBlock block lies within the owner's [span.start, span.stop].</item>
        /// <item><b>LineShiftIsPrefixNewlines</b>: a Locals diff of field span.startLine or span.endLine whose Old and New are
        /// integers with Old − New == <see cref="PrefixLineShift"/>(owner key) ≥ 1. False for Entities and Blocks.</item>
        /// <item><b>OldHasXmlDoc</b>: the anchor entity's xmlComments is not empty.</item>
        /// <item><b>ParentKeyDiffers</b>: Entities: the key of the anchor's parent type entity (the nearest preceding type
        /// entity whose own path equals the anchor's parentPath) is the key of an Entities MissingInNew/ExtraInNew diff of
        /// <see cref="UseFileDiffs"/>; Locals: the owner key is. Throws <see cref="InvalidOperationException"/> before
        /// <see cref="UseFileDiffs"/>.</item>
        /// <item><b>OldStartsWithAttribute</b>: the anchor entity's SourceCode, without leading white space, starts with "[".</item>
        /// <item><b>InsideIfRegion</b>: diff.Line (1-based) lies strictly between the open and the close line of an #if region
        /// (an unclosed region runs to the end of the file). Needs no anchor.</item>
        /// <item><b>ContainsIfRegion</b>: an #if open line lies within the anchor entity's [startLine + 1, endLine + 1].</item>
        /// <item><b>EnumMember</b>: the anchor entity's kind is EnumMember.</item>
        /// <item><b>OldEndsBeforeNextType</b> (Q5): the anchor entity is a type of XsParser's types loop (Class, Structure,
        /// Interface, Delegate, Enum, VOStruct, Union, Namespace), a later old entity of such a kind exists, and for the first
        /// one (next) the anchor's span.stop == next span.start − 1, span.endColumn == 0 and span.endLine == next
        /// span.startLine − 1: the end XsParser.prg:372-380 gives a type whose range is still one line.</item>
        /// <item><b>OldNamespaceWithoutEnd</b> (Q26): the anchor entity is a Namespace whose blockTokens contain BEGIN and no END.</item>
        /// <item><b>LineEndBeforeNextXmlDoc</b> (Q19): an Entities diff of field span.stop or span.endColumn whose Old and
        /// New are integers; the next old entity has XML documentation; the text after the anchor's span.stop up to the end
        /// of its line is only blanks and comments (// to the end of the line, /* */ closed on that line) followed by a line
        /// break; and New − Old equals the distance from span.stop to the last character of that line break.</item>
        /// <item><b>OldCustomAttributesWithTrivia</b> (Q34): the anchor entity's customAttributes, without leading white
        /// space, is not empty and does not start with "[": XsParser's TokensAsString(aAttribs) puts the trivia of the first
        /// "[" (doc comments, comments, #region lines) in front of the attribute text.</item>
        /// <item><b>OldStopAtEof</b> (Q3/Q12): the anchor entity's span.stop is at or after the offset of the
        /// last non-blank character of the source, and the line of that character is not an #endregion, #endif or #include line:
        /// XsParser.prg:420-434 extends the last entity to the last token of the file. An old end at such a directive line (the
        /// token in front of END CLASS, or the #endif of a region at the end of the file) is another quirk.</item>
        /// <item><b>OldStopPastParentEnd</b> (Q4): the anchor entity has a parent type entity (the nearest
        /// preceding type entity whose own path is its parentPath) with an END block token, the anchor's span.start lies before and
        /// its span.stop at or after the first non-blank character of the line of the parent's last END block token (a member
        /// declared behind END CLASS with a CLASS clause is not the quirk): XsParser ends a member at the
        /// token in front of the next entity, across the END line of its type. An ENDCLASS block token (the
        /// end of an XPP class) counts as END.</item>
        /// <item><b>OldStopInExcludedCode</b> (Q20): the anchor entity's span.endLine is a line
        /// of code the preprocessor excludes, or an #endif line whose last non-blank line above is such a line, and the excluded
        /// code follows the entity's last active token: between the last line at or after the entity's start line that holds an
        /// active token and the end line there are only excluded lines, preprocessor lines and blank or comment lines; a type with
        /// later old member entities is not the shape (its code goes on behind the excluded lines, see
        /// <see cref="TypeHeaderEndsInExcludedCode"/>). XsParser
        /// ends the entity at the last default-channel token in front of the next entity, and the EOS of an excluded line stays on
        /// the default channel. Excluded and active come from the preprocessor as XsParser runs it (XsIdeAdapter.PreprocessedText:
        /// the new parser's IDE-mode lexing with the old file's dialect and the file's path for #include, DisabledTextTrivia),
        /// computed on first use for a file whose old end line lies in or at the close of an #if region.</item>
        /// <item><b>OldHasCustomAttributes</b>: the anchor entity's customAttributes is not empty (an attribute on the member's
        /// own line, which XsParser does not put into SourceCode).</item>
        /// <item><b>OldNamespacePopped</b> (Q26): an Entities Value diff, the old file has a Namespace without END
        /// (<b>OldNamespaceWithoutEnd</b>), and either the anchor is a Namespace and the field is span.* or blockTokens*, or the
        /// field is "namespace" and the anchor starts behind the BEGIN line of such a namespace (an entity in front of it is not
        /// affected by the pop), or the field is
        /// a span end field (span.stop, span.endLine, span.endColumn) and the anchor's old end line starts with END NAMESPACE.</item>
        /// <item><b>OnlyTriviaBeforeNextXmlDoc</b> (Q19, cause only): an Entities diff of a span end field; the next old
        /// entity has XML documentation, and the text between the anchor's span.stop and the next entity's span.start is only
        /// white space, line breaks, ";" continuation characters and comments (// and /// to the end of the line, /* */): the
        /// old end is the last code token before the next entity's doc block (XsParser.prg:173, 220-224), also when the line
        /// ends with a ";" continuation into a blank line.</item>
        /// <item><b>OldLastTypeToEof</b> (Q5, cause only): the anchor entity is a type of XsParser's types loop (as for
        /// OldEndsBeforeNextType), no later old entity has such a kind, it has no END block token, and its span.stop is at or
        /// after the offset of the last non-blank character of the source: XsParser.prg:410-415 extends the last type of the
        /// loop, when its range is still one line (a VOSTRUCT or UNION, or a type without END line), to the last token of the
        /// file. A type closed by an END line that happens to be the file's last token is not the quirk.</item>
        /// </list>
        /// #if regions: lines whose first non-blank text is the directive #if, #ifdef or #ifndef (open) or #endif (close),
        /// ignoring case, nested with a stack; an #endif without an open line is ignored.
        /// </summary>
        public bool Has(Fact fact, IdeDiff diff)
        {
            if (fact == Fact.ParentKeyDiffers && missingOrExtraEntityKeys == null)
            {
                throw new InvalidOperationException("OldFacts.Has(ParentKeyDiffers) needs the file's diffs: call UseFileDiffs first.");
            }
            if (diff == null)
            {
                return false;
            }
            if (fact == Fact.InsideIfRegion)
            {
                return ifRegions.Exists(r => r.Open < diff.Line && diff.Line < r.Close);
            }

            // the anchor
            int index = -1;
            IdeLocal local = null;
            IdeBlock block = null;
            switch (diff.Area)
            {
                case IdeArea.Entities:
                case IdeArea.Locals:
                    var entityKey = IdeLookup.EntityKeyOf(diff);
                    if (entityKey == null || !indexByKey.TryGetValue(entityKey, out index))
                    {
                        return false;
                    }
                    if (diff.Area == IdeArea.Locals)
                    {
                        local = IdeLookup.Local(file, diff.Key);
                    }
                    break;
                case IdeArea.Blocks:
                    block = IdeLookup.Block(file, diff.Key);
                    if (block == null)
                    {
                        return false;
                    }
                    break;
                default:
                    return false;
            }

            if (fact == Fact.OldSetCallBlock)
            {
                return block != null && IsSetCall(block);
            }
            if (index < 0)
            {
                return false;   // the remaining predicates need an entity
            }
            var e = entities[index];
            switch (fact)
            {
                case Fact.OldIsLastEntity:
                    return index == lastNonPseudo;
                case Fact.OldNextIsPseudo:
                    return index + 1 < entities.Count && IsPseudo(entities[index + 1]);
                case Fact.OldNextHasOtherParent:
                    return !string.IsNullOrEmpty(e.ParentPath) && index + 1 < entities.Count
                        && !string.Equals(e.ParentPath, entities[index + 1].ParentPath ?? "", StringComparison.Ordinal);
                case Fact.OldStopBeforeStart:
                    return e.Span != null && e.Span.Stop < e.Span.Start;
                case Fact.OldLocalUnnamed:
                    return local != null && string.IsNullOrEmpty(local.Name);
                case Fact.OldSetCallValueLocal:
                    return local != null && string.Equals(local.Name, "Value", StringComparison.OrdinalIgnoreCase) && e.Span != null
                        && setCallStarts.Exists(s => s >= e.Span.Start && s <= e.Span.Stop);
                case Fact.LineShiftIsPrefixNewlines:
                    return diff.Area == IdeArea.Locals && (diff.Field == "span.startLine" || diff.Field == "span.endLine")
                        && int.TryParse(diff.Old, NumberStyles.Integer, CultureInfo.InvariantCulture, out int oldLine)
                        && int.TryParse(diff.New, NumberStyles.Integer, CultureInfo.InvariantCulture, out int newLine)
                        && prefixShift[index] >= 1 && oldLine - newLine == prefixShift[index];
                case Fact.OldHasXmlDoc:
                    return !string.IsNullOrEmpty(e.XmlComments);
                case Fact.ParentKeyDiffers:
                    if (diff.Area == IdeArea.Locals)
                    {
                        return missingOrExtraEntityKeys.Contains(keys[index]);
                    }
                    return parent[index] >= 0 && missingOrExtraEntityKeys.Contains(keys[parent[index]]);
                case Fact.OldStartsWithAttribute:
                    return e.SourceCode != null && e.SourceCode.TrimStart().StartsWith("[", StringComparison.Ordinal);
                case Fact.ContainsIfRegion:
                    return e.Span != null && ifRegions.Exists(r => r.Open >= e.Span.StartLine + 1 && r.Open <= e.Span.EndLine + 1);
                case Fact.EnumMember:
                    return e.Kind == "EnumMember";
                case Fact.OldEndsBeforeNextType:
                    return EndsBeforeNextType(index);
                case Fact.OldNamespaceWithoutEnd:
                    return IsNamespaceWithoutEnd(e);
                case Fact.LineEndBeforeNextXmlDoc:
                    return diff.Area == IdeArea.Entities && (diff.Field == "span.stop" || diff.Field == "span.endColumn")
                        && index + 1 < entities.Count && !string.IsNullOrEmpty(entities[index + 1].XmlComments) && e.Span != null
                        && int.TryParse(diff.Old, NumberStyles.Integer, CultureInfo.InvariantCulture, out int oldValue)
                        && int.TryParse(diff.New, NumberStyles.Integer, CultureInfo.InvariantCulture, out int newValue)
                        && TriviaToLineEnd(e.Span.Stop) is int distance && newValue - oldValue == distance;
                case Fact.OldCustomAttributesWithTrivia:
                    return !string.IsNullOrWhiteSpace(e.CustomAttributes) && e.CustomAttributes.TrimStart()[0] != '[';
                case Fact.OldStopAtEof:
                    return StopAtEof(e);
                case Fact.OldStopPastParentEnd:
                    return StopPastParentEnd(index);
                case Fact.OldStopInExcludedCode:
                    return !HasLaterChild(index) && StopInExcludedCode(e);
                case Fact.OldHasCustomAttributes:
                    return !string.IsNullOrEmpty(e.CustomAttributes);
                case Fact.OldLastTypeToEof:
                    return IsLastTypeToEof(index);
                case Fact.OnlyTriviaBeforeNextXmlDoc:
                    return diff.Area == IdeArea.Entities && IsSpanEndField(diff.Field) && index + 1 < entities.Count
                        && !string.IsNullOrEmpty(entities[index + 1].XmlComments) && e.Span != null && entities[index + 1].Span != null
                        && OnlyTrivia(e.Span.Stop + 1, entities[index + 1].Span.Start);
                case Fact.OldNamespacePopped:
                    return diff.Area == IdeArea.Entities && diff.Rule == DiffRule.Value && diff.Field != null && hasNamespaceWithoutEnd
                        && ((e.Kind == "Namespace" && (diff.Field.StartsWith("span.", StringComparison.Ordinal) || diff.Field.StartsWith("blockTokens", StringComparison.Ordinal)))
                            || (diff.Field == "namespace" && e.Span != null && e.Span.StartLine > firstPoppedNamespaceLine)
                            || (IsSpanEndField(diff.Field) && e.Span != null && LineStartsWithEndNamespace(e.Span.EndLine)));
                default:
                    return false;
            }
        }

        private static bool IsSpanEndField(string field)
        {
            return field == "span.stop" || field == "span.endLine" || field == "span.endColumn";
        }

        private static bool IsNamespaceWithoutEnd(IdeEntity e)
        {
            return e.Kind == "Namespace" && e.BlockTokens != null
                && e.BlockTokens.Exists(t => t.Type == "BEGIN") && !e.BlockTokens.Exists(t => t.Type == "END");
        }

        /// <summary>See <see cref="Fact.OldLastTypeToEof"/>.</summary>
        private bool IsLastTypeToEof(int index)
        {
            var e = entities[index];
            if (e.Span == null || !TypeLoopKinds.Contains(e.Kind ?? "") || (e.BlockTokens != null && e.BlockTokens.Exists(t => t.Type == "END")))
            {
                return false;
            }
            for (int j = index + 1; j < entities.Count; j++)
            {
                if (TypeLoopKinds.Contains(entities[j].Kind ?? ""))
                {
                    return false;
                }
            }
            int lastNonBlank = source.TrimEnd().Length - 1;
            return lastNonBlank >= 0 && e.Span.Stop >= lastNonBlank;
        }

        /// <summary>See <see cref="Fact.OldStopAtEof"/>.</summary>
        private bool StopAtEof(IdeEntity e)
        {
            int lastNonBlank = source.TrimEnd().Length - 1;
            if (e.Span == null || lastNonBlank < 0 || e.Span.Stop < lastNonBlank)
            {
                return false;
            }
            var directive = LineDirective(LineOf(lastNonBlank));
            return directive != "#endregion" && directive != "#endif" && directive != "#include";
        }

        /// <summary>See <see cref="Fact.OldStopPastParentEnd"/>.</summary>
        private bool StopPastParentEnd(int index)
        {
            var e = entities[index];
            if (e.Span == null || parent[index] < 0)
            {
                return false;
            }
            IdeToken end = null;
            foreach (var t in entities[parent[index]].BlockTokens)
            {
                // an XPP class ends with the one token ENDCLASS (XsParser.ParseXppClass adds it as a block token)
                if (t.Type == "END" || t.Type == "ENDCLASS")
                {
                    end = t;
                }
            }
            if (end == null || end.Start < 0 || end.Start >= source.Length)
            {
                return false;
            }
            int p = lineStarts[LineOf(end.Start)];
            while (p < end.Start && (source[p] == ' ' || source[p] == '\t'))
            {
                p++;
            }
            // the member starts inside its type (a member declared behind END CLASS with a CLASS clause keeps that
            // class as its parentPath, and its end is past the END line by nature, not by Q4)
            return e.Span.Start < p && e.Span.Stop >= p;
        }

        /// <summary>
        /// The type form of Q20 (cause only): the anchor of the Entities diff is a type with old member entities
        /// behind it whose old end is excluded code in front of its first member (WinNT.prg <c>_winRTL_CRITICAL_SECTION</c>: an
        /// <c>#ifdef __VULCAN__</c> member line between the VOSTRUCT header and the active member). XsParser ends the header range at
        /// the last default-channel token in front of the member, the EOS of the excluded line; the new type covers its members, so
        /// the end of <see cref="Fact.OldStopInExcludedCode"/> (the entity's last active token in front of the excluded code) does
        /// not hold for it.
        /// </summary>
        public bool TypeHeaderEndsInExcludedCode(IdeDiff diff)
        {
            if (diff == null || diff.Area != IdeArea.Entities)
            {
                return false;
            }
            var key = IdeLookup.EntityKeyOf(diff);
            return key != null && indexByKey.TryGetValue(key, out int index) && HasLaterChild(index) && StopInExcludedCode(entities[index]);
        }

        /// <summary>The entity is a type and a later old entity has its path as parentPath (or lies below it).</summary>
        private bool HasLaterChild(int index)
        {
            var e = entities[index];
            if (!TypeKinds.Contains(e.Kind ?? ""))
            {
                return false;
            }
            var path = string.IsNullOrEmpty(e.ParentPath) ? e.Name ?? "" : e.ParentPath + "/" + e.Name;
            for (int j = index + 1; j < entities.Count; j++)
            {
                var parentPath = entities[j].ParentPath ?? "";
                if (parentPath == path || parentPath.StartsWith(path + "/", StringComparison.Ordinal))
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>See <see cref="Fact.OldStopInExcludedCode"/>.</summary>
        private bool StopInExcludedCode(IdeEntity e)
        {
            if (e.Span == null)
            {
                return false;
            }
            int end = e.Span.EndLine;
            // the text check first (no preprocessor run): the 1-based end line lies inside an #if region or is its close line
            if (end < 0 || end >= lineStarts.Count || !ifRegions.Exists(r => r.Open < end + 1 && end + 1 <= r.Close))
            {
                return false;
            }
            ScanPreprocessedLines();
            if (!excludedLines[end])
            {
                if (LineDirective(end) != "#endif")
                {
                    return false;
                }
                int above = end - 1;
                while (above >= 0 && IsBlankLine(above))
                {
                    above--;
                }
                if (above < 0 || !excludedLines[above])
                {
                    return false;
                }
            }
            // the last active line of the entity in front of the end line: everything between is excluded or trivia
            for (int line = end - 1; line >= e.Span.StartLine && line >= 0; line--)
            {
                if (activeLines[line])
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>
        /// The 0-based <paramref name="line"/> holds code that the preprocessor excludes (a non-blank character of a
        /// DisabledTextTrivia; see <see cref="Fact.OldStopInExcludedCode"/>). Runs the preprocessor on first use.
        /// </summary>
        public bool IsExcludedLine(int line)
        {
            if (line < 0 || line >= lineStarts.Count)
            {
                return false;
            }
            ScanPreprocessedLines();
            return excludedLines[line];
        }

        /// <summary>
        /// The preprocessor excludes code of the file and leaves no active token (a file entirely inside false #if regions; the
        /// (Global Scope) quirk Q20 of the cause rules). Runs the preprocessor on first use.
        /// </summary>
        public bool AllCodeExcluded()
        {
            ScanPreprocessedLines();
            return Array.IndexOf(activeLines, true) < 0 && Array.IndexOf(excludedLines, true) >= 0;
        }

        /// <summary>A token other than EOS and the end of file is active in the file (the preprocessor runs on first use).</summary>
        public bool HasActiveCode()
        {
            ScanPreprocessedLines();
            return Array.IndexOf(activeLines, true) >= 0;
        }

        /// <summary>
        /// Fills <see cref="excludedLines"/> and <see cref="activeLines"/> from the preprocessor as XsParser runs it
        /// (XsIdeAdapter.PreprocessedText: the new parser's IDE-mode lexing with the old file's dialect, the standard header, the
        /// file's #include files and #defines): a line is excluded when a non-blank character of a DisabledTextTrivia lies on it,
        /// and active when a token other than EOS and the end of file starts on it. When the preprocessor failed nothing is
        /// excluded or active.
        /// </summary>
        private void ScanPreprocessedLines()
        {
            if (excludedLines != null)
            {
                return;
            }
            var excluded = new bool[lineStarts.Count];
            var active = new bool[lineStarts.Count];
            var disabled = new List<(int Start, int Length)>();
            var activeStarts = new List<int>();
            var dialect = XsIdeAdapter.CanonicalDialect(file.Dialect);
            // the FoxPro corpus files: the parse options of their project, as the old and the new side get them
            XsIdeAdapter.PreprocessedText(source, dialect, sourcePath, disabled, activeStarts,
                string.IsNullOrEmpty(sourcePath) ? null : XSharp.Syntax.Shared.CorpusFiles.OptionValuesFor(sourcePath));
            foreach (var start in activeStarts)
            {
                active[LineOf(start)] = true;
            }
            foreach (var (start, length) in disabled)
            {
                int end = Math.Min(start + length, source.Length);
                for (int p = Math.Max(start, 0); p < end; p++)
                {
                    if (!char.IsWhiteSpace(source[p]))
                    {
                        int line = LineOf(p);
                        excluded[line] = true;
                        // the rest of this line is decided
                        p = (line + 1 < lineStarts.Count ? lineStarts[line + 1] : source.Length) - 1;
                    }
                }
            }
            activeLines = active;
            excludedLines = excluded;
        }

        /// <summary>The 0-based line of the source offset <paramref name="offset"/> (the last line for an offset at or past the end).</summary>
        private int LineOf(int offset)
        {
            int lo = 0, hi = lineStarts.Count - 1;
            while (lo < hi)
            {
                int mid = lo + (hi - lo + 1) / 2;
                if (lineStarts[mid] <= offset)
                {
                    lo = mid;
                }
                else
                {
                    hi = mid - 1;
                }
            }
            return lo;
        }

        /// <summary>The directive word of the 0-based line (see <see cref="Directive"/>); null for a line outside the source.</summary>
        private string LineDirective(int line)
        {
            if (line < 0 || line >= lineStarts.Count)
            {
                return null;
            }
            return Directive(lineStarts[line], line + 1 < lineStarts.Count ? lineStarts[line + 1] : source.Length);
        }

        /// <summary>The 0-based line holds only blanks (and its line break).</summary>
        private bool IsBlankLine(int line)
        {
            var text = LineText(line);
            return text != null && text.Trim().Length == 0;
        }

        /// <summary>See <see cref="Fact.OldEndsBeforeNextType"/>.</summary>
        private bool EndsBeforeNextType(int index)
        {
            var e = entities[index];
            if (e.Span == null || !TypeLoopKinds.Contains(e.Kind ?? ""))
            {
                return false;
            }
            for (int j = index + 1; j < entities.Count; j++)
            {
                var next = entities[j];
                if (TypeLoopKinds.Contains(next.Kind ?? ""))
                {
                    return next.Span != null && e.Span.Stop == next.Span.Start - 1 && e.Span.EndColumn == 0
                        && e.Span.EndLine == next.Span.StartLine - 1;
                }
            }
            return false;
        }

        /// <summary>
        /// The distance from offset <paramref name="stop"/> to the last character of the line break that ends its line, when
        /// the text after stop on that line is only blanks and comments; null otherwise (other text, an unclosed /* comment on
        /// the line, or no line break before the end of the file).
        /// </summary>
        private int? TriviaToLineEnd(int stop)
        {
            int p = stop + 1;
            if (p < 0)
            {
                return null;
            }
            while (p < source.Length)
            {
                char c = source[p];
                if (c == ' ' || c == '\t')
                {
                    p++;
                }
                else if (c == '/' && p + 1 < source.Length && source[p + 1] == '/')
                {
                    while (p < source.Length && source[p] != '\r' && source[p] != '\n')
                    {
                        p++;
                    }
                }
                else if (c == '/' && p + 1 < source.Length && source[p + 1] == '*')
                {
                    int close = p + 2;
                    while (close + 1 < source.Length && !(source[close] == '*' && source[close + 1] == '/') && source[close] != '\r' && source[close] != '\n')
                    {
                        close++;
                    }
                    if (close + 1 >= source.Length || source[close] != '*')
                    {
                        return null;
                    }
                    p = close + 2;
                }
                else if (c == '\r')
                {
                    int last = p + 1 < source.Length && source[p + 1] == '\n' ? p + 1 : p;
                    return last - stop;
                }
                else if (c == '\n')
                {
                    return p - stop;
                }
                else
                {
                    return null;
                }
            }
            return null;
        }

        /// <summary>
        /// The text in [from, to) is only white space, line breaks, ";" and comments (// to the end of the line, /* */); false
        /// for an empty or invalid range.
        /// </summary>
        private bool OnlyTrivia(int from, int to)
        {
            if (from < 0 || to > source.Length || from >= to)
            {
                return false;
            }
            int p = from;
            while (p < to)
            {
                char c = source[p];
                if (c == ' ' || c == '\t' || c == '\r' || c == '\n' || c == ';')
                {
                    p++;
                }
                else if (c == '/' && p + 1 < to && source[p + 1] == '/')
                {
                    while (p < to && source[p] != '\r' && source[p] != '\n')
                    {
                        p++;
                    }
                }
                else if (c == '/' && p + 1 < to && source[p + 1] == '*')
                {
                    int close = source.IndexOf("*/", p + 2, StringComparison.Ordinal);
                    if (close < 0 || close + 2 > to)
                    {
                        return false;
                    }
                    p = close + 2;
                }
                else
                {
                    return false;
                }
            }
            return true;
        }

        /// <summary>The 0-based line's first non-blank text is END followed by blanks and NAMESPACE (ignoring case).</summary>
        private bool LineStartsWithEndNamespace(int line)
        {
            if (line < 0 || line >= lineStarts.Count)
            {
                return false;
            }
            int p = lineStarts[line];
            while (p < source.Length && (source[p] == ' ' || source[p] == '\t'))
            {
                p++;
            }
            if (p + 3 > source.Length || string.Compare(source, p, "END", 0, 3, StringComparison.OrdinalIgnoreCase) != 0)
            {
                return false;
            }
            p += 3;
            int blanks = p;
            while (p < source.Length && (source[p] == ' ' || source[p] == '\t'))
            {
                p++;
            }
            return p > blanks && p + 9 <= source.Length && string.Compare(source, p, "NAMESPACE", 0, 9, StringComparison.OrdinalIgnoreCase) == 0;
        }

        private static bool IsPseudo(IdeEntity e)
        {
            return PseudoKinds.Contains(e.Kind ?? "");
        }

        /// <summary>A pseudo kind or Attribute (Kind.IsPPSymbol): a directive or attribute line, no code entity (Q116 looks past them).</summary>
        internal static bool IsPseudoKind(string? kind) => PrefixKinds.Contains(kind ?? "");

        /// <summary>See <see cref="PrefixLineShift"/>.</summary>
        private void ComputePrefixShifts()
        {
            int n = entities.Count;
            // cumulative PP/attribute line breaks up to and including j, and the running maximum of the start lines: the
            // first entity whose start line is at or after a line L is the first j whose running maximum is at or after L
            var cumulative = new int[n];
            var maxStart = new int[n];
            int sum = 0;
            int max = int.MinValue;
            for (int j = 0; j < n; j++)
            {
                var e = entities[j];
                if (PrefixKinds.Contains(e.Kind ?? ""))
                {
                    sum += LineBreaks(e.SourceCode);
                }
                cumulative[j] = sum;
                max = Math.Max(max, e.Span != null ? e.Span.StartLine : int.MinValue);
                maxStart[j] = max;
            }
            for (int i = 0; i < n; i++)
            {
                var member = entities[i];
                int shift = 0;
                if (member.Span != null)
                {
                    int stop = FirstAtOrAfter(maxStart, member.Span.StartLine);
                    shift = cumulative[stop < 0 ? n - 1 : stop];
                }
                if (parent[i] >= 0 && entities[parent[i]].Kind == "Class")
                {
                    shift += LineBreaks(entities[parent[i]].SourceCode);
                }
                prefixShift[i] = shift;
            }
        }

        /// <summary>The first index whose value is at or after line in a non-decreasing array; -1 when none.</summary>
        private static int FirstAtOrAfter(int[] nonDecreasing, int line)
        {
            int lo = 0, hi = nonDecreasing.Length - 1, found = -1;
            while (lo <= hi)
            {
                int mid = lo + (hi - lo) / 2;
                if (nonDecreasing[mid] >= line)
                {
                    found = mid;
                    hi = mid - 1;
                }
                else
                {
                    lo = mid + 1;
                }
            }
            return found;
        }

        /// <summary>Line breaks in s: CRLF, CR or LF each count once.</summary>
        private static int LineBreaks(string s)
        {
            if (string.IsNullOrEmpty(s)) return 0;
            int count = 0;
            for (int i = 0; i < s.Length; i++)
            {
                if (s[i] == '\n' || (s[i] == '\r' && (i + 1 >= s.Length || s[i + 1] != '\n')))
                {
                    count++;
                }
            }
            return count;
        }

        private void ScanIfRegions()
        {
            var open = new Stack<int>();
            int line = 1;
            int pos = 0;
            while (true)
            {
                int end = pos;
                while (end < source.Length && source[end] != '\r' && source[end] != '\n')
                {
                    end++;
                }
                switch (Directive(pos, end))
                {
                    case "#if":
                    case "#ifdef":
                    case "#ifndef":
                        open.Push(line);
                        break;
                    case "#endif":
                        if (open.Count > 0)
                        {
                            ifRegions.Add((open.Pop(), line));
                        }
                        break;
                }
                if (end >= source.Length)
                {
                    break;
                }
                pos = end + (source[end] == '\r' && end + 1 < source.Length && source[end + 1] == '\n' ? 2 : 1);
                line++;
            }
            while (open.Count > 0)
            {
                ifRegions.Add((open.Pop(), int.MaxValue));
            }
        }

        /// <summary>The lower-cased directive word ("#" and the letters after it) that starts the line's first non-blank text; null if none.</summary>
        private string Directive(int start, int end)
        {
            int p = start;
            while (p < end && (source[p] == ' ' || source[p] == '\t'))
            {
                p++;
            }
            if (p >= end || source[p] != '#')
            {
                return null;
            }
            int q = p + 1;
            while (q < end && char.IsLetter(source[q]))
            {
                q++;
            }
            return source.Substring(p, q - p).ToLowerInvariant();
        }

        private bool IsSetCall(IdeBlock b)
        {
            if (b == null || b.Token == null || !string.Equals(b.Keyword, "SET", StringComparison.OrdinalIgnoreCase))
            {
                return false;
            }
            int p = b.Token.Start + 3;
            while (p >= 0 && p < source.Length && (source[p] == ' ' || source[p] == '\t'))
            {
                p++;
            }
            return p >= 0 && p < source.Length && source[p] == '(';
        }
    }
}
