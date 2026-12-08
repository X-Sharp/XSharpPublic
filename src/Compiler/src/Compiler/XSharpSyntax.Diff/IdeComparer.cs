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
    /// <summary>
    /// Compares the old-parser model with the new-parser model of one file (spec 4.2-4.4). Entities match by
    /// IdeKeys.EntityKey, blocks by Token.Start, locals by (entity key, Name, occurrence). Strings compare with null == "".
    /// </summary>
    public static class IdeComparer
    {
        public static IReadOnlyList<IdeDiff> Compare(IdeFile oldFile, IdeFile newFile, Allowlist allowlist, IdeArea areas = IdeArea.All, Lazy<OldFacts> facts = null)
        {
            return new Run(oldFile, newFile, allowlist ?? Allowlist.Empty, areas, facts).Execute();
        }

        private sealed class Run
        {
            private readonly IdeFile o, n;
            private readonly Allowlist allowlist;
            private readonly IdeArea areas;
            private readonly string file;
            private readonly List<IdeDiff> diffs = new List<IdeDiff>();

            // context of the element being compared
            private IdeArea area;
            private string key;
            private int line;
            private List<int[]> ranges;

            private readonly Lazy<OldFacts> facts;

            public Run(IdeFile o, IdeFile n, Allowlist allowlist, IdeArea areas, Lazy<OldFacts> facts)
            {
                this.o = o; this.n = n; this.allowlist = allowlist; this.areas = areas; this.facts = facts;
                file = string.IsNullOrEmpty(o.Path) ? n.Path : o.Path;
            }

            public IReadOnlyList<IdeDiff> Execute()
            {
                if (o.Crash != null || n.Crash != null)
                {
                    return new[]
                    {
                        new IdeDiff { File = file, Area = IdeArea.All, Category = DiffCategory.Crash, Rule = DiffRule.Value, Field = "crash", Old = o.Crash, New = n.Crash }
                    };
                }
                if ((areas & IdeArea.Entities) != 0) CompareEntities();
                if ((areas & IdeArea.Blocks) != 0) CompareBlocks();
                if ((areas & IdeArea.Locals) != 0) CompareLocals();
                foreach (var d in diffs) Classify(d, rangesOf[d]);
                return diffs;
            }

            // diff -> the source ranges used for the unsupported-overlap test
            private readonly Dictionary<IdeDiff, List<int[]>> rangesOf = new Dictionary<IdeDiff, List<int[]>>();
            // diff -> the unsupported regions that do not count for it (entity diffs only); null: none
            private readonly Dictionary<IdeDiff, Func<IdeUnsupported, bool>> ignoredOf = new Dictionary<IdeDiff, Func<IdeUnsupported, bool>>();
            private Func<IdeUnsupported, bool> ignored;

            private void Begin(IdeArea a, string k, int l, List<int[]> r)
            {
                area = a; key = k; line = l; ranges = r; ignored = null;
            }

            /// <summary>
            /// An entity diff is not unsupported because of a region that lies entirely within the span of a
            /// different entity of the same side (a skipped statement inside a method does not hide the class's own diffs).
            /// Entities whose span encloses <paramref name="self"/> (its class, a namespace) do not count as different here,
            /// otherwise every region inside a member would be ignored for the member itself.
            /// </summary>
            private static Func<IdeUnsupported, bool> InsideOtherEntity(List<IdeEntity> side, IdeEntity self)
            {
                var s = self.Span;
                if (s == null)
                {
                    return null;
                }
                var others = side.Where(e => !ReferenceEquals(e, self) && e.Span != null && !(e.Span.Start <= s.Start && s.Stop <= e.Span.Stop)).Select(e => e.Span).ToList();
                return u => others.Any(e => e.Start <= u.Start && u.Stop <= e.Stop);
            }

            private void Emit(DiffRule rule, string field, string oldV, string newV)
            {
                var d = new IdeDiff { File = file, Area = area, Category = DiffCategory.Mismatch, Rule = rule, Key = key, Field = field, Old = oldV, New = newV, Line = line };
                diffs.Add(d);
                rangesOf[d] = ranges;
                if (ignored != null) ignoredOf[d] = ignored;
            }

            private void Classify(IdeDiff d, List<int[]> r)
            {
                Func<IdeUnsupported, bool> skip;
                ignoredOf.TryGetValue(d, out skip);
                foreach (var u in n.Unsupported)
                {
                    if (skip != null && skip(u)) continue;
                    foreach (var rg in r)
                    {
                        if (rg[0] <= u.Stop && rg[1] >= u.Start)
                        {
                            d.Category = DiffCategory.Unsupported;
                            d.Construct = u.Construct;
                            return;
                        }
                    }
                }
                var idx = allowlist.Match(d, facts);
                if (idx.HasValue)
                {
                    d.Category = DiffCategory.Allowlisted;
                    d.AllowlistIndex = idx;
                    d.Frozen = allowlist.HasWhen(idx.Value);
                }
            }

            // ---- primitive comparers ----

            private static string Num(int v) { return v.ToString(CultureInfo.InvariantCulture); }
            private static string Bool(bool v) { return v ? "true" : "false"; }

            private void S(string field, string a, string b)
            {
                if (string.IsNullOrEmpty(a) && string.IsNullOrEmpty(b)) return;
                if (string.Equals(a, b, StringComparison.Ordinal)) return;
                Emit(DiffRule.Value, field, a, b);
            }

            private void I(string field, int a, int b)
            {
                if (a != b) Emit(DiffRule.Value, field, Num(a), Num(b));
            }

            private void B(string field, bool a, bool b)
            {
                if (a != b) Emit(DiffRule.Value, field, Bool(a), Bool(b));
            }

            private void L(string field, List<string> a, List<string> b)
            {
                var x = a ?? new List<string>();
                var y = b ?? new List<string>();
                if (x.SequenceEqual(y, StringComparer.Ordinal)) return;
                Emit(DiffRule.Value, field, string.Join(", ", x), string.Join(", ", y));
            }

            private void Span(string field, IdeSpan a, IdeSpan b)
            {
                if (a == null && b == null) return;
                if (a == null || b == null)
                {
                    Emit(DiffRule.Value, field, a == null ? null : Num(a.Start) + ".." + Num(a.Stop), b == null ? null : Num(b.Start) + ".." + Num(b.Stop));
                    return;
                }
                I(field + ".startLine", a.StartLine, b.StartLine);
                I(field + ".startColumn", a.StartColumn, b.StartColumn);
                I(field + ".endLine", a.EndLine, b.EndLine);
                I(field + ".endColumn", a.EndColumn, b.EndColumn);
                I(field + ".start", a.Start, b.Start);
                I(field + ".stop", a.Stop, b.Stop);
            }

            private void Token(string field, IdeToken a, IdeToken b)
            {
                if (a == null && b == null) return;
                if (a == null || b == null)
                {
                    Emit(DiffRule.Value, field, a == null ? null : a.Type + "@" + Num(a.Start), b == null ? null : b.Type + "@" + Num(b.Start));
                    return;
                }
                S(field + ".type", a.Type, b.Type);
                I(field + ".start", a.Start, b.Start);
                I(field + ".line", a.Line, b.Line);
            }

            // ---- entities ----

            private static List<KeyValuePair<string, IdeEntity>> Keyed(List<IdeEntity> entities)
            {
                var counts = new Dictionary<string, int>(StringComparer.Ordinal);
                var result = new List<KeyValuePair<string, IdeEntity>>();
                foreach (var e in entities)
                {
                    var prefix = IdeKeys.EntityKey(e, 0);
                    prefix = prefix.Substring(0, prefix.Length - 1);   // up to and including the last '|'
                    int occ;
                    counts.TryGetValue(prefix, out occ);
                    counts[prefix] = occ + 1;
                    result.Add(new KeyValuePair<string, IdeEntity>(IdeKeys.EntityKey(e, occ), e));
                }
                return result;
            }

            private static int LineOf(IdeSpan s) { return s == null ? 0 : s.StartLine + 1; }

            private static List<int[]> RangeOf(IdeSpan s)
            {
                var r = new List<int[]>();
                if (s != null) r.Add(new[] { s.Start, s.Stop });
                return r;
            }

            private void CompareEntities()
            {
                var ko = Keyed(o.Entities);
                var kn = Keyed(n.Entities);
                var newByKey = new Dictionary<string, IdeEntity>(StringComparer.Ordinal);
                foreach (var p in kn) newByKey[p.Key] = p.Value;
                var oldKeys = new HashSet<string>(ko.Select(p => p.Key), StringComparer.Ordinal);

                foreach (var p in ko)
                {
                    IdeEntity ne;
                    if (!newByKey.TryGetValue(p.Key, out ne))
                    {
                        Begin(IdeArea.Entities, p.Key, LineOf(p.Value.Span), RangeOf(p.Value.Span));
                        ignored = InsideOtherEntity(o.Entities, p.Value);
                        Emit(DiffRule.MissingInNew, null, null, null);
                        continue;
                    }
                    var oe = p.Value;
                    var sp = oe.Span ?? ne.Span;
                    Begin(IdeArea.Entities, p.Key, LineOf(sp), RangeOf(sp));
                    ignored = oe.Span != null ? InsideOtherEntity(o.Entities, oe) : InsideOtherEntity(n.Entities, ne);
                    CompareEntity(oe, ne);
                }
                foreach (var p in kn)
                {
                    if (oldKeys.Contains(p.Key)) continue;
                    Begin(IdeArea.Entities, p.Key, LineOf(p.Value.Span), RangeOf(p.Value.Span));
                    ignored = InsideOtherEntity(n.Entities, p.Value);
                    Emit(DiffRule.ExtraInNew, null, null, null);
                }
            }

            private void CompareEntity(IdeEntity a, IdeEntity b)
            {
                S("kind", a.Kind, b.Kind);
                S("name", a.Name, b.Name);
                S("parentPath", a.ParentPath, b.ParentPath);
                S("namespace", a.Namespace, b.Namespace);
                L("modifiers", a.Modifiers, b.Modifiers);
                S("typeName", a.TypeName, b.TypeName);
                S("baseTypeName", a.BaseTypeName, b.BaseTypeName);
                L("interfaces", a.Interfaces, b.Interfaces);
                L("typeParameters", a.TypeParameters, b.TypeParameters);
                L("constraints", a.Constraints, b.Constraints);
                S("callingConvention", a.CallingConvention, b.CallingConvention);
                B("isExtension", a.IsExtension, b.IsExtension);
                B("isPartial", a.IsPartial, b.IsPartial);
                S("classType", a.ClassType, b.ClassType);
                S("subType", a.SubType, b.SubType);
                S("value", a.Value, b.Value);
                CompareParameters(a.Parameters ?? new List<IdeParameter>(), b.Parameters ?? new List<IdeParameter>());
                S("customAttributes", a.CustomAttributes, b.CustomAttributes);
                B("singleLine", a.SingleLine, b.SingleLine);
                S("xmlComments", a.XmlComments, b.XmlComments);
                I("startOfXmlComments", a.StartOfXmlComments, b.StartOfXmlComments);
                S("sourceCode", a.SourceCode, b.SourceCode);
                CompareBlockTokens(a.BlockTokens ?? new List<IdeToken>(), b.BlockTokens ?? new List<IdeToken>());
                Span("span", a.Span, b.Span);
            }

            private void CompareParameters(List<IdeParameter> a, List<IdeParameter> b)
            {
                int common = Math.Min(a.Count, b.Count);
                for (int i = 0; i < common; i++)
                {
                    var f = "parameters[" + Num(i) + "]";
                    S(f + ".name", a[i].Name, b[i].Name);
                    S(f + ".typeName", a[i].TypeName, b[i].TypeName);
                    S(f + ".paramKind", a[i].ParamKind, b[i].ParamKind);
                    S(f + ".defaultValue", a[i].DefaultValue, b[i].DefaultValue);
                    Span(f + ".span", a[i].Span, b[i].Span);
                }
                for (int i = common; i < a.Count; i++) Emit(DiffRule.Value, "parameters[" + Num(i) + "]", a[i].Name ?? "", null);
                for (int i = common; i < b.Count; i++) Emit(DiffRule.Value, "parameters[" + Num(i) + "]", null, b[i].Name ?? "");
            }

            private void CompareBlockTokens(List<IdeToken> a, List<IdeToken> b)
            {
                int common = Math.Min(a.Count, b.Count);
                for (int i = 0; i < common; i++) Token("blockTokens[" + Num(i) + "]", a[i], b[i]);
                for (int i = common; i < a.Count; i++) Emit(DiffRule.Value, "blockTokens[" + Num(i) + "]", a[i].Type + "@" + Num(a[i].Start), null);
                for (int i = common; i < b.Count; i++) Emit(DiffRule.Value, "blockTokens[" + Num(i) + "]", null, b[i].Type + "@" + Num(b[i].Start));
            }

            // ---- blocks ----

            private static int StartOf(IdeBlock b) { return b.Token == null ? -1 : b.Token.Start; }

            // Key: "block|<start>"; the 2nd and later blocks with the same start get "|<occurrence>" appended.
            private static string BlockKey(IdeBlock b, int occ) { return "block|" + Num(StartOf(b)) + (occ == 0 ? "" : "|" + Num(occ)); }

            // One interval from the opening token to the last child token.
            private static List<int[]> BlockRanges(IdeBlock b)
            {
                var r = new List<int[]>();
                if (b.Token == null) return r;
                int stop = b.Token.Start;
                var last = b.Children == null ? null : b.Children.LastOrDefault(c => c.Token != null);
                if (last != null) stop = Math.Max(stop, last.Token.Start);
                r.Add(new[] { b.Token.Start, stop });
                return r;
            }

            private static int BlockLine(IdeBlock b) { return b.Token == null ? 0 : b.Token.Line + 1; }

            private static List<KeyValuePair<string, IdeBlock>> KeyedBlocks(List<IdeBlock> blocks)
            {
                var counts = new Dictionary<int, int>();
                var r = new List<KeyValuePair<string, IdeBlock>>();
                foreach (var b in blocks)
                {
                    int s = StartOf(b), occ;
                    counts.TryGetValue(s, out occ);
                    counts[s] = occ + 1;
                    r.Add(new KeyValuePair<string, IdeBlock>(BlockKey(b, occ), b));
                }
                return r;
            }

            private void CompareBlocks()
            {
                var ko = KeyedBlocks(o.Blocks);
                var kn = KeyedBlocks(n.Blocks);
                var newBy = new Dictionary<string, IdeBlock>(StringComparer.Ordinal);
                foreach (var p in kn) newBy[p.Key] = p.Value;
                var oldKeys = new HashSet<string>(ko.Select(p => p.Key), StringComparer.Ordinal);
                foreach (var p in ko)
                {
                    IdeBlock nb;
                    Begin(IdeArea.Blocks, p.Key, BlockLine(p.Value), BlockRanges(p.Value));
                    if (!newBy.TryGetValue(p.Key, out nb))
                    {
                        Emit(DiffRule.MissingInNew, null, null, null);
                        continue;
                    }
                    CompareBlock(p.Value, nb);
                }
                foreach (var p in kn)
                {
                    if (oldKeys.Contains(p.Key)) continue;
                    Begin(IdeArea.Blocks, p.Key, BlockLine(p.Value), BlockRanges(p.Value));
                    Emit(DiffRule.ExtraInNew, null, null, null);
                }
            }

            private void CompareBlock(IdeBlock a, IdeBlock b)
            {
                S("keyword", a.Keyword, b.Keyword);
                Token("token", a.Token, b.Token);
                var ca = a.Children ?? new List<IdeBlockChild>();
                var cb = b.Children ?? new List<IdeBlockChild>();
                int common = Math.Min(ca.Count, cb.Count);
                for (int i = 0; i < common; i++)
                {
                    var f = "children[" + Num(i) + "]";
                    S(f + ".keyword", ca[i].Keyword, cb[i].Keyword);
                    Token(f + ".token", ca[i].Token, cb[i].Token);
                }
                for (int i = common; i < ca.Count; i++) Emit(DiffRule.Value, "children[" + Num(i) + "]", ca[i].Keyword ?? "", null);
                for (int i = common; i < cb.Count; i++) Emit(DiffRule.Value, "children[" + Num(i) + "]", null, cb[i].Keyword ?? "");
                B("closed", a.Closed, b.Closed);
                B("canJump", a.CanJump, b.CanJump);
            }

            // ---- locals ----

            private static List<KeyValuePair<string, IdeLocal>> NamedLocals(List<IdeLocal> locals)
            {
                var counts = new Dictionary<string, int>(StringComparer.Ordinal);
                var r = new List<KeyValuePair<string, IdeLocal>>();
                foreach (var l in locals ?? new List<IdeLocal>())
                {
                    var name = l.Name ?? "";
                    int occ;
                    counts.TryGetValue(name, out occ);
                    counts[name] = occ + 1;
                    r.Add(new KeyValuePair<string, IdeLocal>("|local|" + name + "|" + Num(occ), l));
                }
                return r;
            }

            private void CompareLocals()
            {
                var keys = new SortedSet<string>(StringComparer.Ordinal);
                foreach (var k in o.LocalsByEntity.Keys) keys.Add(k);
                foreach (var k in n.LocalsByEntity.Keys) keys.Add(k);
                foreach (var ek in keys)
                {
                    List<IdeLocal> lo, ln;
                    o.LocalsByEntity.TryGetValue(ek, out lo);
                    n.LocalsByEntity.TryGetValue(ek, out ln);
                    var no = NamedLocals(lo);
                    var nn = NamedLocals(ln);
                    var newBy = new Dictionary<string, IdeLocal>(StringComparer.Ordinal);
                    foreach (var p in nn) newBy[p.Key] = p.Value;
                    var oldBy = new HashSet<string>(no.Select(p => p.Key), StringComparer.Ordinal);
                    foreach (var p in no)
                    {
                        IdeLocal nl;
                        if (!newBy.TryGetValue(p.Key, out nl))
                        {
                            Begin(IdeArea.Locals, ek + p.Key, LineOf(p.Value.Span), RangeOf(p.Value.Span));
                            Emit(DiffRule.MissingInNew, null, null, null);
                            continue;
                        }
                        var sp = p.Value.Span ?? nl.Span;
                        Begin(IdeArea.Locals, ek + p.Key, LineOf(sp), RangeOf(sp));
                        var a = p.Value;
                        S("name", a.Name, nl.Name);
                        S("typeName", a.TypeName, nl.TypeName);
                        S("localKind", a.LocalKind, nl.LocalKind);
                        B("isArray", a.IsArray, nl.IsArray);
                        S("expression", a.Expression, nl.Expression);
                        Span("span", a.Span, nl.Span);
                    }
                    foreach (var p in nn)
                    {
                        if (oldBy.Contains(p.Key)) continue;
                        Begin(IdeArea.Locals, ek + p.Key, LineOf(p.Value.Span), RangeOf(p.Value.Span));
                        Emit(DiffRule.ExtraInNew, null, null, null);
                    }
                }
            }
        }
    }
}
