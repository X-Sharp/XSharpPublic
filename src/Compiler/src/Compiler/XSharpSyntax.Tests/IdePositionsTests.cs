#nullable disable
using System;
using System.Collections;
using System.Collections.Generic;
using System.Linq;
using System.Reflection;
using System.Text.Json;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    // IdePositions: shifted deep copies of the outline model.
    public class IdePositionsTests
    {
        private const int DOffset = 7;
        private const int DLine = 3;

        private static readonly Type[] ModelTypes =
        {
            typeof(IdeSpan), typeof(IdeToken), typeof(IdeParameter), typeof(IdeEntity),
            typeof(IdeBlock), typeof(IdeBlockChild), typeof(IdeUnsupported), typeof(IdeComment)
        };

        private static IEnumerable<PropertyInfo> IntProperties(Type t) =>
            t.GetProperties(BindingFlags.Public | BindingFlags.Instance).Where(p => p.PropertyType == typeof(int));

        private static IEnumerable<PropertyInfo> AllSettable(Type t) =>
            t.GetProperties(BindingFlags.Public | BindingFlags.Instance).Where(p => p.GetSetMethod(true) != null);

        [Fact]
        public void Shift_CoversEveryPositionProperty()
        {
            foreach (var type in ModelTypes)
            {
                foreach (var p in IntProperties(type))
                {
                    int hits = (IdePositions.OffsetProperties.Contains(p.Name) ? 1 : 0)
                        + (IdePositions.LineProperties.Contains(p.Name) ? 1 : 0)
                        + (IdePositions.NotPositions.Contains(p.Name) ? 1 : 0);
                    Assert.True(hits == 1, type.Name + "." + p.Name + " is in " + hits + " of the three lists, expected exactly one");
                }
            }
        }

        [Fact]
        public void Shift_ListsNamesOnlyOfRealIntProperties()
        {
            var names = new HashSet<string>(ModelTypes.SelectMany(IntProperties).Select(p => p.Name));
            foreach (var n in IdePositions.OffsetProperties.Concat(IdePositions.LineProperties).Concat(IdePositions.NotPositions))
            {
                Assert.Contains(n, names);
            }
        }

        [Fact]
        public void Shift_MovesEveryPosition()
        {
            int checkedOffsets = 0, checkedLines = 0;
            foreach (var (name, build, shift) in Cases())
            {
                var counter = 100;
                var input = build(ref counter);
                var output = shift(input);
                Compare(input, output, name, ref checkedOffsets, ref checkedLines);
            }
            Assert.True(checkedOffsets > 0 && checkedLines > 0);
        }

        [Fact]
        public void Shift_DoesNotChangeInput()
        {
            foreach (var (name, build, shift) in Cases())
            {
                var counter = 100;
                var input = build(ref counter);
                var before = JsonSerializer.Serialize(input, input.GetType());
                shift(input);
                Assert.True(before == JsonSerializer.Serialize(input, input.GetType()), name + " was changed by the shift");
            }
        }

        [Fact]
        public void Shift_ZeroDelta_IsEqualButNotSame()
        {
            var counter = 100;
            var e = (IdeEntity)Fill(typeof(IdeEntity), ref counter, true);
            var copy = IdePositions.Shifted(e, 0, 0);
            Assert.NotSame(e, copy);
            Assert.Equal(JsonSerializer.Serialize(e), JsonSerializer.Serialize(copy));
        }

        [Fact]
        public void Shift_EntityWithoutXmlComments_KeepsTheZeroSentinel()
        {
            // EntityBuilder leaves StartOfXmlComments at 0 when there is no doc comment; that is "none", not line 0
            var e = new IdeEntity { Kind = "Method", Name = "M", StartOfXmlComments = 0, Span = new IdeSpan { StartLine = 5, EndLine = 6, Start = 40, Stop = 80 } };
            var copy = IdePositions.Shifted(e, DOffset, DLine);
            Assert.Equal(0, copy.StartOfXmlComments);
            Assert.Equal(8, copy.Span.StartLine);
            Assert.Equal(47, copy.Span.Start);
        }

        /// <summary>
        /// A node without tokens (a recovered parameter of missing tokens only) has the span of a default SyntaxToken: offset 0, stop
        /// -1, line 0. That is no position in the member and stays (found by the random edits, C207.prg, C348.prg).
        /// </summary>
        [Fact]
        public void Shift_DefaultTokenPositions_Kept()
        {
            var e = new IdeEntity { Kind = "Method", Name = "M", Span = new IdeSpan { StartLine = 5, EndLine = 6, Start = 40, Stop = 80 } };
            e.Parameters.Add(new IdeParameter { Name = "p", Span = new IdeSpan { StartLine = 0, StartColumn = 0, EndLine = 0, EndColumn = 0, Start = 0, Stop = -1 } });
            e.BlockTokens.Add(new IdeToken { Type = "ID", Start = 0, Line = 0 });
            var copy = IdePositions.Shifted(e, DOffset, DLine);
            Assert.Equal(47, copy.Span.Start);
            var span = copy.Parameters[0].Span;
            Assert.Equal((0, 0, 0, -1), (span.StartLine, span.EndLine, span.Start, span.Stop));
            Assert.Equal((0, 0), (copy.BlockTokens[0].Start, copy.BlockTokens[0].Line));
            var unsupported = IdePositions.Shifted(new IdeUnsupported { Start = 0, Stop = -1 }, DOffset);
            Assert.Equal((0, -1), (unsupported.Start, unsupported.Stop));
        }

        [Fact]
        public void Shift_NullIsNull()
        {
            Assert.Null(IdePositions.Shifted((IdeEntity)null, 1, 1));
            Assert.Null(IdePositions.Shifted((PseudoEntity)null, 1, 1));
            Assert.Null(IdePositions.Shifted((IdeBlock)null, 1, 1));
            Assert.Null(IdePositions.Shifted((IdeSpan)null, 1, 1));
            Assert.Null(IdePositions.Shifted((IdeToken)null, 1, 1));
        }

        private static IEnumerable<(string, BuildFunc, Func<object, object>)> Cases()
        {
            yield return ("IdeEntity", (ref int c) => Fill(typeof(IdeEntity), ref c, true), o => IdePositions.Shifted((IdeEntity)o, DOffset, DLine));
            yield return ("PseudoEntity", (ref int c) => Fill(typeof(PseudoEntity), ref c, true), o => IdePositions.Shifted((PseudoEntity)o, DOffset, DLine));
            yield return ("IdeBlock", (ref int c) => Fill(typeof(IdeBlock), ref c, true), o => IdePositions.Shifted((IdeBlock)o, DOffset, DLine));
            yield return ("IdeUnsupported", (ref int c) => Fill(typeof(IdeUnsupported), ref c, true), o => IdePositions.Shifted((IdeUnsupported)o, DOffset));
            yield return ("IdeComment", (ref int c) => Fill(typeof(IdeComment), ref c, true), o => IdePositions.Shifted((IdeComment)o, DLine));
            yield return ("IdeSpan", (ref int c) => Fill(typeof(IdeSpan), ref c, true), o => IdePositions.Shifted((IdeSpan)o, DOffset, DLine));
            yield return ("IdeToken", (ref int c) => Fill(typeof(IdeToken), ref c, true), o => IdePositions.Shifted((IdeToken)o, DOffset, DLine));
        }

        private delegate object BuildFunc(ref int counter);

        // Builds an instance with every int property distinct (100 + index), every string, bool, list and nested object filled.
        private static object Fill(Type type, ref int counter, bool top)
        {
            var o = Activator.CreateInstance(type, true);
            foreach (var p in AllSettable(type))
            {
                var t = p.PropertyType;
                if (t == typeof(int))
                {
                    p.SetValue(o, counter++);
                }
                else if (t == typeof(bool))
                {
                    p.SetValue(o, true);
                }
                else if (t == typeof(string))
                {
                    p.SetValue(o, p.Name);
                }
                else if (t.IsGenericType && t.GetGenericTypeDefinition() == typeof(List<>))
                {
                    var item = t.GetGenericArguments()[0];
                    var list = (IList)Activator.CreateInstance(t);
                    list.Add(item == typeof(string) ? p.Name : Fill(item, ref counter, false));
                    p.SetValue(o, list);
                }
                else if (t.IsClass)
                {
                    // IdeEntity.Invoke and IdeEntity.PrimaryConstructor are themselves IdeEntities: one level only
                    if (type == typeof(IdeEntity) && (p.Name == "Invoke" || p.Name == "PrimaryConstructor") && !top)
                    {
                        continue;
                    }
                    p.SetValue(o, Fill(t, ref counter, false));
                }
                else
                {
                    throw new InvalidOperationException(type.Name + "." + p.Name + " has the unhandled type " + t.Name);
                }
            }
            return o;
        }

        private static void Compare(object a, object b, string path, ref int offsets, ref int lines)
        {
            Assert.NotNull(b);
            Assert.NotSame(a, b);
            Assert.Equal(a.GetType(), b.GetType());
            foreach (var p in a.GetType().GetProperties(BindingFlags.Public | BindingFlags.Instance))
            {
                var pa = p.GetValue(a);
                var pb = p.GetValue(b);
                var here = path + "." + p.Name;
                if (pa == null)
                {
                    Assert.True(pb == null, here + " should stay null");
                }
                else if (p.PropertyType == typeof(int))
                {
                    int delta = 0;
                    if (IdePositions.OffsetProperties.Contains(p.Name))
                    {
                        delta = DOffset;
                        offsets++;
                    }
                    else if (IdePositions.LineProperties.Contains(p.Name))
                    {
                        delta = DLine;
                        lines++;
                    }
                    Assert.True((int)pa + delta == (int)pb, here + ": " + pa + " -> " + pb + ", expected delta " + delta);
                }
                else if (pa is string || pa is bool)
                {
                    Assert.Equal(pa, pb);
                }
                else if (pa is IList la)
                {
                    var lb = (IList)pb;
                    Assert.NotSame(la, lb);
                    Assert.Equal(la.Count, lb.Count);
                    for (int i = 0; i < la.Count; i++)
                    {
                        if (la[i] is string)
                        {
                            Assert.Equal(la[i], lb[i]);
                        }
                        else
                        {
                            Compare(la[i], lb[i], here + "[" + i + "]", ref offsets, ref lines);
                        }
                    }
                }
                else
                {
                    Compare(pa, pb, here, ref offsets, ref lines);
                }
            }
        }
    }
}
