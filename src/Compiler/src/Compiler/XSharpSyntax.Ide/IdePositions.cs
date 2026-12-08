//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;

namespace XSharp.Syntax.Ide
{
    /// <summary>
    /// Position-shifted deep copies of the outline model: a member fragment that an edit left unchanged is
    /// reused by moving its offsets by the edit's length difference and its lines by the edit's line difference. Every method
    /// returns a new object graph and never changes its input. Columns are not shifted: an edit before the fragment on
    /// another line does not move them, and a fragment that starts on the edit's last line is not reused.
    /// </summary>
    internal static class IdePositions
    {
        /// <summary>The int properties that are character offsets (shifted by dOffset).</summary>
        internal static readonly string[] OffsetProperties = { "Start", "Stop" };

        /// <summary>
        /// The int properties that are lines (shifted by dLine). <see cref="IdeEntity.StartOfXmlComments"/> is a line only when
        /// the entity has XmlComments; EntityBuilder leaves 0 for "none", and that stays 0.
        /// </summary>
        internal static readonly string[] LineProperties = { "StartLine", "EndLine", "Line", "StartOfXmlComments" };

        /// <summary>The int properties that are not shifted: the columns (every position is a column on its own line).</summary>
        internal static readonly string[] NotPositions = { "StartColumn", "EndColumn", "Column" };

        /// <summary>
        /// An offset moved by <paramref name="dOffset"/>, except 0 and -1: the offset and the stop of a default SyntaxToken (the
        /// builders read the first and last token of a node; a node of missing tokens only has none, e.g. a recovered parameter, and
        /// its span is offset 0, stop -1, line 0). A real offset that small lies in the first member of the file, whose fragment
        /// always starts at 0 and is never moved.
        /// </summary>
        internal static int Offset(int value, int dOffset) => value <= 0 ? value : value + dOffset;

        /// <summary>
        /// A 0-based line moved by <paramref name="dLine"/>, except line 0 (see <see cref="Offset"/>). A fragment built on line 0 is
        /// reused only on line 0 (FragmentBuilder), so a real line 0 is never moved either.
        /// </summary>
        internal static int Line(int value, int dLine) => value == 0 ? value : value + dLine;

        internal static IdeSpan Shifted(IdeSpan s, int dOffset, int dLine)
        {
            if (s == null)
            {
                return null;
            }
            return new IdeSpan
            {
                StartLine = Line(s.StartLine, dLine),
                StartColumn = s.StartColumn,
                EndLine = Line(s.EndLine, dLine),
                EndColumn = s.EndColumn,
                Start = Offset(s.Start, dOffset),
                Stop = Offset(s.Stop, dOffset)
            };
        }

        internal static IdeToken Shifted(IdeToken t, int dOffset, int dLine)
        {
            if (t == null)
            {
                return null;
            }
            return new IdeToken { Type = t.Type, Start = Offset(t.Start, dOffset), Line = Line(t.Line, dLine) };
        }

        internal static IdeUnsupported Shifted(IdeUnsupported u, int dOffset)
        {
            if (u == null)
            {
                return null;
            }
            return new IdeUnsupported { Construct = u.Construct, Start = Offset(u.Start, dOffset), Stop = Offset(u.Stop, dOffset) };
        }

        internal static IdeComment Shifted(IdeComment c, int dLine)
        {
            if (c == null)
            {
                return null;
            }
            return new IdeComment { Text = c.Text, Line = c.Line + dLine, Column = c.Column, MultiLine = c.MultiLine, Inactive = c.Inactive };
        }

        internal static IdeBlock Shifted(IdeBlock b, int dOffset, int dLine)
        {
            if (b == null)
            {
                return null;
            }
            var copy = new IdeBlock
            {
                Keyword = b.Keyword,
                Token = Shifted(b.Token, dOffset, dLine),
                Closed = b.Closed,
                CanJump = b.CanJump
            };
            foreach (var child in b.Children)
            {
                copy.Children.Add(new IdeBlockChild { Keyword = child.Keyword, Token = Shifted(child.Token, dOffset, dLine) });
            }
            return copy;
        }

        internal static PseudoEntity Shifted(PseudoEntity p, int dOffset, int dLine)
        {
            if (p == null)
            {
                return null;
            }
            return new PseudoEntity
            {
                Entity = Shifted(p.Entity, dOffset, dLine),
                SpanBeforeEntity = Shifted(p.SpanBeforeEntity, dOffset, dLine)
            };
        }

        internal static IdeEntity Shifted(IdeEntity e, int dOffset, int dLine)
        {
            if (e == null)
            {
                return null;
            }
            var copy = new IdeEntity
            {
                Kind = e.Kind,
                Name = e.Name,
                ParentPath = e.ParentPath,
                Namespace = e.Namespace,
                TypeName = e.TypeName,
                BaseTypeName = e.BaseTypeName,
                CallingConvention = e.CallingConvention,
                IsExtension = e.IsExtension,
                IsPartial = e.IsPartial,
                ClassType = e.ClassType,
                SubType = e.SubType,
                Value = e.Value,
                CustomAttributes = e.CustomAttributes,
                SingleLine = e.SingleLine,
                XmlComments = e.XmlComments,
                // 0 is "no doc comment" (EntityBuilder.XmlComments), not line 0
                StartOfXmlComments = e.XmlComments == null ? e.StartOfXmlComments : e.StartOfXmlComments + dLine,
                SourceCode = e.SourceCode,
                Span = Shifted(e.Span, dOffset, dLine),
                Invoke = Shifted(e.Invoke, dOffset, dLine),
                PrimaryConstructor = Shifted(e.PrimaryConstructor, dOffset, dLine)
            };
            // into the lists IdeEntity makes itself: replacing them made each copy allocate four lists twice
            copy.Modifiers.AddRange(e.Modifiers);
            copy.Interfaces.AddRange(e.Interfaces);
            copy.TypeParameters.AddRange(e.TypeParameters);
            copy.Constraints.AddRange(e.Constraints);
            foreach (var p in e.Parameters)
            {
                copy.Parameters.Add(new IdeParameter
                {
                    Name = p.Name,
                    TypeName = p.TypeName,
                    ParamKind = p.ParamKind,
                    DefaultValue = p.DefaultValue,
                    Span = Shifted(p.Span, dOffset, dLine)
                });
            }
            foreach (var t in e.BlockTokens)
            {
                copy.BlockTokens.Add(Shifted(t, dOffset, dLine));
            }
            return copy;
        }
    }
}
