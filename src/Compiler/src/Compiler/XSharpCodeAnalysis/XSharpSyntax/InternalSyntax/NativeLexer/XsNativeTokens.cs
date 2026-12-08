//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The preprocessor directives and macros the native lexer has seen in a source.<see cref="Any"/> is set exactly
    /// when <c>XSharpLexer.HasPreprocessorTokens</c> would be; the other flags say which kind of directive was seen.
    /// </summary>
    [Flags]
    internal enum XsPpFlags : ushort
    {
        None = 0,
        /// <summary>A directive or a macro (<c>XSharpLexer.HasPreprocessorTokens</c>).</summary>
        Any = 1,
        /// <summary>PP_IF, PP_IFDEF, PP_IFNDEF, PP_ELSE, PP_ENDIF.</summary>
        Conditional = 2,
        Undef = 4,
        Include = 8,
        /// <summary>PP_COMMAND, PP_TRANSLATE.</summary>
        Udc = 16,
        /// <summary>PP_TEXT, PP_ENDTEXT.</summary>
        Text = 32,
        /// <summary>A PP_PRAGMA whose next word is not <c>warning</c> / <c>warnings</c> (conservative: everything else).</summary>
        PragmaOptions = 64,
        /// <summary>A PP_PRAGMA whose next word is <c>warning</c> or <c>warnings</c>.</summary>
        PragmaOther = 128,
        /// <summary>PP_ERROR, PP_WARNING, PP_STDOUT.</summary>
        Message = 256,
        Line = 512,
        Nullable = 1024,
        Define = 2048,
        /// <summary>PP_REGION, PP_ENDREGION.</summary>
        Region = 4096,
        /// <summary>A MACRO keyword such as <c>__VO2__</c>.</summary>
        Macro = 8192,
    }

    /// <summary>
    /// The tokens of the native lexer as parallel arrays: one entry per token of <c>XSharpLexer</c> without EOF, with its type,
    /// channel (as <c>XSharpLexer</c>: 0 default, 1 hidden, PREPROCESSORCHANNEL, DEFOUTCHANNEL, XMLDOCCHANNEL), start and
    /// inclusive stop (as <c>IToken.StopIndex</c>) in the source.
    /// </summary>
    internal sealed class XsNativeTokens
    {
        internal int[] Type = new int[1024];
        internal int[] Channel = new int[1024];
        internal int[] Start = new int[1024];
        internal int[] Stop = new int[1024];
        internal int Count;
        internal XsPpFlags Flags;

        /// <summary>The line cursor of <see cref="LineAt"/>: its source, a position in it and the line at that position.</summary>
        private string? _lineSource;
        private int _linePosition;
        private int _line = 1;

        internal void Clear()
        {
            Count = 0;
            Flags = XsPpFlags.None;
            _lineSource = null;
        }

        /// <summary>
        /// ANTLR's line of a token that starts at <paramref name="position"/> in <paramref name="source"/>: 1 + the line feeds before
        /// it. Counts forward from the previous call's position (a cursor), so calls in source order cost O(n) in all; a call before
        /// the cursor or for another source counts from the start.
        /// </summary>
        internal int LineAt(string source, int position)
        {
            if (!ReferenceEquals(source, _lineSource) || position < _linePosition)
            {
                _lineSource = source;
                _linePosition = 0;
                _line = 1;
            }
            int end = Math.Min(position, source.Length);
            int line = _line;
            for (int k = _linePosition; k < end; k++)
            {
                if (source[k] == '\n')
                {
                    line++;
                }
            }
            if (end > _linePosition)
            {
                _linePosition = end;
                _line = line;
            }
            return line;
        }

        /// <summary>Appends a token and returns its index.</summary>
        internal int Add(int type, int channel, int start, int stop)
        {
            if (Count == Type.Length)
            {
                int n = Count * 2;
                Array.Resize(ref Type, n);
                Array.Resize(ref Channel, n);
                Array.Resize(ref Start, n);
                Array.Resize(ref Stop, n);
            }
            Type[Count] = type;
            Channel[Count] = channel;
            Start[Count] = start;
            Stop[Count] = stop;
            return Count++;
        }
    }
}
