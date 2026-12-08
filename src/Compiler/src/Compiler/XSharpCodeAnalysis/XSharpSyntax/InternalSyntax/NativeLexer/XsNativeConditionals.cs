//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Globalization;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using static LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>Processes the <c>#include</c> directives of the native conditionals pass.</summary>
    internal interface IXsIncludeHandler
    {
        /// <summary>
        /// Processes the active <c>#include</c> of <paramref name="includeName"/> (the string literal without its quotes) whose
        /// string token is <paramref name="tokenIndex"/>, with and into <paramref name="state"/>; the include's <c>#if</c> blocks
        /// go onto <paramref name="conditions"/>, the stack of the including file (the preprocessor has one stack for all files).
        /// Returns <see cref="XsLexRoute.Native"/> when it was processed, otherwise the reason the file takes today's path.
        /// </summary>
        XsLexRoute Include(string includeName, int tokenIndex, XsDefineState state, XsPpConditions conditions);

        /// <summary>
        /// A <c>#pragma</c> line of an include file (every one, active or not, as doPragmaDirective), in the order the
        /// preprocessor processes the lines: <paramref name="line"/> are the indices of its tokens on the default or the
        /// preprocessor channel in <paramref name="tokens"/> (the include's tokens of <paramref name="source"/>), valid during the
        /// call only. Not called for a shape on which the preprocessor throws (the pass drops that line).
        /// </summary>
        void Pragma(string source, XsNativeTokens tokens, List<int> line);

        /// <summary>
        /// Where the passes of the file and its includes record their broken directive lines; null when they are not
        /// recorded (the lines are dropped all the same). The handler sets its <see cref="XsDirectiveSink.Problem"/> for an include it
        /// cannot process.
        /// </summary>
        XsDirectiveSink? Directives { get; }
    }

    /// <summary>
    /// The <c>#if</c> stack of the native conditionals pass (the preprocessor's <c>_defStates</c>), shared by a file and its
    /// includes. <see cref="Low"/> is the lowest depth since it was last set, so an include handler can tell whether an include
    /// touched the blocks of the including file.
    /// </summary>
    internal sealed class XsPpConditions
    {
        private readonly Stack<bool> _states = new Stack<bool>();

        internal int Count => _states.Count;

        /// <summary>The lowest <see cref="Count"/> since the caller last set it (a pop lowers it).</summary>
        internal int Low;

        internal bool IsActive => _states.Count == 0 || _states.Peek();

        internal void Push(bool active) => _states.Push(active);

        internal bool Pop()
        {
            bool active = _states.Pop();
            if (_states.Count < Low)
            {
                Low = _states.Count;
            }
            return active;
        }
    }

    /// <summary>
    /// The conditionals pass of <c>XSharpPreprocessor</c> in ConditionalsOnly + MarkInactiveCode mode over the native token
    /// arrays: <c>PreProcess</c> / <c>ReadLine</c> / <c>ProcessLine</c> with <c>#define</c>, <c>#undef</c>,
    /// <c>#if</c>, <c>#ifdef</c>, <c>#ifndef</c>, <c>#else</c>, <c>#endif</c> and <c>#include</c> (through a handler); the tokens of
    /// an inactive line that is not a directive move to DEFOUTCHANNEL (<c>doNormalLine</c>). X# has no <c>#elif</c>: such a line
    /// is no directive on either path.
    /// </summary>
    /// <remarks>
    /// The preprocessor's quirks, reproduced: an <c>#if</c> under an inactive parent is evaluated and pushes its own value (its
    /// block can be active); an <c>#ifdef</c> / <c>#ifndef</c> without a name, or with a token that is no name or macro, pushes
    /// nothing; an <c>#else</c> / <c>#endif</c> without an open block is ignored; a directive line inside an inactive block is
    /// never marked (also <c>#include</c>, <c>#command</c>, <c>#pragma</c>, ... and a line starting with <c>=&gt;</c>). Includes
    /// (<see cref="XsNativeIncludes"/>) share the <c>#if</c> stack of the including file.
    /// <para>
    /// A line on which the preprocessor throws (an active <c>#line</c> without operand, a malformed <c>#pragma x (</c>
    /// active or not, an active <c>#include</c> with an invalid name) and an active <c>#line n "file"</c> are dropped: they have no effect
    /// and the pass goes on. The handler's <see cref="IXsIncludeHandler.Directives"/> records them: an active one of the main file as an
    /// error at its line, one in an include as an <see cref="XsDirectiveErrorKind.InIncludeFile"/> error at the main file's
    /// <c>#include</c> line (with the line in the outermost include), an inactive one silently (counted only); an active <c>#include</c>
    /// of the main file that is not found or cannot be read is an error with no other effect.
    /// </para>
    /// </remarks>
    internal static class XsNativeConditionals
    {
        private const int DefaultChannel = 0;
        private const int HiddenChannel = 1;

        /// <summary>
        /// Marks the excluded tokens of <paramref name="tokens"/> (the native lexer's tokens of <paramref name="source"/>) with
        /// DEFOUTCHANNEL and updates <paramref name="state"/> with the file's defines. Returns <see cref="XsLexRoute.Native"/>, or
        /// the reason it stopped (then the channels and the state are partly processed and must not be used):
        /// <see cref="XsLexRoute.AntlrText"/> for <c>#text</c> / <c>#endtext</c>, <see cref="XsLexRoute.AntlrInclude"/> for an active
        /// <c>#include</c> without <paramref name="includes"/>, the handler's route, or the evaluator's
        /// (<see cref="XsPpExpression.TryEvaluate"/>, also for a vo8 <c>#ifdef</c> value the preprocessor cannot convert).
        /// </summary>
        internal static XsLexRoute Run(string source, XsNativeTokens tokens, XsDefineState state, IXsIncludeHandler? includes)
            => Run(new Pass(source, tokens, state, includes, new XsPpConditions(), isInclude: false), isInclude: false);

        /// <summary>
        /// <see cref="Run(string, XsNativeTokens, XsDefineState, IXsIncludeHandler)"/> for an include file (<see cref="IXsIncludeHandler"/>):
        /// its blocks go onto <paramref name="conditions"/> (the including file's stack). A last line without a line end returns
        /// <see cref="XsLexRoute.AntlrIncludeText"/>: the preprocessor would read it together with the next line of the including
        /// file. The lexer ends every last line that has a default channel token with an EOS (also without a final new line, also
        /// after a <c>;</c>), so this does not happen; the check guards the assumption. Its <c>#pragma</c> lines go to
        /// <see cref="IXsIncludeHandler.Pragma"/>.
        /// </summary>
        internal static XsLexRoute RunInclude(string source, XsNativeTokens tokens, XsDefineState state, IXsIncludeHandler includes, XsPpConditions conditions)
            => Run(new Pass(source, tokens, state, includes, conditions, isInclude: true), isInclude: true);

        private static XsLexRoute Run(Pass pass, bool isInclude)
        {
            int count = pass.Count;
            int i = 0;
            while (i < count)
            {
                // ReadLine: up to the next NL / EOS that is not ';' (a ';' separates statements, the line goes on)
                int end = i;
                while (end < count && !pass.IsLineEnd(end))
                {
                    end++;
                }
                if (end == count && isInclude && pass.HasDirectiveToken(i, end))
                {
                    return XsLexRoute.AntlrIncludeText;
                }
                if (end > i)
                {
                    var route = pass.ProcessLine(i, end);
                    if (route != XsLexRoute.Native)
                    {
                        return route;
                    }
                }
                i = end + 1;
            }
            return XsLexRoute.Native;
        }

        /// <summary>A token on this channel is kept by the preprocessor's stripWs (and starts a directive).</summary>
        internal static bool IsDirectiveChannel(int channel) => channel == DefaultChannel || channel == PREPROCESSORCHANNEL;

        /// <summary>The preprocessor's ReadLine ends a line at token <paramref name="i"/>: an NL or an EOS that is not a <c>;</c>.</summary>
        internal static bool IsLineEnd(string source, XsNativeTokens tokens, int i)
        {
            int type = tokens.Type[i];
            if (type != NL && type != EOS)
            {
                return false;
            }
            return !(tokens.Stop[i] == tokens.Start[i] && source[tokens.Start[i]] == ';');
        }

        private sealed class Pass
        {
            private readonly string _source;
            private readonly XsNativeTokens _tokens;
            private readonly XsDefineState _state;
            private readonly IXsIncludeHandler? _includes;
            private readonly XsPpConditions _conditions;
            private readonly bool _isInclude;
            private readonly XsDirectiveSink? _sink;
            private readonly List<int> _stripped = new List<int>();

            internal Pass(string source, XsNativeTokens tokens, XsDefineState state, IXsIncludeHandler? includes, XsPpConditions conditions, bool isInclude)
            {
                _source = source;
                _tokens = tokens;
                _state = state;
                _includes = includes;
                _conditions = conditions;
                _isInclude = isInclude;
                _sink = includes?.Directives;
            }

            /// <summary>
            /// A dropped line (<paramref name="line"/>: its stripped tokens) that changes the result against today's path: counted; when
            /// <paramref name="report"/> (active), recorded as <paramref name="kind"/> at the line (the main file) or as the include's
            /// broken line (<see cref="XsDirectiveSink.Pending"/>).
            /// </summary>
            private void Dropped(List<int> line, XsDirectiveErrorKind kind, bool report)
            {
                if (_sink == null)
                {
                    return;
                }
                _sink.Dropped++;
                if (!_isInclude)
                {
                    _sink.AddDroppedLine(XsDirectiveErrors.SpanOf(_tokens, line));
                }
                if (report)
                {
                    Report(line, kind, 0);
                }
            }

            private void Report(List<int> line, XsDirectiveErrorKind kind, int includeLine)
            {
                if (_isInclude)
                {
                    if (_sink!.Pending == 0)
                    {
                        _sink.Pending = _tokens.LineAt(_source, _tokens.Start[line[0]]);
                    }
                }
                else
                {
                    var span = XsDirectiveErrors.SpanOf(_tokens, line);
                    _sink!.Add(new XsDirectiveError(span.Start, span.Length, kind, includeLine));
                }
            }

            internal int Count => _tokens.Count;

            /// <summary>A token of the line is on the default or the preprocessor channel (it is not only white space and comments).</summary>
            internal bool HasDirectiveToken(int start, int end)
            {
                for (int i = start; i < end; i++)
                {
                    if (IsDirectiveChannel(_tokens.Channel[i]))
                    {
                        return true;
                    }
                }
                return false;
            }

            private string Text(int i) => _source.Substring(_tokens.Start[i], _tokens.Stop[i] - _tokens.Start[i] + 1);

            internal bool IsLineEnd(int i) => XsNativeConditionals.IsLineEnd(_source, _tokens, i);

            private bool IsActive() => _conditions.IsActive;

            /// <summary>stripWs: the indices of the line's tokens on the default or the preprocessor channel.</summary>
            private List<int> Strip(int start, int end)
            {
                _stripped.Clear();
                for (int i = start; i < end; i++)
                {
                    if (IsDirectiveChannel(_tokens.Channel[i]))
                    {
                        _stripped.Add(i);
                    }
                }
                return _stripped;
            }

            internal XsLexRoute ProcessLine(int start, int end)
            {
                int first = -1;
                for (int i = start; i < end; i++)
                {
                    if (IsDirectiveChannel(_tokens.Channel[i]))
                    {
                        first = _tokens.Type[i];
                        break;
                    }
                }
                switch (first)
                {
                    case PP_UNDEF:
                        Undefine(start, end);
                        return XsLexRoute.Native;
                    case PP_IF:
                        return If(start, end);
                    case PP_IFDEF:
                        return IfDef(start, end, true);
                    case PP_IFNDEF:
                        return IfDef(start, end, false);
                    case PP_ELSE:
                        if (_conditions.Count > 0)
                        {
                            bool a = _conditions.Pop();
                            _conditions.Push(IsActive() ? !a : false);
                        }
                        return XsLexRoute.Native;
                    case PP_ENDIF:
                        if (_conditions.Count > 0)
                        {
                            _conditions.Pop();
                        }
                        return XsLexRoute.Native;
                    case PP_DEFINE:
                        Define(start, end);
                        return XsLexRoute.Native;
                    case PP_INCLUDE:
                        return Include(start, end);
                    case PP_TEXT:
                    case PP_ENDTEXT:
                        return XsLexRoute.AntlrText;
                    case PP_LINE:
                        return Line(start, end);
                    case PP_ERROR:
                    case PP_WARNING:
                    case PP_STDOUT:
                    case PP_PRAGMA:
                        return Pragma(start, end);
                    case PP_COMMAND:
                    case PP_TRANSLATE:
                    case PP_ENDREGION:
                    case PP_REGION:
                    case UDCSEP:
                    case PP_NULLABLE:
                        // no effect on the channels in ConditionalsOnly mode, also not when inactive (#error / #warning /
                        // #stdout / #nullable: every shape only reports an error, doErrorWarningDirective / doNullableDirective)
                        return XsLexRoute.Native;
                    default:
                        if (!IsActive())
                        {
                            // doNormalLine: every token of the line, hidden ones included, greyed out
                            for (int i = start; i < end; i++)
                            {
                                _tokens.Channel[i] = DEFOUTCHANNEL;
                            }
                        }
                        return XsLexRoute.Native;
                }
            }

            /// <summary>
            /// doLineDirective, active only: a line without an operand (<c>#line</c>, <c>#line // c</c>) makes the preprocessor
            /// throw (it reads <c>line[1]</c>), so today's path fails and marks nothing; <c>#line n "file"</c> renames the current
            /// input (<c>inputs.SourceFileName</c>, read by the include recursion checks). Both are dropped
            /// (<see cref="Dropped"/>); any other shape only reports an error.
            /// </summary>
            private XsLexRoute Line(int start, int end)
            {
                if (!IsActive())
                {
                    return XsLexRoute.Native;
                }
                var line = Strip(start, end);
                if (XsDirectiveErrors.LineShape(_tokens, line) is { } kind)
                {
                    Dropped(line, kind, report: true);
                }
                return XsLexRoute.Native;
            }

            /// <summary>
            /// doPragmaDirective, active or not (it does not check): after <c>#pragma name (</c> it reads <c>tokens[6]</c> when there
            /// are exactly 6 stripped tokens and the fifth is a comma (<c>#pragma warnings ( 123 , off</c>), and <c>tokens[4]</c> when
            /// there are exactly 4 (<c>#pragma warnings ( pop</c>): both throw, today's path fails and marks nothing.
            /// Such a line is dropped (<see cref="Dropped"/>, reported when active). The same shape of <c>#error</c>, <c>#warning</c> or
            /// <c>#stdout</c> does not throw and has no effect here. Every other shape only collects a pragma or reports an error; in an
            /// include the line goes to <see cref="IXsIncludeHandler.Pragma"/> (the file's own pragmas: <see cref="XsNativePragmas.Collect"/>).
            /// </summary>
            private XsLexRoute Pragma(int start, int end)
            {
                var line = Strip(start, end);
                if (XsDirectiveErrors.IsMalformedPragma(_tokens, line))
                {
                    Dropped(line, XsDirectiveErrorKind.PragmaWarningsMalformed, report: IsActive());
                    return XsLexRoute.Native;
                }
                if (_isInclude && _tokens.Type[line[0]] == PP_PRAGMA)
                {
                    _includes!.Pragma(_source, _tokens, line);
                }
                return XsLexRoute.Native;
            }

            private void Undefine(int start, int end)
            {
                var line = Strip(start, end);
                if (line.Count < 2 || !IsActive())
                {
                    return;
                }
                int def = line[1];
                if (XsPpExpression.IsName(_tokens.Type[def]))
                {
                    _state.Undefine(Text(def));
                }
            }

            private void Define(int start, int end)
            {
                var line = Strip(start, end);
                if (line.Count < 2 || !IsActive())
                {
                    return;
                }
                int def = line[1];
                if (line.Count > 2 && _tokens.Type[line[2]] == LPAREN && _tokens.Start[line[2]] == _tokens.Stop[def] + 1)
                {
                    // a pseudo function (#define F(x) ...) is a UDC: no rules in ConditionalsOnly mode
                    return;
                }
                if (!XsPpExpression.IsName(_tokens.Type[def]))
                {
                    return;
                }
                var value = line.Count == 2 ? (IReadOnlyList<XsPpValue>)Array.Empty<XsPpValue>() : Values(line, 2);
                _state.Define(Text(def), value);
            }

            private XsPpValue[] Values(List<int> line, int from)
            {
                var values = new XsPpValue[line.Count - from];
                for (int k = from; k < line.Count; k++)
                {
                    values[k - from] = new XsPpValue(_tokens.Type[line[k]], Text(line[k]));
                }
                return values;
            }

            private XsLexRoute If(int start, int end)
            {
                // doIfDirective: the expression starts after the first white space that follows #if; hidden tokens are skipped
                var expression = new List<XsPpValue>();
                bool afterIf = false, startOfExpression = false;
                for (int i = start; i < end; i++)
                {
                    bool include = startOfExpression;
                    int type = _tokens.Type[i];
                    if (type == PP_IF)
                    {
                        afterIf = true;
                    }
                    else if (type == WS && afterIf)
                    {
                        startOfExpression = true;
                    }
                    if (include && _tokens.Channel[i] != HiddenChannel)
                    {
                        expression.Add(new XsPpValue(type, Text(i)));
                    }
                }
                if (!XsPpExpression.TryEvaluate(expression, _state, out bool condition, out var unsupported))
                {
                    return unsupported;
                }
                // pushed also under an inactive parent
                _conditions.Push(condition);
                return XsLexRoute.Native;
            }

            private XsLexRoute IfDef(int start, int end, bool isIfDef)
            {
                var line = Strip(start, end);
                if (line.Count < 2)
                {
                    return XsLexRoute.Native;
                }
                if (!IsActive())
                {
                    _conditions.Push(false);
                    return XsLexRoute.Native;
                }
                int def = line[1];
                int type = _tokens.Type[def];
                if (XsPpExpression.IsName(type))
                {
                    if (!TryIsDefined(Text(def), out bool defined))
                    {
                        return XsLexRoute.AntlrIfExpression;
                    }
                    _conditions.Push(isIfDef ? defined : !defined);
                }
                else if (type == MACRO)
                {
                    // IsDefinedMacro: the macro exists (no vo8 value check)
                    bool defined = _state.Macros.ContainsKey(Text(def));
                    _conditions.Push(isIfDef ? defined : !defined);
                }
                return XsLexRoute.Native;
            }

            /// <summary>
            /// The preprocessor's IsDefined: a symbol or a macro; with vo8 a single FALSE value or a numeric value 0 is not defined.
            /// False when the preprocessor would throw (Convert.ToInt64 of a value it cannot convert).
            /// </summary>
            private bool TryIsDefined(string name, out bool defined)
            {
                if (_state.TryGetValue(name, out var value))
                {
                    defined = true;
                    if (_state.VoPreprocessorBehaviour && value.Count == 1)
                    {
                        return TryVoValue(value[0], ref defined);
                    }
                    return true;
                }
                defined = _state.Macros.TryGetValue(name, out var macro);
                if (defined && _state.VoPreprocessorBehaviour)
                {
                    return TryVoValue(macro, ref defined);
                }
                return true;
            }

            private static bool TryVoValue(XsPpValue value, ref bool defined)
            {
                if (value.Type == FALSE_CONST)
                {
                    defined = false;
                }
                else if (value.Type == INT_CONST)
                {
                    foreach (var c in value.Text)
                    {
                        if (c < '0' || c > '9')
                        {
                            return false;
                        }
                    }
                    if (!long.TryParse(value.Text, NumberStyles.None, CultureInfo.InvariantCulture, out var n))
                    {
                        return false;
                    }
                    defined = n != 0;
                }
                return true;
            }

            private XsLexRoute Include(int start, int end)
            {
                var line = Strip(start, end);
                if (line.Count < 2 || !IsActive())
                {
                    return XsLexRoute.Native;
                }
                int name = line[1];
                if (_tokens.Type[name] != STRING_CONST)
                {
                    return XsLexRoute.Native;
                }
                if (_includes == null)
                {
                    return XsLexRoute.AntlrInclude;
                }
                var text = Text(name);
                if (_sink == null)
                {
                    return _includes.Include(text.Substring(1, text.Length - 2), name, _state, _conditions);
                }
                // what the include reports (its own problem, a broken line in it) belongs to this line
                int pending = _sink.Pending;
                _sink.Pending = 0;
                _sink.Problem = null;
                var route = _includes.Include(text.Substring(1, text.Length - 2), name, _state, _conditions);
                int inner = _sink.Pending;
                var problem = _sink.Problem;
                _sink.Pending = pending;
                _sink.Problem = null;
                if (route != XsLexRoute.Native)
                {
                    return route;
                }
                switch (problem)
                {
                    case XsDirectiveErrorKind.IncludePathInvalid:
                        Dropped(line, XsDirectiveErrorKind.IncludePathInvalid, report: true);
                        break;
                    case XsDirectiveErrorKind.IncludeNotFound:
                    case XsDirectiveErrorKind.IncludeUnreadable:
                        // no other effect (today: an error the IDE discards); reported for the main file only: a nested include that is
                        // not found changes nothing either
                        if (!_isInclude)
                        {
                            Report(line, problem.Value, 0);
                        }
                        break;
                }
                if (inner != 0)
                {
                    Report(line, XsDirectiveErrorKind.InIncludeFile, inner);
                }
                return XsLexRoute.Native;
            }
        }
    }
}
