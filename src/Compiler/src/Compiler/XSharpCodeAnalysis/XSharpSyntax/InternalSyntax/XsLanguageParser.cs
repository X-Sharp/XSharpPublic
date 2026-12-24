//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics;
using System.Text;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.Syntax.InternalSyntax;
using InternalSyntaxList = Microsoft.CodeAnalysis.Syntax.InternalSyntax.SyntaxList;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// Hand-written recursive descent parser that builds the green X# tree from the tokens of
    /// <c>XsTokenAdapter.Lex</c>. This part holds the token cursor, end-of-statement handling, missing and
    /// skipped tokens and the token classification shared by the expression, statement and declaration partials.
    /// </summary>
    /// <remarks>
    /// The parser never fails: a token that is expected but absent is created with <see cref="XsGreenToken.Missing"/>
    /// (zero width), and tokens that cannot be placed are folded into <see cref="XsSyntaxKind.SkippedTokensTrivia"/>
    /// on the next token that is kept (see <see cref="EatEos()"/>). The tree is therefore always lossless:
    /// <c>ToFullString()</c> of the result is the source text.
    /// </remarks>
    internal sealed partial class XsLanguageParser
    {
        /// <summary>
        /// The tokens, always ending with an <see cref="XsSyntaxKind.EndOfFileToken"/>. Recovery may replace a token that
        /// was not consumed yet by a copy with more leading trivia (see <see cref="PrependTrivia"/>); a position saved with
        /// <see cref="Position"/> stays valid because tokens are never inserted or removed.
        /// </summary>
        private readonly XsGreenToken[] _tokens;
        private readonly CSharpParseOptions _options;
        private readonly XsParseMode _mode;
        private readonly SyntaxListPool _pool = new SyntaxListPool();
        private int _index;

        /// <summary>Returned by the cursor when the token array has no (more) tokens; zero width, not missing.</summary>
        private static readonly XsGreenToken s_endOfFile = new XsGreenToken(XsSyntaxKind.EndOfFileToken, string.Empty, null, null);

        /// <param name="memvarsAt">
        /// Compiler mode: the compiler's HasMemVars per token index (XsTokenAdapter.MemvarStates: the memvar option and the
        /// <c>#pragma options("memvar", ...)</c> lines above the token); null when no such pragma exists, then the option decides.
        /// Ide mode ignores it (XsParser evaluates no pragma, only ParseOptions.SupportsMemvars).
        /// </param>
        /// <param name="udc">
        /// Ide mode: the UDC oracle over the document's rule set: a statement or member whose first token is
        /// an identifier that a command-type rule claims is read as an opaque UdcStatement (UdcMemberDeclaration) without parsing it as
        /// code; a command-shaped line that no rule matches gets the "unknown command" diagnostic (XS9002). Null (no rule set: pending,
        /// failed, or always in Compiler mode): nothing is claimed and no line gets XS9002.
        /// </param>
        /// <param name="skipBodies">
        /// Ide mode: skim the entity bodies (the walker parse): each body keeps its tokens unparsed in one
        /// <see cref="UnparsedStatementsSyntax"/> (<see cref="TrySkimEntityBody"/>). Compiler mode ignores it.
        /// </param>
        /// <param name="sliceStart">The absolute position of the first token's full span in the text the oracle reads (the slice start of
        /// an incremental parse; 0 for a whole file).</param>
        /// <param name="initialDepth">The nesting levels in front of the first token (<see cref="MaxNestingDepth"/>): <see cref="MemberLevels"/>
        /// for each container (namespace, type) around the members of an incremental slice, 0 for a whole file.</param>
        public XsLanguageParser(ImmutableArray<XsGreenToken> tokens, CSharpParseOptions options, XsParseMode mode = XsParseMode.Ide, bool[]? memvarsAt = null,
            IXsUdcOracle? udc = null, bool skipBodies = false, int sliceStart = 0, int initialDepth = 0)
        {
            _depth = initialDepth;
            _skipBodies = skipBodies;
            _udc = mode == XsParseMode.Ide ? udc : null;
            _sourceTokens = tokens;
            _sliceStart = sliceStart;
            Debug.Assert(memvarsAt == null || memvarsAt.Length == tokens.Length, "the memvar table must have one entry per green token");
            _memvarsAt = memvarsAt;
            // ANTLR's HasMemVars without a pragma: HasOption2 with no token is the MemVars option itself (no dialect condition)
            _compilerMemvars = options.HasOption2(CompilerOption.MemVars, null!, null!);
            bool hasEndOfFile = tokens.Length > 0 && tokens[tokens.Length - 1].Kind == XsSyntaxKind.EndOfFileToken;
            _tokens = new XsGreenToken[hasEndOfFile ? tokens.Length : tokens.Length + 1];
            tokens.CopyTo(_tokens);
            if (!hasEndOfFile)
            {
                _tokens[_tokens.Length - 1] = new XsGreenToken(XsSyntaxKind.EndOfFileToken, string.Empty, null, null);
            }
            _options = options;
            _mode = mode;
        }

        /// <summary>Ide: the UdcStatement fallback for command-shaped lines is active. Compiler: it is not.</summary>
        internal XsParseMode Mode => _mode;

        private readonly bool[]? _memvarsAt;
        private readonly bool _compilerMemvars;

        /// <summary>The UDC oracle (Ide mode, see the constructor); null: nothing is claimed, UDC lines are not checked.</summary>
        private readonly IXsUdcOracle? _udc;

        /// <summary>
        /// The tokens as the constructor got them: <see cref="_tokens"/> is rewritten by recovery (<see cref="PrependTrivia"/> folds),
        /// so the absolute positions for the oracle (<see cref="TokenFullStart"/>) come from these.
        /// </summary>
        private readonly ImmutableArray<XsGreenToken> _sourceTokens;

        /// <summary>The absolute position of the first token's full span (see the constructor).</summary>
        private readonly int _sliceStart;

        /// <summary>The full start of each constructor token relative to <see cref="_sliceStart"/> (one more entry: the end); built at the first question to the oracle.</summary>
        private int[]? _fullStarts;

        /// <summary>The absolute start of the full span (leading trivia included) of the constructor's token <paramref name="index"/>.</summary>
        private int TokenFullStart(int index)
        {
            if (_fullStarts == null)
            {
                var starts = new int[_sourceTokens.Length + 1];
                int position = 0;
                for (int i = 0; i < _sourceTokens.Length; i++)
                {
                    starts[i] = position;
                    position += _sourceTokens[i].FullWidth;
                }
                starts[_sourceTokens.Length] = position;
                _fullStarts = starts;
            }
            return _sliceStart + _fullStarts[Math.Min(index, _sourceTokens.Length)];
        }

        /// <summary>The absolute start of the constructor's token <paramref name="index"/> (behind its leading trivia).</summary>
        private int TokenStart(int index)
            => TokenFullStart(index) + (index < _sourceTokens.Length ? _sourceTokens[index].GetLeadingTriviaWidth() : 0);

        /// <summary>The absolute end of the constructor's token <paramref name="index"/> (in front of its trailing trivia).</summary>
        private int TokenEnd(int index)
            => index < _sourceTokens.Length ? TokenStart(index) + _sourceTokens[index].Width : TokenFullStart(index);

        /// <summary>
        /// The oracle's answer for the statement whose first token is <paramref name="index"/>: the statement runs to
        /// the last token in front of its EOS (<c>;</c> continuation lines included, M2), and the characters of the first line in front of
        /// the end of the trivia piece that holds the line start (the end of a block comment that starts above) are blanked.
        /// </summary>
        private XsUdcAnswer AskUdc(int index)
        {
            Debug.Assert(_udc != null);
            int last = index;
            for (int i = index; i < _sourceTokens.Length && !IsEndOfStatementKind(_sourceTokens[i].Kind); i++)
            {
                last = i;
            }
            return _udc!.Ask(TokenStart(index), TokenEnd(last), BlankEndBefore(index));
        }

        /// <summary>
        /// The end of the trivia piece that holds the start of the line of token <paramref name="index"/>: the line starts behind the last
        /// line break in front of the token; when that line break lies inside a piece that goes on behind it (a block comment that starts
        /// on a line above), the piece's end, else the line start. The slice start when no line break precedes the token in the slice
        /// (an incremental slice starts at a line start).
        /// </summary>
        private int BlankEndBefore(int index)
        {
            var pieces = new List<GreenNode>();
            for (int i = Math.Min(index, _sourceTokens.Length - 1); i >= 0; i--)
            {
                var token = _sourceTokens[i];
                int position = TokenFullStart(i);
                // the segments of the token in document order: leading pieces, the token text (not for the token itself), trailing pieces
                pieces.Clear();
                AddTriviaPieces(pieces, token.LeadingTrivia);
                int leadingCount = pieces.Count;
                if (i < index)
                {
                    AddTriviaPieces(pieces, token.TrailingTrivia);
                }
                var segments = new List<(int Start, string Text, bool IsTrivia)>(pieces.Count + 1);
                int p = position;
                for (int k = 0; k < leadingCount; k++)
                {
                    var text = pieces[k].ToFullString();
                    segments.Add((p, text, true));
                    p += text.Length;
                }
                if (i < index)
                {
                    segments.Add((p, token.Text, false));
                    p += token.Width;
                    for (int k = leadingCount; k < pieces.Count; k++)
                    {
                        var text = pieces[k].ToFullString();
                        segments.Add((p, text, true));
                        p += text.Length;
                    }
                }
                for (int s = segments.Count - 1; s >= 0; s--)
                {
                    var (start, text, isTrivia) = segments[s];
                    int lineBreak = text.LastIndexOfAny(s_lineBreakChars);
                    if (lineBreak >= 0)
                    {
                        int lineStart = start + lineBreak + 1;
                        return isTrivia ? start + text.Length : lineStart;
                    }
                }
            }
            return _sliceStart;
        }

        /// <summary>The line breaks of Roslyn's line table (XsUdcDirectives.IsLineBreak), so the line start is the one the oracle finds.</summary>
        private static readonly char[] s_lineBreakChars = { '\r', '\n', '\u0085', (char)0x2028, (char)0x2029 };

        /// <summary>The caller asked for skimmed entity bodies (see the constructor); honoured only in Ide mode (<see cref="ParseEntityBody"/>).</summary>
        private readonly bool _skipBodies;

        /// <summary>The entity bodies that were skimmed (<see cref="TrySkimEntityBody"/>), empty ones included.</summary>
        internal int SkippedBodies { get; private set; }

        /// <summary>The entity bodies that skimming parsed in full because a line in them starts a local function (<see cref="TrySkimEntityBody"/>).</summary>
        internal int FullBodies { get; private set; }

        /// <summary>
        /// Whether memvar statements are allowed for a statement that starts at the token <paramref name="offset"/> ahead. Ide mode: XSharpParseOptions.SupportsMemvars, as XsParser. Compiler mode:
        /// the compiler's HasMemVars (XSharpParser.HasMemVars, <c>Options.HasOption(CompilerOption.MemVars, context, PragmaOptions)</c>)
        /// for that token: the MemVars option, switched by the <c>#pragma options("memvar", ...)</c> lines above it.
        /// </summary>
        private bool HasMemvarsAt(int offset) => HasMemvarsAtIndex(_index + offset);

        /// <summary>
        /// The memvar option as ANTLR's HasMemVars predicate reads it when it decides whether a statement
        /// of the innermost statement block being parsed can be a memvar statement: at the first token of that block (the prediction of
        /// statementBlock's loop evaluates the predicate in the block's context, so a <c>#pragma options("memvar", ...)</c> between two
        /// statements of one block does not change it there; probes d01..d06). Ide mode: the parse options, as <see cref="HasMemvarsAt"/>.
        /// Outside a statement block (none open) the cursor's token.
        /// </summary>
        private bool HasMemvarsAtBlockStart()
            => HasMemvarsAtIndex(_blockStarts.Count > 0 ? _blockStarts[_blockStarts.Count - 1] : _index);

        private bool HasMemvarsAtIndex(int i)
        {
            if (_mode == XsParseMode.Ide)
            {
                return _options.SupportsMemvars;
            }
            return _memvarsAt != null && i < _memvarsAt.Length ? _memvarsAt[i] : _compilerMemvars;
        }

        internal CSharpParseOptions Options => _options;

        // ---------------------------------------------------------------------------------------------------------
        // Token cursor
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>Index of the current token; save it and pass it to <see cref="Reset"/> to backtrack.</summary>
        internal int Position => _index;

        /// <summary>Moves the cursor back to a position saved from <see cref="Position"/>.</summary>
        internal void Reset(int position)
        {
            if (position < _unclosedBlockStop)
            {
                _unclosedBlockStop = -1;        // a re-parse that reaches the unclosed block again sets it again
            }
            _index = position;
        }

        /// <summary>
        /// The index at which a block lambda or multi-line codeblock without its closing '}' stopped (the line that starts with a
        /// terminator of an enclosing block or a member boundary), -1 when there is none. The statement around the lambda ends
        /// there: until it is consumed, the current token is a missing EOS (<see cref="EndStatementAtUnclosedBlock"/>).
        /// </summary>
        private int _unclosedBlockStop = -1;

        /// <summary>The current token at <see cref="_unclosedBlockStop"/> (only looked at; <see cref="EatToken()"/> returns a new missing EOS).</summary>
        private static readonly XsGreenToken s_unclosedBlockEos = XsGreenToken.Missing(XsSyntaxKind.EOS);

        /// <summary>
        /// Called when a block lambda or multi-line codeblock ended without its closing '}' (XSharp.g4 codeblockCode: eos statementBlock):
        /// the statement around it ends at the current token, which starts a line that ends an enclosing block or member. Until a
        /// token is consumed there, <see cref="CurrentToken"/> is a missing EOS: no postfix or binary operator continues the expression
        /// (an attribute line '[A]' in front of the next member is no index), <see cref="IsEndOfStatement"/> holds and the statement's
        /// <see cref="EatEos()"/> returns the missing EOS without consuming the real token, so nothing behind the lambda is skipped.
        /// </summary>
        private void EndStatementAtUnclosedBlock()
        {
            if (!IsAtEnd)
            {
                _unclosedBlockStop = _index;
            }
        }

        internal XsGreenToken CurrentToken => PeekToken(0);

        internal XsSyntaxKind CurrentKind => PeekToken(0).Kind;

        /// <summary>
        /// The token <paramref name="n"/> positions ahead; the end-of-file token when past the end. While <see cref="_unclosedBlockStop"/>
        /// is set, only the current token (<paramref name="n"/> = 0) at the stop is replaced by the missing EOS: a look-ahead from the
        /// stop (<paramref name="n"/> &gt; 0) skips the real token there and sees the tokens behind it, and a look-ahead from before the
        /// stop sees the real token. Both are harmless because the statement around the unclosed lambda only asks whether it is at its
        /// end (<see cref="IsEndOfStatement"/>, <see cref="EatEos()"/>) there; the missing EOS is consumed before the next statement looks
        /// ahead from the real token.
        /// </summary>
        internal XsGreenToken PeekToken(int n)
        {
            int i = _index + n;
            if (n == 0 && i == _unclosedBlockStop)
            {
                return s_unclosedBlockEos;
            }
            return i < _tokens.Length ? _tokens[i] : s_endOfFile;
        }

        internal XsSyntaxKind PeekKind(int n) => PeekToken(n).Kind;

        internal bool IsAtEnd => CurrentKind == XsSyntaxKind.EndOfFileToken;

        /// <summary>The current token ends the statement: EOS (line break or ';') or end of file.</summary>
        internal bool IsEndOfStatement => IsEndOfStatementKind(CurrentKind);

        /// <summary>The kind ends a statement: EOS or end of file (the one definition; <see cref="IsEndOfStatement"/> uses it).</summary>
        private static bool IsEndOfStatementKind(XsSyntaxKind kind) => kind is XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken;

        /// <summary>
        /// The stack guard of the recursive descent: throws <see cref="System.InsufficientExecutionStackException"/> when the
        /// thread's stack is nearly used up, instead of a stack overflow, which cannot be caught and ends the process (Visual Studio).
        /// Called at every method that a nesting in the source can recurse through: the statement (blocks, local functions, the
        /// statements of codeblocks and lambdas), the sub-expression (operands, parentheses, prefix operators, codeblocks, lambdas),
        /// the primary (casts), the type, the member (namespaces, types) and the smaller cycles of the parser and its look-ahead scans.
        /// The IDE facade turns the exception into IdeFile.Crash and the code model falls back to XsParser. A plain call, not Roslyn's
        /// depth counter (StackGuard: checks only beyond 20 levels): one compare against the thread's stack limit, no state to keep
        /// balanced across the parser's backtracking; the bench shows no cost beyond noise.
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
        private static void EnsureStack() => System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack();

        // ---------------------------------------------------------------------------------------------------------
        // Nesting budget
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>
        /// The nesting levels one member may use, all kinds together. Levels are taken (<see cref="EnterLevel"/>) by every call of:
        /// <list type="bullet">
        /// <item><see cref="ParseMember"/>: each member (<see cref="MemberLevels"/>), so a namespace or type adds its levels for its
        /// members, and a FUNCTION or METHOD itself takes them;</item>
        /// <item><see cref="ParseStatementBlock"/>: each statement block, the body of an entity, accessor, local function or block lambda
        /// as well as each block of IF, DO WHILE, FOR, ... (<see cref="BlockLevels"/>, more for some statements);</item>
        /// <item><see cref="ParseSubExpression"/>: each expression and operand parsed by recursion (a prefix operand, the right operand of
        /// a binary operator, the expression inside parentheses, a codeblock's or lambda's expression, an argument); the operators of a
        /// flat chain are parsed by a loop (ParseBinaryTail, ParsePostfixExpression) and take no level;</item>
        /// <item>each generic argument list (<see cref="ParseTypeArgumentList"/>, <see cref="ScanTypeArgumentList"/>) and tuple type
        /// (<see cref="ParseTupleType"/>, <see cref="ScanTupleType"/>);</item>
        /// <item>a codeblock, lambda, anonymous method, argument list, literal array, macro, query, or nested object or collection
        /// initializer, on top of the expressions in it;</item>
        /// <item>the other recursions that pass none of the above: a cast operand (<see cref="TryParseCast"/>), the right side of an
        /// alias (a-&gt;b), a bound expression (a?:b?:c), a query continuation (<see cref="ParseQueryBody"/>) and the AWAIT look-ahead
        /// (<see cref="IsAwaitOperatorAt"/>).</item>
        /// </list>
        /// At the limit <see cref="EnterLevel"/> throws <see cref="NestingTooDeepException"/>, which the innermost member body
        /// (<see cref="ParseMemberBody"/>) or member (<see cref="ParseMember"/>) catches: the rest of that body or member becomes one
        /// <see cref="XsSyntaxKind.NestingTooDeepTrivia"/> (XS9002). The count depends only on the text, never on the stack, the thread or
        /// the build, so full and incremental parses agree (the incremental parser starts a slice at the depth of its containers,
        /// <c>initialDepth</c>).
        /// <para>
        /// The limit protects the process: the parser and the bridge check the stack (<see cref="EnsureStack"/>), but the steps behind
        /// them (tree transformation, binder, lowering, code generation) recurse once or more per nesting without a check, and a stack
        /// overflow there ends xsc, the compiler server or MSBuild. So a construct takes the more levels the more stack these steps
        /// need for it: at the limit each kind compiles on a thread with a 1 MB stack, with debug code too (NestingLimitTests);
        /// an AWAIT or YIELD counts the blocks around it once more (<see cref="CheckSuspendLevels"/>). The
        /// .NET build needs more stack than the .NET Framework build and sets most of the levels. Within the limit are 545 nested
        /// parentheses, 360 IF blocks, 215 calls, 155 literal arrays, 120 codeblocks and 45 aliases, queries or lambdas in call
        /// arguments, each in the one around it.
        /// </para>
        /// </summary>
        internal const int MaxNestingDepth = 1100;

        /// <summary>The levels of a member (a namespace or type around other members included).</summary>
        internal const int MemberLevels = 3;

        /// <summary>The levels of a statement block; FOREACH, SEQUENCE and the statements of <see cref="GuardedBlockLevels"/> take more.</summary>
        private const int BlockLevels = 3;

        /// <summary>The levels of a block of TRY, SWITCH, WITH, BEGIN LOCK, BEGIN USING and the other BEGIN blocks.</summary>
        private const int GuardedBlockLevels = 4;

        /// <summary>The levels of a FOREACH block.</summary>
        private const int ForeachLevels = 7;

        /// <summary>The levels of a block of BEGIN SEQUENCE.</summary>
        private const int SequenceLevels = 9;

        /// <summary>
        /// The levels that a block takes for an AWAIT or YIELD in it, instead of its own: the code of an async method or iterator is
        /// rewritten once more, and each block around the AWAIT or YIELD needs stack for it (<see cref="CheckSuspendLevels"/>).
        /// </summary>
        private const int SuspendBlockLevels = 5, SuspendGuardedBlockLevels = 15;

        /// <summary>The levels of an expression or operand.</summary>
        private const int ExpressionLevels = 2;

        /// <summary>The levels of an operand that is no expression of its own: the right side of a binary operator.</summary>
        private const int OperandLevels = 1;

        /// <summary>The levels of the operand of a cast.</summary>
        private const int CastLevels = 4;

        /// <summary>The levels of a codeblock, lambda or anonymous method, on top of those of its block or expressions.</summary>
        private const int LambdaLevels = 7;

        /// <summary>The levels a codeblock, lambda or anonymous method takes on top of <see cref="LambdaLevels"/> in the arguments of a call.</summary>
        private const int ArgumentLambdaLevels = 9;

        /// <summary>The levels of an argument list (call, constructor call, index) or the elements of a literal array, on top of those of each argument.</summary>
        private const int ArgumentsLevels = 3;

        /// <summary>The levels of a macro, &amp;(expr), and of a late-bound member, o.(expr).</summary>
        private const int MacroLevels = 3;

        /// <summary>The levels of the right side of an alias (a-&gt;b), whose expression becomes lambdas in the arguments of a runtime call.</summary>
        private const int AliasLevels = 21;

        /// <summary>The levels of a query, on top of those of the expressions in it.</summary>
        private const int QueryLevels = 19;

        /// <summary>The levels of a literal array, on top of those of its element list.</summary>
        private const int LiteralArrayLevels = 2;

        /// <summary>The levels of an object or collection initializer, on top of those of its values.</summary>
        private const int InitializerLevels = 4;

        /// <summary>The levels of a generic argument list.</summary>
        private const int TypeArgumentLevels = 6;

        /// <summary>The levels of a tuple type.</summary>
        private const int TupleTypeLevels = 4;

        /// <summary>The nesting levels in use (<see cref="MaxNestingDepth"/>).</summary>
        private int _depth;

        /// <summary>
        /// Thrown by <see cref="EnterLevel"/> at the nesting limit; caught by the innermost member body or member. The one way out of the
        /// parser: the member loop of an enum in an incremental slice (XsIncrementalParser.ReparseMembers), whose members are no
        /// <see cref="ParseMember"/>; the full parse ends the whole enum there.
        /// </summary>
        internal sealed class NestingTooDeepException : Exception
        {
            public NestingTooDeepException(int tokenIndex)
                : base("nesting deeper than " + MaxNestingDepth + " levels")
            {
                TokenIndex = tokenIndex;
            }

            /// <summary>The index of the token at which the limit was hit.</summary>
            public int TokenIndex { get; }
        }

        /// <summary>
        /// Takes <paramref name="levels"/> nesting levels (<see cref="MaxNestingDepth"/>); throws <see cref="NestingTooDeepException"/> when
        /// fewer are left. Pair it with <see cref="LeaveLevel"/> in a finally. A look-ahead gives the <paramref name="offset"/> of its token
        /// from the cursor, for the place of the error.
        /// </summary>
        private void EnterLevel(int levels, int offset = 0)
        {
            if (_depth + levels > MaxNestingDepth)
            {
                throw new NestingTooDeepException(_index + offset);
            }
            _depth += levels;
        }

        private void LeaveLevel(int levels) => _depth -= levels;

        /// <summary>The levels that the open statement blocks take in addition for an AWAIT or YIELD (<see cref="SuspendBlockLevels"/>).</summary>
        private int _suspendLevels;

        /// <summary>At an AWAIT or YIELD: throws <see cref="NestingTooDeepException"/> when the blocks around it are nested too deeply for it.</summary>
        private void CheckSuspendLevels()
        {
            if (_depth + _suspendLevels > MaxNestingDepth)
            {
                throw new NestingTooDeepException(_index);
            }
        }

        /// <summary>The message argument of the XS9002 of a <see cref="XsSyntaxKind.NestingTooDeepTrivia"/>.</summary>
        internal const string NestingTooDeepMessage = "the code is nested too deeply here; split the expression or move code to another function (this member is not parsed)";

        /// <summary>
        /// The parser state that a <see cref="NestingTooDeepException"/> leaves behind unrestored (the parser has no try/finally for it):
        /// taken where the exception is caught (<see cref="SaveState"/>) and put back by <see cref="RestoreState"/>. Taken while a checkpoint
        /// is open, so every token that recovery folded since (<see cref="FoldIntoCurrentToken"/>) is in the fold log and is given back.
        /// </summary>
        private readonly struct ParserState
        {
            public ParserState(XsLanguageParser p, int foldLog)
            {
                Index = p._index;
                Depth = p._depth;
                SuspendLevels = p._suspendLevels;
                FoldLog = foldLog;
                OpenCheckpoints = p._openCheckpoints;
                BodyBlockBase = p._bodyBlockBase;
                BodyBlockKind = p._bodyBlockKind;
                InTypeMember = p._inTypeMember;
                InFoxClass = p._inFoxClass;
                ForHeaderDepth = p._forHeaderDepth;
                QueryDepth = p._queryDepth;
                TypeOperandDepth = p._typeOperandDepth;
                InArguments = p._inArguments;
                ValueIsName = p._valueIsName;
                UnclosedBlockStop = p._unclosedBlockStop;
                BlockTerminators = p._blockTerminators.Count;
                BlockStarts = p._blockStarts.Count;
                LocalFunctionDepth = p._localFunctionDepth;
                OpenTypes = p._openTypes.Count;
                SkippedBodies = p.SkippedBodies;
                FullBodies = p.FullBodies;
            }

            public readonly int Index, Depth, SuspendLevels, FoldLog, OpenCheckpoints, BodyBlockBase, ForHeaderDepth, QueryDepth, TypeOperandDepth, ValueIsName,
                UnclosedBlockStop, BlockTerminators, BlockStarts, LocalFunctionDepth, OpenTypes, SkippedBodies, FullBodies;
            public readonly BodyKind BodyBlockKind;
            public readonly bool InTypeMember, InFoxClass, InArguments;
        }

        /// <summary>Opens a checkpoint (folds are logged from here on) and returns the state at the cursor; close it with <see cref="CloseCheckpoint"/> on both paths.</summary>
        private ParserState SaveState() => new ParserState(this, OpenCheckpoint());

        /// <summary>Puts back the state <paramref name="state"/> (<see cref="ParserState"/>): the folded tokens, the cursor, the counters and the block stacks.</summary>
        private void RestoreState(in ParserState state)
        {
            for (int i = _foldLog.Count - 1; i >= state.FoldLog; i--)
            {
                _tokens[_foldLog[i].Key] = _foldLog[i].Value;
            }
            _foldLog.RemoveRange(state.FoldLog, _foldLog.Count - state.FoldLog);
            _openCheckpoints = state.OpenCheckpoints;
            _index = state.Index;
            _depth = state.Depth;
            _suspendLevels = state.SuspendLevels;
            _bodyBlockBase = state.BodyBlockBase;
            _bodyBlockKind = state.BodyBlockKind;
            _inTypeMember = state.InTypeMember;
            _inFoxClass = state.InFoxClass;
            _forHeaderDepth = state.ForHeaderDepth;
            _queryDepth = state.QueryDepth;
            _typeOperandDepth = state.TypeOperandDepth;
            _inArguments = state.InArguments;
            _valueIsName = state.ValueIsName;
            _unclosedBlockStop = state.UnclosedBlockStop;
            _blockTerminators.RemoveRange(state.BlockTerminators, _blockTerminators.Count - state.BlockTerminators);
            _blockStarts.RemoveRange(state.BlockStarts, _blockStarts.Count - state.BlockStarts);
            _localFunctionDepth = state.LocalFunctionDepth;
            _openTypes.RemoveRange(state.OpenTypes, _openTypes.Count - state.OpenTypes);
            SkippedBodies = state.SkippedBodies;
            FullBodies = state.FullBodies;
        }

        /// <summary>
        /// The tokens <c>[<paramref name="start"/>, cursor)</c> as one token: the last one with the text of the others in front of it as one
        /// <see cref="XsSyntaxKind.NestingTooDeepTrivia"/> (as <see cref="AddSkippedTokens(List{XsGreenToken}, XsGreenToken)"/>: the leading
        /// trivia of the first token stays ordinary trivia, so the trivia and its diagnostic start at the first token). Skipped-tokens
        /// trivia that recovery left on these tokens becomes text of the new trivia (one diagnostic). A single token is put into the trivia of
        /// a missing EOS. Null when the range has no token with text. The trivia records the place of token <paramref name="limitIndex"/>, at
        /// which the limit was hit, for its diagnostic.
        /// </summary>
        private XsGreenToken? FoldAsTooDeep(int start, int limitIndex)
        {
            int markOffset = 0;
            var tokens = new List<XsGreenToken>(_index - start);
            for (int i = start; i < _index; i++)
            {
                if (!_tokens[i].IsMissing)
                {
                    // the text of the trivia starts behind the leading trivia of the first token
                    if (i < limitIndex)
                    {
                        markOffset += tokens.Count == 0 ? _tokens[i].FullWidth - _tokens[i].GetLeadingTriviaWidth() : _tokens[i].FullWidth;
                    }
                    else if (i == limitIndex && tokens.Count > 0)
                    {
                        markOffset += _tokens[i].GetLeadingTriviaWidth();
                    }
                    tokens.Add(_tokens[i]);
                }
            }
            if (tokens.Count == 0)
            {
                return null;
            }
            var carrier = XsGreenToken.Missing(XsSyntaxKind.EOS);
            if (tokens.Count > 1)
            {
                carrier = tokens[tokens.Count - 1];
                tokens.RemoveAt(tokens.Count - 1);
            }
            return AddSkippedTokens(tokens, carrier, XsSyntaxKind.NestingTooDeepTrivia, markOffset);
        }

        /// <summary>
        /// Consumes and returns the current token. At end of file it returns the end-of-file token and stays there. At the stop of
        /// an unclosed block lambda it returns the missing EOS (<see cref="EndStatementAtUnclosedBlock"/>) and stays there too.
        /// </summary>
        internal XsGreenToken EatToken()
        {
            if (_index == _unclosedBlockStop)
            {
                _unclosedBlockStop = -1;
                return XsGreenToken.Missing(XsSyntaxKind.EOS);
            }
            var token = CurrentToken;
            Debug.Assert(token.RawKind != GreenNode.ListKind, "A token of raw kind 1 would be taken for a list node");
            if (_index < _tokens.Length)
            {
                _index++;
            }
            return token;
        }

        /// <summary>Consumes the current token when it has the expected kind, otherwise returns a missing token of that kind.</summary>
        internal XsGreenToken EatToken(XsSyntaxKind kind)
            => CurrentKind == kind ? EatToken() : XsGreenToken.Missing(kind);

        /// <summary>Consumes the current token when it has the given kind, otherwise returns null.</summary>
        internal XsGreenToken? TryEatToken(XsSyntaxKind kind)
            => CurrentKind == kind ? EatToken() : null;

        /// <summary>
        /// Consumes an identifier (<see cref="IsIdentifierAt"/>) or returns a missing ID. In FoxPro also NOT
        /// (keywordsoft FOX_NOT, R682 <c>LOCAL and, or, not</c>), which <see cref="IsIdentifierLike"/> leaves out because NOT is a
        /// keyword of every dialect.
        /// </summary>
        internal XsGreenToken EatIdentifier()
            => IsIdentifierAt(0) || (CurrentKind == XsSyntaxKind.FOX_NOT && _options.Dialect == XSharpDialect.FoxPro)
                ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.ID);

        /// <summary>
        /// The token at <paramref name="offset"/> is an identifier (XSharp.g4 1220): ID, a keyword that X# accepts as an identifier, or
        /// a type keyword where <see cref="TypeKeywordIsName"/>.
        /// </summary>
        private bool IsIdentifierAt(int offset) => IsIdentifier(PeekKind(offset));

        /// <summary><see cref="IsIdentifierAt"/> for the kind of a token that is already read.</summary>
        private bool IsIdentifier(XsSyntaxKind kind) => IsIdentifierLike(kind) || (TypeKeywordIsName && IsTypeKeyword(kind));

        /// <summary>
        /// A type keyword (DATE, STRING, ARRAY, ...) is also a name: in the dialects without TYPE(value) conversions, the opposite of
        /// AllowTypeAsNumber in XSharpParserCode.cs.
        /// </summary>
        private bool TypeKeywordIsName => _options.Dialect is XSharpDialect.FoxPro or XSharpDialect.XPP or XSharpDialect.Harbour;

        // ---------------------------------------------------------------------------------------------------------
        // End of statement, end of file, skipped tokens
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>
        /// Consumes the EOS token that ends a statement. Tokens before it that the statement did not use are folded
        /// into a <see cref="XsSyntaxKind.SkippedTokensTrivia"/> in front of it. At end of file the EOS is missing.
        /// </summary>
        internal XsGreenToken EatEos() => EatEos(XsSyntaxKind.SkippedTokensTrivia);

        /// <summary>
        /// <see cref="EatEos()"/> with the tokens in front of the EOS folded into a trivia of <paramref name="triviaKind"/>:
        /// <see cref="XsSyntaxKind.SkippedTokensTrivia"/> (a syntax error) or <see cref="XsSyntaxKind.CommandTextTrivia"/> (text a
        /// command rule accounts for, no diagnostic: <see cref="EatEndLineEos"/>).
        /// </summary>
        private XsGreenToken EatEos(XsSyntaxKind triviaKind)
        {
            if (CurrentKind == XsSyntaxKind.EOS)
            {
                return EatToken();
            }
            if (IsAtEnd)
            {
                return XsGreenToken.Missing(XsSyntaxKind.EOS);
            }
            var skipped = new List<XsGreenToken>();
            while (!IsEndOfStatement)
            {
                skipped.Add(EatToken());
            }
            var eos = CurrentKind == XsSyntaxKind.EOS ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.EOS);
            return AddSkippedTokens(skipped, eos, triviaKind);
        }

        /// <summary>
        /// The EOS of an END line (END CLASS, ENDIF, NEXT i, END GET, ...) behind its keyword(s) <paramref name="endKeyword"/>: in Ide mode,
        /// when the end keyword is the first word of a command rule above the line (<see cref="IXsUdcOracle.IsCommandWord"/>, the word as the
        /// preprocessor compares it, not its four-character key: ENDCLASS is no ENDCASE); the standard header's
        /// <c>#xcommand END &lt;kw:...&gt; &lt;*any*&gt; =&gt; END &lt;kw&gt;</c>, <c>#command ENDIF &lt;*any*&gt;</c>, <c>#command NEXT &lt;*any*&gt;</c>, ...:
        /// the preprocessor removes the rest of the line, R737 <c>END CLASS 1</c>), the tokens in front of the EOS are
        /// <see cref="XsSyntaxKind.CommandTextTrivia"/> without a diagnostic; otherwise skipped tokens as <see cref="EatEos()"/>.
        /// </summary>
        private XsGreenToken EatEndLineEos(XsGreenToken endKeyword)
        {
            // the position of the next token (on the end keyword's line): the directive ordinal of that line
            if (_udc != null && !IsEndOfStatement && !endKeyword.IsMissing && _udc.IsCommandWord(endKeyword.Text, TokenStart(_index)))
            {
                return EatEos(XsSyntaxKind.CommandTextTrivia);
            }
            return EatEos();
        }

        /// <summary>
        /// Consumes the end-of-file token (the lexer adapter only creates one when there is trailing trivia; otherwise a
        /// zero-width one is returned). Tokens that were not parsed yet are folded into its leading trivia.
        /// </summary>
        internal XsGreenToken EatEndOfFile()
        {
            var skipped = new List<XsGreenToken>();
            while (!IsAtEnd)
            {
                skipped.Add(EatToken());
            }
            return AddSkippedTokens(skipped, EatToken());
        }

        /// <summary>
        /// Returns <paramref name="token"/> with <paramref name="skipped"/> added in front of its leading trivia: the leading
        /// trivia of the first skipped token, then the rest of the skipped text (tokens and their trivia) as one
        /// <see cref="XsSyntaxKind.SkippedTokensTrivia"/>. The missing tokens in <paramref name="skipped"/> (the missing EOS that
        /// <see cref="EatToken()"/> returns at the stop of an unclosed block lambda) are removed from the list in place: the callers pass a
        /// list they built for this call and do not use afterwards.
        /// </summary>
        internal static XsGreenToken AddSkippedTokens(List<XsGreenToken> skipped, XsGreenToken token)
            => AddSkippedTokens(skipped, token, XsSyntaxKind.SkippedTokensTrivia);

        /// <param name="triviaKind">The kind of the trivia the skipped text becomes (<see cref="EatEos(XsSyntaxKind)"/>).</param>
        /// <param name="markOffset"><see cref="XsGreenTrivia.MarkOffset"/> of that trivia.</param>
        private static XsGreenToken AddSkippedTokens(List<XsGreenToken> skipped, XsGreenToken token, XsSyntaxKind triviaKind, int markOffset = 0)
        {
            skipped.RemoveAll(t => t.IsMissing);    // the missing EOS of an unclosed block lambda (EatToken) has no text
            if (skipped.Count == 0)
            {
                return token;
            }
            // the leading trivia of the first skipped token (comments, line breaks) stays ordinary trivia, so the
            // SkippedTokensTrivia (and its diagnostic) starts at the first skipped token
            var trivia = new List<GreenNode>();
            AddTriviaPieces(trivia, skipped[0].LeadingTrivia);
            var sb = new StringBuilder();
            sb.Append(skipped[0].Text);
            if (skipped[0].TrailingTrivia != null)
            {
                sb.Append(skipped[0].TrailingTrivia!.ToFullString());
            }
            for (int i = 1; i < skipped.Count; i++)
            {
                sb.Append(skipped[i].ToFullString());
            }
            trivia.Add(new XsGreenTrivia(triviaKind, sb.ToString(), markOffset));
            return PrependTrivia(trivia, token);
        }

        // ---------------------------------------------------------------------------------------------------------
        // Checkpoints (a line re-read as a UDC line)
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>
        /// The token array entries <see cref="FoldIntoCurrentToken"/> replaced while a checkpoint is open (index, token before the
        /// fold), oldest first: <see cref="Rewind"/> puts them back, so a line can be parsed again from a checkpoint although the
        /// parse in between folded blank lines or skipped tokens into a token behind it.
        /// </summary>
        private readonly List<KeyValuePair<int, XsGreenToken>> _foldLog = new List<KeyValuePair<int, XsGreenToken>>();

        /// <summary>The number of open checkpoints (<see cref="OpenCheckpoint"/>); folds are logged while it is not zero.</summary>
        private int _openCheckpoints;

        /// <summary>Opens a checkpoint at the cursor; returns the fold log position <see cref="Rewind"/> needs. Close it with <see cref="CloseCheckpoint"/>.</summary>
        private int OpenCheckpoint()
        {
            _openCheckpoints++;
            return _foldLog.Count;
        }

        private void CloseCheckpoint()
        {
            if (--_openCheckpoints == 0)
            {
                _foldLog.Clear();
            }
        }

        /// <summary>Gives the token array its entries at the checkpoint <paramref name="logCount"/> back and moves the cursor to <paramref name="position"/> (before closing the checkpoint).</summary>
        private void Rewind(int position, int logCount)
        {
            for (int i = _foldLog.Count - 1; i >= logCount; i--)
            {
                _tokens[_foldLog[i].Key] = _foldLog[i].Value;
            }
            _foldLog.RemoveRange(logCount, _foldLog.Count - logCount);
            Reset(position);
        }

        /// <summary>Returns <paramref name="token"/> with <paramref name="trivia"/> added in front of its leading trivia.</summary>
        internal static XsGreenToken PrependTrivia(List<GreenNode> trivia, XsGreenToken token)
        {
            if (trivia.Count == 0)
            {
                return token;
            }
            AddTriviaPieces(trivia, token.LeadingTrivia);
            var list = trivia.Count == 1 ? trivia[0] : InternalSyntaxList.List(trivia.ToArray());
            return new XsGreenToken(token.Kind, token.Text, list, token.TrailingTrivia, token.IsMissing, token.IsUnexpected);
        }

        /// <summary>Adds the pieces of a trivia node (a single trivia or a list of trivia) to <paramref name="target"/>.</summary>
        internal static void AddTriviaPieces(List<GreenNode> target, GreenNode? trivia)
        {
            if (trivia == null)
            {
                return;
            }
            if (trivia.IsList)
            {
                for (int i = 0; i < trivia.SlotCount; i++)
                {
                    target.Add(trivia.GetSlot(i)!);
                }
            }
            else
            {
                target.Add(trivia);
            }
        }

        // ---------------------------------------------------------------------------------------------------------
        // Token classification (indexes are token kinds, which equal the XSharpLexer token types)
        // ---------------------------------------------------------------------------------------------------------

        private static readonly bool[] s_softKeywords = CreateKindSet(
            // XSharp.g4 rule keywordsoft (keywords that the parser accepts as identifiers)
            XsSyntaxKind.AUTO, XsSyntaxKind.CHAR, XsSyntaxKind.CONST, XsSyntaxKind.DEFAULT, XsSyntaxKind.GET, XsSyntaxKind.IMPLEMENTS,
            XsSyntaxKind.NEW, XsSyntaxKind.OUT, XsSyntaxKind.REF, XsSyntaxKind.SET, XsSyntaxKind.VALUE, XsSyntaxKind.VIRTUAL,
            XsSyntaxKind.INTERNAL, XsSyntaxKind.ADD, XsSyntaxKind.ARGLIST, XsSyntaxKind.ASCENDING, XsSyntaxKind.ASTYPE,
            XsSyntaxKind.ASYNC, XsSyntaxKind.AWAIT, XsSyntaxKind.BY, XsSyntaxKind.CHECKED, XsSyntaxKind.DESCENDING,
            XsSyntaxKind.DYNAMIC, XsSyntaxKind.EQUALS, XsSyntaxKind.EXTERN, XsSyntaxKind.FIXED, XsSyntaxKind.FROM,
            XsSyntaxKind.GROUP, XsSyntaxKind.INIT, XsSyntaxKind.INTO, XsSyntaxKind.JOIN, XsSyntaxKind.LET, XsSyntaxKind.NAMEOF,
            XsSyntaxKind.OF, XsSyntaxKind.ON, XsSyntaxKind.ORDERBY, XsSyntaxKind.OVERRIDE, XsSyntaxKind.PARAMS,
            XsSyntaxKind.REMOVE, XsSyntaxKind.SELECT, XsSyntaxKind.STACKALLOC, XsSyntaxKind.UNCHECKED, XsSyntaxKind.VAR,
            XsSyntaxKind.VOLATILE, XsSyntaxKind.WHEN, XsSyntaxKind.WHERE, XsSyntaxKind.BINARY, XsSyntaxKind.CURRENCY,
            XsSyntaxKind.DECIMAL, XsSyntaxKind.DATETIME, XsSyntaxKind.NINT, XsSyntaxKind.NUINT, XsSyntaxKind.DELEGATE,
            XsSyntaxKind.ENUM, XsSyntaxKind.GLOBAL, XsSyntaxKind.INHERIT, XsSyntaxKind.STRUCTURE, XsSyntaxKind.RECORD,
            XsSyntaxKind.ALIGN, XsSyntaxKind.CALLBACK, XsSyntaxKind.CLIPPER, XsSyntaxKind.DIM, XsSyntaxKind.DOWNTO,
            XsSyntaxKind.DLLEXPORT, XsSyntaxKind.FASTCALL, XsSyntaxKind.IN, XsSyntaxKind.INIT1, XsSyntaxKind.INIT2,
            XsSyntaxKind.INIT3, XsSyntaxKind.INSTANCE, XsSyntaxKind.PASCAL, XsSyntaxKind.SEQUENCE, XsSyntaxKind.STEP,
            XsSyntaxKind.STRICT, XsSyntaxKind.TO, XsSyntaxKind.THISCALL, XsSyntaxKind.TUPLE, XsSyntaxKind.UPTO,
            XsSyntaxKind.USING, XsSyntaxKind.WINCALL, XsSyntaxKind.WITH, XsSyntaxKind.DEFINE, XsSyntaxKind.TRY,
            XsSyntaxKind.SWITCH, XsSyntaxKind.EVENT, XsSyntaxKind.EXPLICIT, XsSyntaxKind.FIELD, XsSyntaxKind.FOREACH,
            XsSyntaxKind.UNTIL, XsSyntaxKind.PARAMETERS, XsSyntaxKind.YIELD, XsSyntaxKind.MEMVAR, XsSyntaxKind.NOP,
            XsSyntaxKind.PARTIAL, XsSyntaxKind.SEALED, XsSyntaxKind.ABSTRACT, XsSyntaxKind.UNSAFE, XsSyntaxKind.SCOPE,
            XsSyntaxKind.NAMESPACE, XsSyntaxKind.LOCK, XsSyntaxKind.IMPLICIT, XsSyntaxKind.IMPLIED, XsSyntaxKind.INITONLY,
            XsSyntaxKind.PROPERTY, XsSyntaxKind.INTERFACE, XsSyntaxKind.VOSTRUCT, XsSyntaxKind.UNION, XsSyntaxKind.DECLARE,
            XsSyntaxKind.OPERATOR,
            // FoxPro: the M of m.name, which the lexer makes a keyword in FoxPro only and only in front of a '.'
            XsSyntaxKind.FOX_M,
            // FoxPro (R682, R861): the FoxPro keywords of keywordsoft. The lexer makes them keywords in the FoxPro
            // dialect only (XSharpLexerCode vfpKeywords / vfpKeyWordAbbrev), so this changes no other dialect. AND, OR and XOR are also
            // binary operators: the operator loop sees them first behind an operand (GetBinaryPrecedence). Not taken: FOX_NOT (NOT in
            // every dialect; a FoxPro name only where no operand follows, IsFoxNotNameAt) and EACH (the lexer keeps it a keyword only
            // behind FOR, where it is the FOR EACH keyword).
            XsSyntaxKind.THISFORM, XsSyntaxKind.THISACCESS, XsSyntaxKind.HELPSTRING, XsSyntaxKind.OLEPUBLIC, XsSyntaxKind.EXCLUDE,
            XsSyntaxKind.NOINIT, XsSyntaxKind.FOX_AND, XsSyntaxKind.FOX_OR, XsSyntaxKind.FOX_XOR, XsSyntaxKind.THEN,
            XsSyntaxKind.FOX_CAST);

        private static bool[] CreateKindSet(params XsSyntaxKind[] kinds)
        {
            var set = new bool[(int)XsSyntaxKind.LAST + 1];
            foreach (var kind in kinds)
            {
                set[(int)kind] = true;
            }
            return set;
        }

        private static bool InSet(bool[] set, XsSyntaxKind kind) => (int)kind < set.Length && set[(int)kind];

        /// <summary>ID or a keyword the X# parser accepts as an identifier (rule keywordsoft).</summary>
        internal static bool IsIdentifierLike(XsSyntaxKind kind) => kind == XsSyntaxKind.ID || InSet(s_softKeywords, kind);

        /// <summary>Native and xBase type keywords (INT, STRING, ARRAY, ...), except REF which lexes in that range.</summary>
        internal static bool IsTypeKeyword(XsSyntaxKind kind)
            => kind > XsSyntaxKind.FIRST_TYPE && kind < XsSyntaxKind.LAST_TYPE && kind != XsSyntaxKind.REF;

        /// <summary>Any keyword token (between FIRST_KEYWORD and LAST_KEYWORD, or a type keyword); excludes the marker kinds.</summary>
        internal static bool IsKeyword(XsSyntaxKind kind)
            => (kind > XsSyntaxKind.FIRST_KEYWORD && kind < XsSyntaxKind.LAST_KEYWORD
                && kind != XsSyntaxKind.FIRST_POSITIONAL_KEYWORD && kind != XsSyntaxKind.LAST_POSITIONAL_KEYWORD
                && kind != XsSyntaxKind.FIRST_TYPE && kind != XsSyntaxKind.LAST_TYPE);

        /// <summary>Literal tokens (rule literalValue): constants and the NIL / NULL_xxx keywords.</summary>
        internal static bool IsLiteral(XsSyntaxKind kind)
            => (kind > XsSyntaxKind.FIRST_CONSTANT && kind < XsSyntaxKind.LAST_CONSTANT)
            || (kind > XsSyntaxKind.FIRST_NULL && kind < XsSyntaxKind.LAST_NULL);
    }
}
