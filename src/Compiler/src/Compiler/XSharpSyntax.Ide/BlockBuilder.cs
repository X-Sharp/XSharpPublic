//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using static XSharp.Syntax.Ide.XsParserConventions;

namespace XSharp.Syntax.Ide
{
    /// <summary>
    /// Builds <see cref="IdeFile.Blocks"/> as XsParser.Parse(tokens, TRUE, FALSE) fills its BlockList (ParseBlock,
    /// ParseBlockStart, ParsePPLine), in the order of the opening tokens.
    /// </summary>
    /// <remarks>
    /// <list type="bullet">
    /// <item>Statement blocks from the IF, [DO] WHILE, FOR, FOREACH, DO CASE, TRY, BEGIN SEQUENCE, REPEAT, [BEGIN | DO] SWITCH,
    /// BEGIN LOCK / USING / FIXED / SCOPE / CHECKED / UNCHECKED / UNSAFE and WITH nodes: the opening keyword, the middle clauses
    /// (ELSEIF, ELSE, CASE, OTHERWISE, CATCH, RECOVER, FINALLY) and the END clause (UNTIL for REPEAT) as children. A two-word
    /// opening keyword (DO WHILE, DO CASE, BEGIN SEQUENCE, BEGIN SWITCH, DO SWITCH, BEGIN LOCK, FoxPro FOR EACH, ...) also lists its second token
    /// as the first child (quirk Q8, mirrored). A two-word END (END IF, END DO, END TRY, END SWITCH, END LOCK, ...) adds both of
    /// its tokens. EXIT and LOOP (the exit and loop statements of the new tree) are children of the innermost loop (REPEAT is
    /// one, SWITCH is not). Q56, not reproduced: a lone END closing a WITH is its END child (XsParser closes WITH only with END
    /// WITH or ENDWITH).</item>
    /// <item>Accessor blocks: the keyword of every multi-line accessor (GET, SET, INIT, ADD, REMOVE on a line of their own,
    /// also GET =&gt; expr) opens a block; END GET / END SET / END INIT / END ADD / END REMOVE add both tokens as children.</item>
    /// <item>Preprocessor blocks from the preprocessor lines: #region, #ifdef, #ifndef, #if and #text open one, #else is
    /// a child, #endregion, #endif and #endtext close it.</item>
    /// </list>
    /// Closed is true when a block has children, CanJump is true for the loops (XFormattingRule jump targets).
    /// Not reproduced (XsParser bugs, Q14): no block for FOR LOCAL / FOR IMPLIED /
    /// FOR LOCAL IMPLIED, and no end child for ENDFOR / END FOR. Q54, not reproduced: XsParser's VS lexer makes ENDTRY, ENDSEQUENCE and ENDFOR end
    /// keywords in every dialect, the compiler's lexer only in the dialects that have them (FoxPro, Xbase++); in Core and VO they are identifiers here, so they
    /// close no block and add no child.
    /// The memvar and FIELD statements are statements of the tree and open no block; lines the new parser does not model (a user-defined command) are
    /// UDC statements and open none either, except a TEXT command's text block (XsParser's PP_text block with its PP_endtext,
    /// <see cref="AddTextBlock"/>), and in FoxPro the Scan block of SCAN ... ENDSCAN / END SCAN (<see cref="AddScanBlock"/>).
    /// </remarks>
    internal sealed class BlockBuilder
    {
        private readonly XsSyntaxTree _tree;
        private readonly SourceText _text;
        private readonly List<IdeBlock> _blocks = new List<IdeBlock>();
        private readonly List<IdeBlock> _open = new List<IdeBlock>();

        private readonly List<UdcStatementSyntax> _udcStatements;

        // BuildMember of a container: its members have fragments of their own and are not visited
        private readonly SyntaxNode _excludeMembersOf;

        // F-R16: FoxPro only (SCAN blocks); the open SCAN blocks, innermost last
        private readonly bool _foxPro;
        private readonly List<IdeBlock> _openScans = new List<IdeBlock>();

        private BlockBuilder(XsSyntaxTree tree, List<UdcStatementSyntax> udcStatements, SyntaxNode excludeMembersOf)
        {
            _tree = tree;
            _text = tree.Text;
            _udcStatements = udcStatements;
            _excludeMembersOf = excludeMembersOf;
            _foxPro = tree.Options.Dialect == XSharpDialect.FoxPro;
        }

        /// <param name="udcStatements">When not null, receives every UDC statement the walk reaches (text commands included), in visit order.</param>
        /// <param name="directiveStarts">When not null, receives the start of each directive of <see cref="Directives"/>, in document order.</param>
        public static List<IdeBlock> Build(XsSyntaxTree tree, TreeScan scan, List<UdcStatementSyntax> udcStatements, List<int> directiveStarts = null)
        {
            var builder = new BlockBuilder(tree, udcStatements, null);
            builder.Walk(tree.Root);
            var directives = Directives(scan);
            directiveStarts?.AddRange(directives.ConvertAll(d => d.Start));
            return Join(builder.ClosedBlocks(), PreprocessorBlocks(tree.Text, directives));
        }

        /// <summary>
        /// The statement blocks of one member, in visit order, Closed set; without the members of a container when
        /// <paramref name="excludeMembers"/> is set. The walk's open blocks never outlive a member, so a member's blocks do not
        /// depend on the members before it.
        /// </summary>
        /// <param name="udcStatements">As for <see cref="Build"/>.</param>
        public static List<IdeBlock> BuildMember(XsSyntaxTree tree, SyntaxNode member, bool excludeMembers, List<UdcStatementSyntax> udcStatements)
        {
            var builder = new BlockBuilder(tree, udcStatements, excludeMembers ? member : null);
            builder.Walk(member);
            return builder.ClosedBlocks();
        }

        /// <summary>
        /// The blocks of a tree as <see cref="Build"/> returns them, in the order of their opening tokens: the statement blocks
        /// (in visit order) and the preprocessor blocks.
        /// </summary>
        public static List<IdeBlock> Join(IEnumerable<IdeBlock> statementBlocks, IEnumerable<IdeBlock> preprocessorBlocks)
            => statementBlocks.Concat(preprocessorBlocks).OrderBy(b => b.Token.Start).ToList();

        /// <summary>A block is closed when it has children; a statement block gets no child after its walk.</summary>
        private List<IdeBlock> ClosedBlocks()
        {
            foreach (var block in _blocks)
            {
                block.Closed = block.Children.Count > 0;
            }
            return _blocks;
        }

        // ---- statement blocks ----

        // the steps that Visit scheduled for the node it visited, in walk order: a SyntaxNode to visit or an Action to run
        private readonly List<object> _pending = new List<object>();

        /// <summary>
        /// The walk from <paramref name="root"/> in source order, without recursion (300 nested IF blocks overflowed a 1 MB
        /// stack in the recursive walk, and an overflow ends VS). It keeps its own stack of steps: <see cref="Visit"/> handles one node
        /// and schedules what follows it (<see cref="Then(SyntaxNode)"/>, <see cref="Then(Action)"/>): its child nodes, and the
        /// children and the close of the blocks it opened, which must come after the statements in between. The steps of a node
        /// run before those of its later siblings, so the order of the recursive walk is kept: blocks, children and the UDC
        /// statements in visit order.
        /// </summary>
        private void Walk(SyntaxNode root)
        {
            var steps = new Stack<object>();
            steps.Push(root);
            while (steps.Count > 0)
            {
                var step = steps.Pop();
                if (step is Action action)
                {
                    action();
                    continue;
                }
                Visit((SyntaxNode)step);
                for (int i = _pending.Count - 1; i >= 0; i--)
                {
                    steps.Push(_pending[i]);
                }
                _pending.Clear();
            }
        }

        /// <summary>Schedules a visit of <paramref name="node"/> after the steps scheduled before it.</summary>
        private void Then(SyntaxNode node) => _pending.Add(node);

        /// <summary>Schedules <paramref name="action"/> after the steps scheduled before it (and after everything those visits schedule).</summary>
        private void Then(Action action) => _pending.Add(action);

        /// <summary>
        /// One node of <see cref="Walk"/>: what it adds at once (a block it opens, a jump, a text block), and the steps that follow
        /// it, scheduled in order.
        /// </summary>
        private void Visit(SyntaxNode node)
        {
            if (_udcStatements != null && node is UdcStatementSyntax udc)
            {
                _udcStatements.Add(udc);
            }
            switch (node)
            {
                case IfStatementSyntax s:
                    {
                        var block = Open(s.IfKeyword, default, false);
                        Then(s.Statements);
                        foreach (var clause in s.ElseIfClauses)
                        {
                            Then(() => Child(block, clause.ElseIfKeyword));
                            Then(clause.Statements);
                        }
                        if (s.ElseClause != null)
                        {
                            Then(() => Child(block, s.ElseClause.ElseKeyword));
                            Then(s.ElseClause.Statements);
                        }
                        Then(() => Close(block, s.End));
                        return;
                    }
                case DoWhileStatementSyntax s:
                    {
                        // DO WHILE: Do While with WHILE as first child; WHILE alone: While
                        var block = Present(s.DoKeyword) ? Open(s.DoKeyword, s.WhileKeyword, true) : Open(s.WhileKeyword, default, true);
                        Then(s.Statements);
                        Then(() => Close(block, s.End));
                        return;
                    }
                case ForStatementSyntax s:
                    {
                        var block = Open(s.ForKeyword, default, true);
                        Then(s.Statements);
                        Then(() => Close(block, s.End));
                        return;
                    }
                case ForeachStatementSyntax s:
                    {
                        // FOREACH: a Foreach block; FOR EACH (FoxPro, two keywords): a "For Each" block at FOR with EACH as its first child,
                        // the two-word start of Q8 as XsParser files it
                        var block = Present(s.ForeachKeyword) ? Open(s.ForeachKeyword, default, true) : Open(s.ForKeyword, s.EachKeyword, true);
                        Then(s.Statements);
                        Then(() => Close(block, s.End));
                        return;
                    }
                case DoCaseStatementSyntax s:
                    {
                        var block = Open(s.DoKeyword, s.CaseKeyword, false);
                        foreach (var clause in s.CaseClauses)
                        {
                            Then(() => Child(block, clause.CaseKeyword));
                            Then(clause.Statements);
                        }
                        if (s.OtherwiseClause != null)
                        {
                            Then(() => Child(block, s.OtherwiseClause.OtherwiseKeyword));
                            Then(s.OtherwiseClause.Statements);
                        }
                        Then(() => Close(block, s.End));
                        return;
                    }
                case TryStatementSyntax s:
                    {
                        // FormattingRules TRY,CATCH,MIDDLE / TRY,FINALLY,MIDDLE / TRY,END TRY? / TRY,ENDTRY
                        var block = Open(s.TryKeyword, default, false);
                        Then(s.Block);
                        foreach (var clause in s.Catches)
                        {
                            Then(() => Child(block, clause.CatchKeyword));
                            Then(clause.Block);
                        }
                        VisitFinally(block, s.Finally);
                        Then(() => Close(block, s.End));
                        return;
                    }
                case SequenceStatementSyntax s:
                    {
                        // BEGIN SEQUENCE,RECOVER,MIDDLE / BEGIN SEQUENCE,FINALLY,MIDDLE / BEGIN SEQUENCE,END SEQUENCE? / ENDSEQUENCE;
                        // the two-word start lists SEQUENCE as its first child (Q8)
                        var block = Open(s.BeginKeyword, s.SequenceKeyword, false);
                        Then(s.Block);
                        if (s.Recover != null)
                        {
                            Then(() => Child(block, s.Recover.RecoverKeyword));
                            Then(s.Recover.Block);
                        }
                        VisitFinally(block, s.Finally);
                        Then(() => Close(block, s.End));
                        return;
                    }
                case RepeatStatementSyntax s:
                    {
                        // REPEAT,UNTIL / REPEAT,EXIT,JUMP / REPEAT,LOOP,JUMP: a jump target closed by its UNTIL
                        var block = Open(s.RepeatKeyword, default, true);
                        Then(s.Block);
                        Then(() => Close(block, s.UntilKeyword));
                        return;
                    }
                case SwitchStatementSyntax s:
                    {
                        // BEGIN? SWITCH,CASE / OTHERWISE,CASE MIDDLE / END SWITCH?; DO SWITCH the same: SWITCH alone is "Switch", BEGIN
                        // SWITCH and DO SWITCH list SWITCH as their first child (Q8); no jump target
                        var block = Present(s.BeginKeyword) ? Open(s.BeginKeyword, s.SwitchKeyword, false) : Open(s.SwitchKeyword, default, false);
                        foreach (var section in s.Sections)
                        {
                            Then(() => Child(block, section.Kind() == XsSyntaxKind.OtherwiseSwitchSection ? section.OtherwiseKeyword : section.CaseKeyword));
                            Then(section.Block);
                        }
                        Then(() => Close(block, s.End));
                        return;
                    }
                case BlockStatementSyntax s:
                    {
                        // BEGIN LOCK,END LOCK? / BEGIN USING,END USING? / BEGIN FIXED / SCOPE / CHECKED / UNCHECKED / UNSAFE, END ...?:
                        // the keyword after BEGIN is the first child (Q8)
                        var block = Open(s.BeginKeyword, s.Keyword, false);
                        Then(s.Block);
                        Then(() => Close(block, s.End));
                        return;
                    }
                case WithStatementSyntax s:
                    {
                        // WITH,END WITH / WITH,ENDWITH. Q56: a lone END (XSharp.g4 END WITH?) is the END child too; XsParser adds none
                        var block = Open(s.WithKeyword, default, false);
                        Then(s.Block);
                        Then(() => Close(block, s.End));
                        return;
                    }
                case LocalFunctionStatementSyntax s:
                    {
                        // a local function opens no block; the blocks around it are not open inside it (an EXIT there does not jump
                        // out of it). Q61, not reproduced: XsParser clears its block stack at every entity and END line of an entity,
                        // so a block open around a local function loses its later children (LOOP, ENDDO, ...)
                        var outer = _open.ToList();
                        _open.Clear();
                        Then(s.Body);
                        Then(() =>
                        {
                            _open.Clear();
                            _open.AddRange(outer);
                        });
                        return;
                    }
                case JumpStatementSyntax s when s.RawKind is (int)XsSyntaxKind.ExitStatement or (int)XsSyntaxKind.LoopStatement:
                    AddJump(s.Keyword);
                    return;
                case UdcStatementSyntax s when IsTextStatement(s):
                    AddTextBlock(s);
                    return;
                case UdcStatementSyntax s when _foxPro && s.Tokens.Count > 0 && AddScanBlock(s):
                    return;
                case AccessorDeclarationSyntax s when s.Eos.RawKind != 0:
                    {
                        // a multi-line accessor (line accessors have no Eos): its keyword opens a block (XsParser.ParseBlockStart,
                        // FormattingRules GET,END GET,ACCESSOR ...); XsParser closes it only with END followed by the
                        // same keyword (KeywordMatchesBlock), another accessor's END line adds no child. Q42: a lone END closes the accessor too
                        // (XSharp.g4 END Key2=GET?), the block gets the END as its one child; XsParser adds none
                        var block = Open(s.Keyword, default, false);
                        if (s.Body != null)
                        {
                            Then(s.Body);
                        }
                        Then(() =>
                        {
                            _open.Remove(block);
                            var end = s.End;
                            if (end != null && !end.EndKeyword.IsMissing)
                            {
                                var trailing = end.TrailingToken;
                                if (trailing.RawKind == s.Keyword.RawKind)
                                {
                                    AddEndChildren(block, end.EndKeyword, trailing);
                                }
                                else if (!Present(trailing) || trailing.Kind() == XsSyntaxKind.EOS)
                                {
                                    Child(block, end.EndKeyword);
                                }
                            }
                        });
                        return;
                    }
            }
            if (node is ExpressionSyntax)
            {
                // an expression opens no block, but the statement blocks of its codeblocks, lambdas and anonymous methods can; a long
                // operator chain nests one node per operand, so its nodes are walked without recursion (DescendantNodes
                // keeps its own stack) and only those statement blocks are visited
                foreach (var block in node.DescendantNodes(n => n is not StatementBlockSyntax).OfType<StatementBlockSyntax>())
                {
                    Then(block);
                }
                return;
            }
            bool excludeMembers = node == _excludeMembersOf;
            foreach (var child in node.ChildNodes())
            {
                if (!(excludeMembers && child is MemberDeclarationSyntax))
                {
                    Then(child);
                }
            }
            if (_foxPro && node is StatementBlockSyntax)
            {
                // a SCAN without its end does not outlive the statement list it stands in (so never a member: XsParser clears its
                // blocks at every entity, and a member's blocks do not depend on the members before it)
                int depth = _openScans.Count;
                Then(() => _openScans.RemoveRange(depth, _openScans.Count - depth));
            }
        }

        /// <summary>
        /// FoxPro SCAN ... ENDSCAN / END SCAN, the FoxProCmd.xh commands the new tree keeps as UDC statements, is the Scan
        /// block XsParser builds from its formatting rules SCAN,ENDSCAN and SCAN,END SCAN: the SCAN line opens a block (keyword Scan, every
        /// token UDC_KEYWORD as XsParser's UDC marking types it, no jump target), an ENDSCAN line closes the innermost open one with an
        /// EndScan child, an END SCAN line with two End Scan children. False for any other UDC statement.
        /// </summary>
        private bool AddScanBlock(UdcStatementSyntax statement)
        {
            var tokens = statement.Tokens;
            var first = tokens[0].Kind();
            if (first == XsSyntaxKind.SCAN)
            {
                var block = new IdeBlock
                {
                    Keyword = KeywordName((int)XsSyntaxKind.SCAN, 0),
                    Token = IdeTokenOf(_text, (int)XsSyntaxKind.UDC_KEYWORD, tokens[0].SpanStart),
                };
                _blocks.Add(block);
                _openScans.Add(block);
                return true;
            }
            bool endScan = first == XsSyntaxKind.ENDSCAN;
            bool endPair = first == XsSyntaxKind.END && tokens.Count > 1 && tokens[1].Kind() == XsSyntaxKind.SCAN;
            if (!endScan && !endPair)
            {
                return false;
            }
            if (_openScans.Count > 0)
            {
                var block = _openScans[_openScans.Count - 1];
                _openScans.RemoveAt(_openScans.Count - 1);
                var name = endScan ? KeywordName((int)XsSyntaxKind.ENDSCAN, 0) : KeywordName((int)XsSyntaxKind.END, (int)XsSyntaxKind.SCAN);
                block.Children.Add(new IdeBlockChild { Keyword = name, Token = IdeTokenOf(_text, (int)XsSyntaxKind.UDC_KEYWORD, tokens[0].SpanStart) });
                if (endPair)
                {
                    block.Children.Add(new IdeBlockChild { Keyword = name, Token = IdeTokenOf(_text, (int)XsSyntaxKind.UDC_KEYWORD, tokens[1].SpanStart) });
                }
            }
            return true;
        }

        /// <summary>A new block; a second keyword token (DO WHILE, DO CASE) is also its first child (Q8).</summary>
        private IdeBlock Open(SyntaxToken keyword, SyntaxToken second, bool canJump)
        {
            bool twoWords = Present(second);
            var block = new IdeBlock
            {
                Keyword = KeywordName(keyword.RawKind, twoWords ? second.RawKind : 0),
                Token = IdeTokenOf(_text, keyword),
                CanJump = canJump,
            };
            if (twoWords)
            {
                block.Children.Add(new IdeBlockChild { Keyword = block.Keyword, Token = IdeTokenOf(_text, second) });
            }
            _blocks.Add(block);
            _open.Add(block);
            return block;
        }

        /// <summary>The FINALLY clause of a TRY or BEGIN SEQUENCE: schedules a middle child, then its statements.</summary>
        private void VisitFinally(IdeBlock block, FinallyClauseSyntax clause)
        {
            if (clause != null)
            {
                Then(() => Child(block, clause.FinallyKeyword));
                Then(clause.Block);
            }
        }

        /// <summary>A middle or end keyword as a child of the block; a missing (or absent) keyword adds none.</summary>
        private void Child(IdeBlock block, SyntaxToken keyword)
        {
            if (Present(keyword))
            {
                block.Children.Add(new IdeBlockChild { Keyword = KeywordName(keyword.RawKind, 0), Token = IdeTokenOf(_text, keyword) });
            }
        }

        /// <summary>
        /// The END clause as the last child: END followed by a keyword (END IF, END DO, END CASE, ...) is a two-word keyword
        /// and adds both tokens; every other end keyword (ENDIF, ENDDO, NEXT [i], a lone END) is one child.
        /// </summary>
        private void Close(IdeBlock block, EndClauseSyntax end)
        {
            var keyword = end?.EndKeyword ?? default;
            var trailing = end?.TrailingToken ?? default;
            if (Present(keyword) && keyword.Kind() == XsSyntaxKind.END && Present(trailing) && IsKeyword(trailing.Kind())
                && trailing.Kind() != XsSyntaxKind.VAR)
            {
                _open.Remove(block);
                AddEndChildren(block, keyword, trailing);
                return;
            }
            Close(block, keyword);
        }

        /// <summary>
        /// A one-token end of a block (ENDIF, NEXT, a lone END, the UNTIL of a REPEAT): the block is no longer open (no later EXIT or
        /// LOOP goes to it) and a present keyword is its last child.
        /// </summary>
        private void Close(IdeBlock block, SyntaxToken keyword)
        {
            _open.Remove(block);
            Child(block, keyword);
        }

        /// <summary>A two-word END (END IF, END GET, ...): both tokens are children, named after the pair.</summary>
        private void AddEndChildren(IdeBlock block, SyntaxToken end, SyntaxToken trailing)
        {
            var name = KeywordName(end.RawKind, trailing.RawKind);
            block.Children.Add(new IdeBlockChild { Keyword = name, Token = IdeTokenOf(_text, end) });
            block.Children.Add(new IdeBlockChild { Keyword = name, Token = IdeTokenOf(_text, trailing) });
        }

        /// <summary>
        /// The parser made a text block of <paramref name="statement"/> (F4: the parser's decision, no word test of its own): its tokens
        /// hold the EOS of a text line (only XsLanguageParser.ParseTextBlock puts one there); a statement without text lines (the text
        /// ended at once, at a member boundary or the end of the file) is one when the oracle's answer for it, as the parser asked it,
        /// starts a text block (asked only when its first word is a text rule's word, IXsUdcOracle.IsTextWord).
        /// </summary>
        private bool IsTextStatement(UdcStatementSyntax statement)
        {
            var tokens = statement.Tokens;
            if (tokens.Count == 0 || _tree.UdcOracle == null)
            {
                return false;
            }
            foreach (var token in tokens)
            {
                if (token.Kind() == XsSyntaxKind.EOS)
                {
                    return true;
                }
            }
            return _tree.UdcOracle.IsTextWord(tokens[0].Text, tokens[0].SpanStart)
                && XsIdeAdapter.AskStatement(_tree, statement)?.StartsText == true;
        }

        /// <summary>
        /// The text block of a TEXT command (a UdcStatement the parser made a text block of, <see cref="IsTextStatement"/>)
        /// is XsParser's PP_text block at the command word (its UDC marking types it PP_TEXT), closed by the
        /// PP_endtext child at the ENDTEXT that ends the text (the first token of the statement's last line, or an ENDTEXT behind a line
        /// continuation, as the preprocessor's text mode finds it). Without ENDTEXT (the text ends at a member boundary) the block stays
        /// open. Q74, not reproduced: XsParser does not see an ENDTEXT behind a line continuation (C947), its block stays open.
        /// </summary>
        private void AddTextBlock(UdcStatementSyntax statement)
        {
            var tokens = statement.Tokens;
            var block = new IdeBlock
            {
                Keyword = KeywordName((int)XsSyntaxKind.PP_TEXT, 0),
                Token = IdeTokenOf(_text, (int)XsSyntaxKind.PP_TEXT, tokens[0].SpanStart),
            };
            _blocks.Add(block);
            // the text ends on the statement's last body line (the tokens behind its last inner EOS): at its first token when that starts
            // with ENDTEXT, else at an ENDTEXT behind a line continuation inside that logical line; a text that ended at a member
            // boundary (or a command without body lines) has none
            int last = -1;
            for (int i = tokens.Count - 1; i >= 0; i--)
            {
                if (tokens[i].Kind() == XsSyntaxKind.EOS)
                {
                    last = i;
                    break;
                }
            }
            if (last < 0)
            {
                return;
            }
            for (int i = last + 1; i < tokens.Count; i++)
            {
                var token = tokens[i];
                bool end = i == last + 1
                    ? token.Text.StartsWith("ENDTEXT", System.StringComparison.OrdinalIgnoreCase)
                    : string.Equals(token.Text, "ENDTEXT", System.StringComparison.OrdinalIgnoreCase)
                        && tokens[i - 1].TrailingTrivia.Any(t => t.Kind() == XsSyntaxKind.LineContinuationTrivia);
                if (end)
                {
                    block.Children.Add(new IdeBlockChild
                    {
                        Keyword = KeywordName((int)XsSyntaxKind.PP_ENDTEXT, 0),
                        Token = IdeTokenOf(_text, (int)XsSyntaxKind.PP_ENDTEXT, token.SpanStart),
                    });
                    return;
                }
            }
        }

        /// <summary>EXIT / LOOP: a child of the innermost enclosing loop (XsParser.ParseBlock, IsJumpKeyword).</summary>
        private void AddJump(SyntaxToken keyword)
        {
            for (int i = _open.Count - 1; i >= 0; i--)
            {
                if (_open[i].CanJump)
                {
                    Child(_open[i], keyword);
                    return;
                }
            }
        }

        // ---- preprocessor blocks (XsParser.ParsePPLine) ----

        /// <summary>Type and start of the directive token (the first parsed token) of each preprocessor line of <paramref name="scan"/>, in document order.</summary>
        public static List<(int Type, int Start)> Directives(TreeScan scan)
        {
            var result = new List<(int Type, int Start)>();
            for (int i = 0; i < scan.Items.Count; i++)
            {
                if (scan.Items[i].Kind != XsSyntaxKind.PreprocessorLineTrivia)
                {
                    continue;
                }
                var tokens = scan.TokensOf(i);
                int index = tokens.FindIndex(t => t.IsParsed);
                if (index >= 0)
                {
                    result.Add((tokens[index].Type, tokens[index].Start));
                }
            }
            return result;
        }

        /// <summary>The preprocessor blocks paired from the <paramref name="directives"/> of a whole tree in document order, Closed set.</summary>
        public static List<IdeBlock> PreprocessorBlocks(SourceText text, IEnumerable<(int Type, int Start)> directives)
        {
            var blocks = new List<IdeBlock>();
            var stack = new Stack<IdeBlock>();
            foreach (var (type, start) in directives)
            {
                switch ((XsSyntaxKind)type)
                {
                    case XsSyntaxKind.PP_REGION:
                    case XsSyntaxKind.PP_IFDEF:
                    case XsSyntaxKind.PP_IFNDEF:
                    case XsSyntaxKind.PP_IF:
                    case XsSyntaxKind.PP_TEXT:
                        var block = new IdeBlock { Keyword = KeywordName(type, 0), Token = IdeTokenOf(text, type, start) };
                        blocks.Add(block);
                        stack.Push(block);
                        break;
                    case XsSyntaxKind.PP_ENDREGION:
                    case XsSyntaxKind.PP_ENDTEXT:
                    case XsSyntaxKind.PP_ENDIF:
                        if (stack.Count > 0)
                        {
                            stack.Pop().Children.Add(PreprocessorChild(text, type, start));
                        }
                        break;
                    case XsSyntaxKind.PP_ELSE:
                        if (stack.Count > 0)
                        {
                            stack.Peek().Children.Add(PreprocessorChild(text, type, start));
                        }
                        break;
                }
            }
            foreach (var block in blocks)
            {
                block.Closed = block.Children.Count > 0;
            }
            return blocks;
        }

        private static IdeBlockChild PreprocessorChild(SourceText text, int type, int start)
            => new IdeBlockChild { Keyword = KeywordName(type, 0), Token = IdeTokenOf(text, type, start) };
    }
}
