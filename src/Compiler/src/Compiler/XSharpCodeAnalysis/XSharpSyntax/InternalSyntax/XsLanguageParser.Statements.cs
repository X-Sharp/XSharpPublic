//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Linq;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.Syntax.InternalSyntax;
using GreenNode = Microsoft.CodeAnalysis.GreenNode;

namespace XSharp.Syntax.InternalSyntax
{
    // Statements: XSharp.g4 rule 'statement' (lines 596..700), 'localdecl' (748..763) and 'localvar' (765).
    // A statement is dispatched on its first token (the token after the previous EOS).
    internal sealed partial class XsLanguageParser
    {
        /// <summary>
        /// Terminator predicates of the statement blocks being parsed, innermost last. A block stops at a token that
        /// ends ANY enclosing block, so a missing ENDIF does not swallow the ENDDO of the loop around it.
        /// </summary>
        private readonly List<Func<XsSyntaxKind, bool>> _blockTerminators = new List<Func<XsSyntaxKind, bool>>();

        /// <summary>
        /// Parses statements until end of file or until <see cref="CurrentBlockEndKind"/> satisfies
        /// <paramref name="isTerminator"/> or the terminator of an enclosing block. The terminator is not consumed. Takes
        /// <paramref name="levels"/> nesting levels (<see cref="MaxNestingDepth"/>). With <paramref name="suspends"/> the statement of the
        /// block awaits by itself (FOREACH AWAIT, BEGIN USING AWAIT): it counts as an AWAIT in the block, also when the block is empty.
        /// </summary>
        public StatementBlockSyntax ParseStatementBlock(Func<XsSyntaxKind, bool> isTerminator, int levels = BlockLevels, bool suspends = false)
        {
            int suspendLevels = (levels == BlockLevels ? SuspendBlockLevels : SuspendGuardedBlockLevels) - levels;
            EnterLevel(levels);
            _suspendLevels += suspendLevels;
            try
            {
                if (suspends)
                {
                    CheckSuspendLevels();
                }
                return ParseStatementBlockCore(isTerminator);
            }
            finally
            {
                _suspendLevels -= suspendLevels;
                LeaveLevel(levels);
            }
        }

        private StatementBlockSyntax ParseStatementBlockCore(Func<XsSyntaxKind, bool> isTerminator)
        {
            _blockTerminators.Add(isTerminator);
            _blockStarts.Add(_index);
            var statements = _pool.Allocate<StatementSyntax>();
            try
            {
                while (!IsAtEnd && !IsAtBlockTerminator())
                {
                    int start = _index;
                    statements.Add(ParseStatement());
                    if (_index == start)
                    {
                        break;      // safety net, ParseStatement always consumes at least one token when not at end of file
                    }
                }
                return XsSyntaxFactory.StatementBlock(_pool.ToListAndFree(statements));
            }
            finally
            {
                _blockTerminators.RemoveAt(_blockTerminators.Count - 1);
                _blockStarts.RemoveAt(_blockStarts.Count - 1);
            }
        }

        /// <summary>
        /// The index of the first token of each statement block being parsed, innermost last (parallel to <see cref="_blockTerminators"/>):
        /// where ANTLR's statementBlock context starts, at which its HasMemVars predicate reads the memvar option in Compiler mode
        /// (<see cref="HasMemvarsAtBlockStart"/>).
        /// </summary>
        private readonly List<int> _blockStarts = new List<int>();

        /// <summary>The kind the block terminator predicates see at the cursor: <see cref="CurrentBlockEndKind"/>, UNTIL only as the UNTIL line.</summary>
        private XsSyntaxKind BlockEndKindAtCursor()
        {
            var kind = CurrentBlockEndKind();
            if (kind == XsSyntaxKind.UNTIL && !IsUntilClause())
            {
                kind = XsSyntaxKind.ID;     // 'until := 1' inside a REPEAT body: a name (keywordsoft), not the UNTIL line
            }
            return kind;
        }

        private bool IsAtBlockTerminator()
        {
            var kind = BlockEndKindAtCursor();
            for (int i = _blockTerminators.Count - 1; i >= 0; i--)
            {
                if (_blockTerminators[i](kind))
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>
        /// The kind the block terminator predicates see for the current token. For END followed by a keyword the
        /// two-token form is mapped to the one-token kind (END IF → ENDIF, END DO / END WHILE → ENDDO, END CASE → ENDCASE,
        /// END FOR → ENDFOR, END CLASS → ENDCLASS, END FUNCTION → ENDFUNC, END PROCEDURE → ENDPROC, END SEQUENCE →
        /// ENDSEQUENCE, END TRY → ENDTRY, END WITH → ENDWITH). A bare END (followed by EOS) is END. For END followed by
        /// any other token (END METHOD, END SWITCH, ...) the kind of that second token is returned, so an entity body
        /// can stop at "END METHOD" and at "METHOD" with the same predicate. Any other token returns its own kind.
        /// </summary>
        internal XsSyntaxKind CurrentBlockEndKind()
        {
            var kind = CurrentKind;
            if (kind != XsSyntaxKind.END)
            {
                return kind;
            }
            var next = PeekKind(1);
            switch (next)
            {
                case XsSyntaxKind.EOS:
                case XsSyntaxKind.EndOfFileToken:
                    return XsSyntaxKind.END;
                case XsSyntaxKind.IF:
                    return XsSyntaxKind.ENDIF;
                case XsSyntaxKind.DO:
                case XsSyntaxKind.WHILE:
                    return XsSyntaxKind.ENDDO;
                case XsSyntaxKind.CASE:
                    return XsSyntaxKind.ENDCASE;
                case XsSyntaxKind.FOR:
                    return XsSyntaxKind.ENDFOR;
                case XsSyntaxKind.CLASS:
                    return XsSyntaxKind.ENDCLASS;
                case XsSyntaxKind.FUNCTION:
                    return XsSyntaxKind.ENDFUNC;
                case XsSyntaxKind.PROCEDURE:
                    return XsSyntaxKind.ENDPROC;
                case XsSyntaxKind.SEQUENCE:
                    return XsSyntaxKind.ENDSEQUENCE;
                case XsSyntaxKind.TRY:
                    return XsSyntaxKind.ENDTRY;
                case XsSyntaxKind.WITH:
                    return XsSyntaxKind.ENDWITH;
                default:
                    return next;
            }
        }

        /// <summary>
        /// The end line of a block: END/ENDIF/ENDDO/NEXT/... with an optional second token (END IF, NEXT i) and the EOS.
        /// When <see cref="CurrentBlockEndKind"/> is not one of <paramref name="endKinds"/>, the end clause is missing
        /// (its keyword is a missing <paramref name="missingKind"/>) and nothing is consumed.
        /// </summary>
        internal EndClauseSyntax ParseEndClause(XsSyntaxKind missingKind, params XsSyntaxKind[] endKinds)
            => ParseEndClause(missingKind, Array.IndexOf(endKinds, CurrentBlockEndKind()) >= 0);

        /// <summary>
        /// The end line of a block whose END line <paramref name="isEnd"/> recognises from <see cref="CurrentBlockEndKind"/> (the END
        /// [keyword] blocks of <see cref="IsEndLineOf"/>: SWITCH, BEGIN LOCK, BEGIN USING, ...; the predicates check the END token).
        /// </summary>
        private EndClauseSyntax ParseEndClause(XsSyntaxKind missingKind, Func<XsSyntaxKind, bool> isEnd)
            => ParseEndClause(missingKind, isEnd(CurrentBlockEndKind()));

        /// <summary>
        /// The end line at the cursor when <paramref name="atEnd"/>: its keyword, an optional second token (END IF, NEXT i) and the EOS
        /// (tokens behind them are skipped by the EOS); otherwise a missing <paramref name="missingKind"/> and a missing EOS, and
        /// nothing is consumed.
        /// </summary>
        private EndClauseSyntax ParseEndClause(XsSyntaxKind missingKind, bool atEnd)
        {
            if (!atEnd)
            {
                return XsSyntaxFactory.EndClause(XsGreenToken.Missing(missingKind), null, XsGreenToken.Missing(XsSyntaxKind.EOS));
            }
            var keyword = EatToken();
            var trailing = IsEndOfStatement ? null : EatToken();
            return XsSyntaxFactory.EndClause(keyword, trailing, EatEndLineEos(keyword));
        }

        /// <summary>
        /// Parses one statement. Always consumes at least one token unless at end of file. Ide mode with the UDC oracle:
        /// a statement whose first token is an identifier (a keyword never) that a command-type rule of the rule set claims is read
        /// directly as an opaque <see cref="UdcStatementSyntax"/> (also when it would parse as an expression, <c>Assert(x &gt; 0)</c>
        /// under FoxPro's <c>#command ASSERT</c>). Any other one-line statement with a syntax error on which a rule matches (a translate
        /// rule, C890 <c>LOCAL arr := WITH Example() {A, B}</c> under <c>#xtranslate WITH &lt;expr&gt; {...}</c>, or a command rule on a
        /// keyword-first line) is parsed again as such a statement without a diagnostic: the preprocessor rewrites the line before the
        /// compiler's parser sees it.
        /// </summary>
        public StatementSyntax ParseStatement()
        {
            EnsureStack();
            if (_udc == null || IsEndOfStatement)
            {
                return ParseStatementCore();
            }
            int start = _index;
            if (IsClaimedAt(start, out bool startsText))
            {
                return ParseUdcStatement(known: true, text: startsText);
            }
            int log = OpenCheckpoint();
            var statement = ParseStatementCore();
            if (statement is not UdcStatementSyntax && IsOneLineWithError(statement, start) && AskUdc(start).AnyMatch)
            {
                Rewind(start, log);
                statement = ParseUdcStatement(known: true);
            }
            CloseCheckpoint();
            return statement;
        }

        /// <summary>
        /// The statement (or member) that starts at token <paramref name="index"/> is a UDC statement by the rule set:
        /// its first token is an identifier, passes the oracle's prefilter and a command-type rule claims it.
        /// <paramref name="startsText"/>: the claiming rule's result starts a <c>#text</c> block.
        /// </summary>
        private bool IsClaimedAt(int index, out bool startsText)
        {
            startsText = false;
            if (_udc == null || index != _index || !IsIdentifierLike(CurrentKind) || !_udc.MayClaim(CurrentToken.Text))
            {
                return false;
            }
            var answer = AskUdc(index);
            startsText = answer.StartsText;
            return answer.Claimed;
        }

        /// <summary>
        /// The node just parsed from token <paramref name="start"/> to the cursor is one line (no EOS in front of its last token) and has
        /// a reported syntax error (<see cref="HasReportedError"/>; a missing EOS at the end of the file is none).
        /// </summary>
        private bool IsOneLineWithError(GreenNode node, int start)
        {
            if ((node.Flags & XsParseDiagnostics.ErrorMark) == 0 || _index <= start)
            {
                return false;
            }
            for (int i = start; i < _index - 1; i++)
            {
                if (_tokens[i].Kind == XsSyntaxKind.EOS)
                {
                    return false;
                }
            }
            return HasReportedError(node);
        }

        /// <summary>
        /// The green node has a mark that XsParseDiagnostics reports: a missing token other than EOS, an unexpected token, skipped
        /// tokens or a skipped entity (only the subtrees with the error flag are walked, with an explicit stack: a long operator chain
        /// nests one node per operand).
        /// </summary>
        private static bool HasReportedError(GreenNode root)
        {
            var stack = new Stack<GreenNode>();
            stack.Push(root);
            while (stack.Count > 0)
            {
                var node = stack.Pop();
                if ((node.Flags & XsParseDiagnostics.ErrorMark) == 0)
                {
                    continue;
                }
                switch (node)
                {
                    case SkippedEntitySyntax:
                        return true;
                    case XsGreenToken token:
                        if ((token.IsMissing && token.Kind != XsSyntaxKind.EOS) || token.IsUnexpected)
                        {
                            return true;
                        }
                        var pieces = new List<GreenNode>();
                        AddTriviaPieces(pieces, token.LeadingTrivia);
                        if (pieces.Exists(t => (XsSyntaxKind)t.RawKind == XsSyntaxKind.SkippedTokensTrivia))
                        {
                            return true;
                        }
                        continue;
                }
                for (int i = node.SlotCount - 1; i >= 0; i--)
                {
                    var child = node.GetSlot(i);
                    if (child != null)
                    {
                        stack.Push(child);
                    }
                }
            }
            return false;
        }

        /// <summary>XSharp.g4 596 statement: one statement, dispatched on its first token (<see cref="ParseStatement"/> without the UDC line re-read).</summary>
        private StatementSyntax ParseStatementCore()
        {
            // a bare TEXT line (#xcommand TEXT => #text QOut, QQOut) is claimed by ParseStatement (IsClaimedAt); a bare word the rule set
            // does not claim (TextMode, Text2) is an expression statement, as the compiler sees it
            switch (CurrentKind)
            {
                case XsSyntaxKind.LOCAL:                                                    // 748..758 localdecl
                    if (PeekKind(1) == XsSyntaxKind.LPAREN)
                    {
                        return ParseDesignationStatement();                                 // 761 #typeLocalDesignation
                    }
                    if (IsFoxArrayStatementAt())
                    {
                        return ParseFoxDimensionStatement();                                // 602 #foxdimvardeclStmt: LOCAL ARRAY name(dims)
                    }
                    return PeekKind(1) is XsSyntaxKind.FUNCTION or XsSyntaxKind.PROCEDURE
                        ? ParseLocalFunction()                                              // 598 #localFunctionStmt
                        : ParseLocalDeclaration();
                case XsSyntaxKind.UNSAFE:                                                   // 849 localfuncprocModifiers
                case XsSyntaxKind.ASYNC:
                    if (LocalFunctionModifiersLength() > 0)
                    {
                        return ParseLocalFunction();
                    }
                    break;                                                                  // 'async := 1': a name (keywordsoft)
                case XsSyntaxKind.VAR when IsDesignationAt(1):                              // 759 #varLocalDesignation: VAR (a, b) := ...
                case XsSyntaxKind.IMPLIED when IsDesignationAt(1):
                    return ParseDesignationStatement();
                case XsSyntaxKind.STATIC:                                                   // 749..755 STATIC [LOCAL] ...
                case XsSyntaxKind.VAR:                                                      // 754 VAR x := ...
                case XsSyntaxKind.IMPLIED:                                                  // 755 IMPLIED x := ...
                    if (IsDeclarationKeyword(0))
                    {
                        return ParseLocalDeclaration();
                    }
                    break;
                case XsSyntaxKind.USING:                                                    // 756, 757 USING [STATIC] VAR | USING [STATIC] [LOCAL] IMPLIED
                    if (IsUsingDeclarationStart())
                    {
                        return ParseLocalDeclaration();
                    }
                    break;                                                                  // 'using := 1', 'using:Dispose()', 'USING LOCAL x': a name (keywordsoft)
                case XsSyntaxKind.RETURN:                                                   // 631 returnStmt
                    return ParseReturn();
                case XsSyntaxKind.IF:                                                       // 618 ifStmt
                    return IsIfStatementStart() ? ParseIf() : ParseExpressionStatement();   // 'IF(c, a(), b())': 1050 iif, an expression
                case XsSyntaxKind.WHILE:                                                    // 603 whileStmt
                    return ParseDoWhile();
                case XsSyntaxKind.DO:
                    if (PeekKind(1) == XsSyntaxKind.WHILE)
                    {
                        return ParseDoWhile();                                              // 603 whileStmt
                    }
                    if (PeekKind(1) == XsSyntaxKind.CASE)
                    {
                        return ParseDoCase();                                               // 623 caseStmt
                    }
                    if (PeekKind(1) == XsSyntaxKind.SWITCH)
                    {
                        return ParseSwitch();                                               // 674 switchStmt
                    }
                    // 695 #doStmt (DO [&]name [WITH args], every dialect); a DO line of another shape (DO FORM x NAME y) stays opaque
                    return IsDoStatementAt() ? ParseDoStatement() : ParseUdcStatement(known: true);
                case XsSyntaxKind.EQ when _options.Dialect == XSharpDialect.FoxPro:          // 693 #foxexpressionStmt
                    return ParseFoxExpressionStatement();
                // the guards differ on purpose: the lexer gives BACKSLASH anywhere (also the escape of a #command marker), and only one
                // at the start of a FoxPro line puts the rest of the line into a TEXT_STRING_CONST, so the text decides; BACKBACKSLASH
                // exists only at the start of a FoxPro line (XSharpLexerCode, case '\\'), so it is always the statement and a missing
                // text is the node's missing Text (FoxTextOutStatementSyntax)
                case XsSyntaxKind.BACKSLASH when _options.Dialect == XSharpDialect.FoxPro && PeekKind(1) == XsSyntaxKind.TEXT_STRING_CONST:
                case XsSyntaxKind.BACKBACKSLASH when _options.Dialect == XSharpDialect.FoxPro:
                    return ParseFoxTextOut();                                               // 694 #foxtextoutStmt
                case XsSyntaxKind.FOR:                                                      // 608 forStmt
                    return ParseFor();
                case XsSyntaxKind.FOREACH:                                                  // 649 foreachStmt
                    return ParseForeach();
                case XsSyntaxKind.QMARK:                                                    // 632 qoutStmt (a statement in both modes: the shape does not change when the
                case XsSyntaxKind.QQMARK:                                                   // standard header's #command rewrites it)
                    return ParseQout();
                case XsSyntaxKind.EXIT:                                                     // 628 jumpStmt
                case XsSyntaxKind.LOOP:                                                     // 629 jumpStmt
                case XsSyntaxKind.BREAK:                                                    // 630 jumpStmt
                case XsSyntaxKind.THROW:                                                    // 659 jumpStmt (Key=THROW)
                    if (IsJumpKeywordStatement())
                    {
                        return CurrentKind == XsSyntaxKind.THROW ? ParseThrow() : ParseJump();
                    }
                    if (_mode == XsParseMode.Ide)
                    {
                        // 'exit := 1', 'loop:Foo()': a hard keyword of ANTLR (a syntax error there, so Compiler mode keeps its
                        // error below) that the IDE reads as the name of a variable when the next token continues an expression
                        return ParseNameStatement();
                    }
                    break;
                case XsSyntaxKind.NOP:                                                     // 606 nopStmt
                    if (IsNopStatement())
                    {
                        return ParseNop();
                    }
                    break;
                case XsSyntaxKind.YIELD:                                                    // 672, 673 yieldStmt
                    if (PeekKind(1) is XsSyntaxKind.RETURN or XsSyntaxKind.BREAK or XsSyntaxKind.EXIT)
                    {
                        return ParseYield();
                    }
                    break;                                                                  // 'yield := 2', 'yield:Foo()', 'yield': a name (keywordsoft)
                case XsSyntaxKind.TRY:                                                      // 661 tryStmt
                    if (!ContinuesAsName(PeekKind(1), callContinues: true))
                    {
                        return ParseTry();
                    }
                    break;                                                                  // 'try := 1', 'try:Foo()': a name (keywordsoft)
                case XsSyntaxKind.REPEAT:                                                   // 644 repeatStmt
                    if (!ContinuesAsName(PeekKind(1), callContinues: true))
                    {
                        return ParseRepeat();
                    }
                    if (_mode == XsParseMode.Ide)
                    {
                        // 'repeat(3)', 'repeat := 1': REPEAT is a hard keyword of ANTLR (keywordvo, Compiler mode keeps its error
                        // below); the IDE reads it as a name like EXIT and LOOP above
                        return ParseNameStatement();
                    }
                    break;
                case XsSyntaxKind.BEGIN:
                    switch (PeekKind(1))
                    {
                        case XsSyntaxKind.SEQUENCE:                                         // 636 seqStmt
                            return ParseSequence();
                        case XsSyntaxKind.SWITCH:                                           // 674 switchStmt
                            return ParseSwitch();
                        case XsSyntaxKind.LOCK:                                             // 666 blockStmt
                        case XsSyntaxKind.USING:                                            // 677 blockStmt
                        case XsSyntaxKind.FIXED:                                            // 680 blockStmt
                        case XsSyntaxKind.SCOPE:                                            // 688 blockStmt (blockTokens)
                        case XsSyntaxKind.CHECKED:
                        case XsSyntaxKind.UNCHECKED:
                        case XsSyntaxKind.UNSAFE:
                            return ParseBlockStatement();
                    }
                    break;                                                                  // any other BEGIN: opaque in Ide mode (IsUnsupportedStatementKeyword), an error in Compiler mode
                case XsSyntaxKind.SWITCH:                                                   // 674 switchStmt
                    if (IsSwitchStatementStart())
                    {
                        return ParseSwitch();
                    }
                    break;                                                                  // 'switch[1] := 2', 'switch(x)': a name (keywordsoft)
                case XsSyntaxKind.WITH:                                                     // 684 withBlock
                    if (IsWithStatementStart())
                    {
                        return ParseWith();
                    }
                    break;                                                                  // 'with:Value', 'with := 1': a name (keywordsoft)
                case XsSyntaxKind.LPARAMETERS when _options.Dialect == XSharpDialect.FoxPro && !ContinuesAsName(PeekKind(1), callContinues: true):
                    return ParseFoxLParameters();                                           // 597 #foxlparametersStmt (815 foxlparameters)
                case XsSyntaxKind.DIMENSION:                                                // 602 #foxdimvardeclStmt (807 foxdimvardecl)
                case XsSyntaxKind.DECLARE:
                    if (IsFoxArrayStatementAt())
                    {
                        return ParseFoxDimensionStatement();
                    }
                    break;
                case XsSyntaxKind.MEMVAR:                                                   // 599 #memvardeclStmt (788 memvardecl)
                case XsSyntaxKind.PARAMETERS:
                case XsSyntaxKind.PRIVATE:
                case XsSyntaxKind.PUBLIC:
                    if (IsFoxArrayStatementAt())
                    {
                        return ParseFoxDimensionStatement();                                // 602 #foxdimvardeclStmt: PUBLIC [ARRAY] name(dims)
                    }
                    if (!ContinuesAsName(PeekKind(1), callContinues: true))
                    {
                        return _options.Dialect == XSharpDialect.FoxPro ? ParseFoxMemvarStatement() : ParseMemvarStatement();
                    }
                    if (_mode == XsParseMode.Ide && CurrentKind is XsSyntaxKind.PRIVATE or XsSyntaxKind.PUBLIC)
                    {
                        // 'private := 2', 'public:Foo()': PRIVATE and PUBLIC are hard keywords of ANTLR (no keywordsoft; Compiler mode
                        // keeps its error below), the IDE reads them as a name like EXIT and LOOP
                        return ParseNameStatement();
                    }
                    break;                                                                  // 'memvar := 1', 'parameters[1]': a name (keywordsoft)
                case XsSyntaxKind.FIELD:                                                    // 600 #fieldStmt (779 fielddecl)
                    if (!ContinuesAsName(PeekKind(1), callContinues: true))
                    {
                        return ParseFieldStatement();
                    }
                    break;                                                                  // 'field:Name', 'field->Name', 'Field(1)': a name (keywordsoft)
                case XsSyntaxKind.EOS:
                    return ParseUdcStatement();                                             // empty statement (';' or a stray line break): no tokens, just the EOS
            }
            if (_mode == XsParseMode.Ide && IsUnsupportedStatementKeyword(CurrentKind))
            {
                // Ide only: a Compiler mode parse reports these lines (ANTLR: a syntax error): the hard keywords CATCH,
                // FINALLY, RECOVER and BEGIN cannot start an expression (missing name below), UNTIL (keywordsoft) is the name 'until'.
                // With command words such a line gets the "unknown command" diagnostic: no rule defines these words.
                // A bare UNTIL is the name 'until' for ANTLR (a valid expression statement): opaque, without the diagnostic
                return ParseUdcStatement(known: CurrentKind == XsSyntaxKind.UNTIL && IsEndOfStatementKind(PeekKind(1)));
            }
            if (CurrentKind == XsSyntaxKind.CLASS && PeekKind(1) == XsSyntaxKind.LCURLY)
            {
                // 'CLASS{ a := 1 }': an expression statement on an anonymous type (#anonTypeExpression), as ANTLR accepts it (probe a01); Ide mode keeps today's UDC line, without a diagnostic (a grammar statement)
                return _mode == XsParseMode.Compiler ? ParseExpressionStatement() : ParseUdcStatement(known: true);
            }
            if (!CanStartExpression(CurrentKind) && !IsTypedLiteralArrayAt(0))                  // <INT>{1}:ToString() is an expression
            {
                // Ide: a user-defined command may start with any token. Compiler: no UDCs are left, so the line is an
                // expression statement whose (missing) expression is followed by skipped tokens (two diagnostics).
                return _mode == XsParseMode.Compiler ? SingleExpressionStatement(CreateMissingName()) : ParseUdcStatement();
            }
            return ParseExpressionStatement();
        }

        /// <summary>XSharp.g4 632 qoutStmt: (? | ??) [expr (, expr)*] eos. Both modes.</summary>
        private QoutStatementSyntax ParseQout()
        {
            var question = EatToken();
            var expressions = _pool.AllocateSeparated<ExpressionSyntax>();
            if (!IsEndOfStatement)
            {
                while (true)
                {
                    expressions.Add(ParseExpression());
                    if (CurrentKind != XsSyntaxKind.COMMA)
                    {
                        break;
                    }
                    expressions.AddSeparator(EatToken());
                }
            }
            return XsSyntaxFactory.QoutStatement(question, _pool.ToListAndFree(expressions), EatEos());
        }

        /// <summary>
        /// XSharp.g4 statement #memvardeclStmt, 788 memvardecl: (MEMVAR | PARAMETERS | PRIVATE | PUBLIC) memvar {, memvar} eos; MEMVAR and
        /// PARAMETERS take plain names (<see cref="ParseMemvarDeclarator"/>). The statement is built with and without the
        /// memvar option (<see cref="HasMemvarsAt"/>: in Compiler mode the compiler's HasMemVars, which a <c>#pragma options("memvar", on)</c>
        /// above the line switches on); without it (ANTLR: {HasMemVars}? fails, no memvardecl) a Compiler mode parse marks the keyword unexpected
        /// (one diagnostic), an Ide mode parse does not (XsParser and the IDE take these lines without an error). The grammar has no
        /// AS clause: a type behind a variable becomes skipped tokens on the Eos. FoxPro (foxmemvardecl) gets the same node.
        /// ANTLR evaluates HasMemVars twice, in the prediction at the start of the enclosing statement block
        /// (<see cref="HasMemvarsAtBlockStart"/>) and as the validating predicate at the statement itself; a Compiler mode parse
        /// accepts the statement only when both hold (probes d01, d03: a pragma between two statements of one block gives ANTLR an
        /// error either way). Without the option at the block start such a line may also end a top-level body
        /// (<see cref="EndsBodyInCompilerMode"/>).
        /// </summary>
        private MemvarDeclarationStatementSyntax ParseMemvarStatement()
        {
            // XSharp.g4: statement #memvardeclStmt (memvardecl)
            bool memvars = HasMemvarsAt(0) && HasMemvarsAtBlockStart();
            var keyword = EatToken();
            if (_mode == XsParseMode.Compiler && !memvars)
            {
                keyword = keyword.AsUnexpected();
            }
            bool plainNames = keyword.Kind is XsSyntaxKind.MEMVAR or XsSyntaxKind.PARAMETERS;
            var variables = _pool.AllocateSeparated<MemvarDeclaratorSyntax>();
            while (true)
            {
                variables.Add(ParseMemvarDeclarator(plainNames));
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                variables.AddSeparator(EatToken());
            }
            return XsSyntaxFactory.MemvarDeclarationStatement(keyword, _pool.ToListAndFree(variables), EatEos());
        }

        // ---- The DO statement (every dialect) and the FoxPro '=' and text output statements ----

        /// <summary>
        /// The DO line at the cursor has the shape of XSharp.g4 #doStmt: DO ['&amp;'] [M.] name followed by the end of the statement or WITH.
        /// Any other DO line (DO FORM x NAME y, a command of a user header) is no doStmt; the caller keeps it opaque.
        /// </summary>
        private bool IsDoStatementAt()
        {
            int i = 1;
            if (PeekKind(i) == XsSyntaxKind.AMP)
            {
                i++;
            }
            if (PeekKind(i) == XsSyntaxKind.FOX_M && PeekKind(i + 1) == XsSyntaxKind.DOT)
            {
                i += 2;
            }
            if (!IsVariableNameAt(i))
            {
                return false;
            }
            var next = PeekKind(i + 1);
            return IsEndOfStatementKind(next) || next == XsSyntaxKind.WITH;
        }

        /// <summary>
        /// XSharp.g4 statement #doStmt: DO ['&amp;'] varidentifierName [WITH argumentList] eos, in every dialect and both modes (the grammar has
        /// no guard). The caller checked <see cref="IsDoStatementAt"/>. The arguments are those of a call without its parentheses
        /// (<see cref="ParseArguments"/> up to the end of the statement).
        /// </summary>
        private DoStatementSyntax ParseDoStatement()
        {
            // XSharp.g4: statement #doStmt
            var doKeyword = EatToken();
            var amp = TryEatToken(XsSyntaxKind.AMP);
            var (mKeyword, mDot) = TryEatFoxMPrefix();
            var identifier = IsTypeKeyword(CurrentKind) ? EatToken() : EatIdentifier();
            XsGreenToken? withKeyword = null;
            SeparatedSyntaxList<ArgumentSyntax> arguments = default;
            if (CurrentKind == XsSyntaxKind.WITH)
            {
                withKeyword = EatToken();
                arguments = ParseArguments(XsSyntaxKind.EOS, allowRefOut: true);
            }
            return XsSyntaxFactory.DoStatement(doKeyword, amp, mKeyword, mDot, identifier, withKeyword, arguments, EatEos());
        }

        /// <summary>XSharp.g4 statement #foxexpressionStmt: '=' expression eos (FoxPro dialect only; the caller checked the dialect).</summary>
        private FoxExpressionStatementSyntax ParseFoxExpressionStatement()
        {
            // XSharp.g4: statement #foxexpressionStmt
            var equals = EatToken();
            var expression = IsEndOfStatement ? CreateMissingName() : ParseExpression();
            return XsSyntaxFactory.FoxExpressionStatement(equals, expression, EatEos());
        }

        /// <summary>
        /// XSharp.g4 statement #foxtextoutStmt: ('\' | '\\') TEXT_STRING_CONST EOS. The FoxPro lexer makes the rest of the line behind a '\' or '\\'
        /// at the start of a line one TEXT_STRING_CONST; without it the text is a missing token.
        /// </summary>
        private FoxTextOutStatementSyntax ParseFoxTextOut()
        {
            // XSharp.g4: statement #foxtextoutStmt
            var backslash = EatToken();
            var text = EatToken(XsSyntaxKind.TEXT_STRING_CONST);
            return XsSyntaxFactory.FoxTextOutStatement(backslash, text, EatEos());
        }

        // ---- The FoxPro declaration statements (FoxPro dialect only) ----

        /// <summary>
        /// XSharp.g4 statement #foxmemvardeclStmt, 803 foxmemvardecl: (MEMVAR | PARAMETERS | PRIVATE | PUBLIC) foxmemvar {, foxmemvar} eos, the
        /// FoxPro form of <see cref="ParseMemvarStatement"/> (every keyword takes foxmemvar: '&amp;', the M. prefix, an initializer and an AS
        /// type). As there the statement is built with and without the memvar option; without it a Compiler mode
        /// parse marks the keyword unexpected (ANTLR: {IsFox &amp;&amp; HasMemVars}? fails). PUBLIC [ARRAY] name(dims) is checked first
        /// (<see cref="IsFoxArrayStatementAt"/>).
        /// </summary>
        private FoxMemvarDeclarationStatementSyntax ParseFoxMemvarStatement()
        {
            // XSharp.g4: statement #foxmemvardeclStmt (foxmemvardecl)
            bool memvars = HasMemvarsAt(0) && HasMemvarsAtBlockStart();
            var keyword = EatToken();
            if (_mode == XsParseMode.Compiler && !memvars)
            {
                keyword = keyword.AsUnexpected();
            }
            return XsSyntaxFactory.FoxMemvarDeclarationStatement(keyword, ParseFoxMemvars(parameter: false), EatEos());
        }

        /// <summary>
        /// XSharp.g4 statement #foxlparametersStmt, 815 foxlparameters: LPARAMETERS foxlparameter {, foxlparameter} eos, 835 foxlparameter:
        /// [M.] name [AS type [OF lib]]. In every mode and without a memvar condition (the grammar has none).
        /// </summary>
        private FoxLParametersStatementSyntax ParseFoxLParameters()
        {
            // XSharp.g4: statement #foxlparametersStmt (foxlparameters)
            var keyword = EatToken();
            return XsSyntaxFactory.FoxLParametersStatement(keyword, ParseFoxMemvars(parameter: true), EatEos());
        }

        /// <summary>The comma list of <see cref="ParseFoxMemvar"/> behind the keyword of a FoxPro memvar, file-wide PUBLIC or LPARAMETERS line.</summary>
        private SeparatedSyntaxList<FoxMemvarSyntax> ParseFoxMemvars(bool parameter)
        {
            var variables = _pool.AllocateSeparated<FoxMemvarSyntax>();
            while (true)
            {
                variables.Add(ParseFoxMemvar(parameter));
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                variables.AddSeparator(EatToken());
            }
            return _pool.ToListAndFree(variables);
        }

        /// <summary>
        /// XSharp.g4 844 foxmemvar: ['&amp;'] varidentifierName [(:= | =) expression] [foxtypedecl]; with <paramref name="parameter"/> 835
        /// foxlparameter: varidentifierName [foxtypedecl] (no '&amp;', no initializer). The name may be a type keyword (identifierName, as
        /// <see cref="ParseMemvarDeclarator"/>); a missing name is a missing identifier.
        /// </summary>
        private FoxMemvarSyntax ParseFoxMemvar(bool parameter)
        {
            // XSharp.g4: foxmemvar / foxlparameter
            var amp = !parameter && CurrentKind == XsSyntaxKind.AMP ? EatToken() : null;
            var (mKeyword, mDot) = TryEatFoxMPrefix();
            var identifier = IsTypeKeyword(CurrentKind) ? EatToken() : EatIdentifier();
            XsGreenToken? assign = null;
            ExpressionSyntax? initializer = null;
            if (!parameter && CurrentKind is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ)
            {
                assign = EatToken();
                initializer = IsEndOfStatement ? CreateMissingName() : ParseExpression();
            }
            return XsSyntaxFactory.FoxMemvar(amp, mKeyword, mDot, identifier, assign, initializer, TryParseFoxTypeDecl());
        }

        /// <summary>XSharp.g4 839 foxtypedecl: AS datatype [foxclasslib: OF identifierName]; null when no AS follows.</summary>
        private FoxTypeDeclSyntax? TryParseFoxTypeDecl()
        {
            if (CurrentKind != XsSyntaxKind.AS)
            {
                return null;
            }
            var asKeyword = EatToken();
            var type = ParseType();
            XsGreenToken? ofKeyword = null;
            XsGreenToken? classLib = null;
            if (CurrentKind == XsSyntaxKind.OF)
            {
                ofKeyword = EatToken();
                classLib = IsTypeKeyword(CurrentKind) ? EatToken() : EatIdentifier();
            }
            return XsSyntaxFactory.FoxTypeDecl(asKeyword, type, ofKeyword, classLib);
        }

        /// <summary>
        /// The statement at the cursor is a FoxPro array statement (XSharp.g4 statement #foxdimvardeclStmt {IsFox}?, 807 foxdimvardecl), in the
        /// FoxPro dialect only: DIMENSION (any line that the keyword starts and that does not continue it as a name), DECLARE, PUBLIC, PUBLIC
        /// ARRAY or LOCAL ARRAY followed by an array name with its dims (<see cref="IsFoxDimVarNameAt"/>; DECLARE with a type or a name
        /// followed by IN is the DLL declaration, PUBLIC name without dims the memvar statement), or PUBLIC ARRAY / LOCAL ARRAY followed by
        /// a name or a macro.
        /// </summary>
        private bool IsFoxArrayStatementAt()
        {
            if (_options.Dialect != XSharpDialect.FoxPro)
            {
                return false;
            }
            switch (CurrentKind)
            {
                case XsSyntaxKind.DIMENSION:
                    // DIMENSION .MyTab(4) inside a WITH block is the expression form: only an assignment, a ':' or an alias continue a name
                    return PeekKind(1) is not (XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.COLON or XsSyntaxKind.ALIAS) && !IsEndOfStatementKind(PeekKind(1));
                case XsSyntaxKind.DECLARE:
                    return IsFoxDimVarNameAt(1);
                case XsSyntaxKind.PUBLIC:
                case XsSyntaxKind.LOCAL:
                    if (PeekKind(1) == XsSyntaxKind.ARRAY)
                    {
                        return IsFoxDimVarNameAt(2) || IsVariableNameAt(2) || PeekKind(2) is XsSyntaxKind.AMP or XsSyntaxKind.FOX_M;
                    }
                    return CurrentKind == XsSyntaxKind.PUBLIC && IsFoxDimVarNameAt(1);
                default:
                    return false;
            }
        }

        /// <summary>
        /// The name form of XSharp.g4 foxdimvar starts at <paramref name="offset"/>: ['&amp;'] [M.] name followed by '[' or '('.
        /// </summary>
        private bool IsFoxDimVarNameAt(int offset)
        {
            int i = offset;
            if (PeekKind(i) == XsSyntaxKind.AMP)
            {
                i++;
            }
            if (PeekKind(i) == XsSyntaxKind.FOX_M && PeekKind(i + 1) == XsSyntaxKind.DOT)
            {
                i += 2;
            }
            return IsVariableNameAt(i) && PeekKind(i + 1) is XsSyntaxKind.LBRKT or XsSyntaxKind.LPAREN;
        }

        /// <summary>
        /// XSharp.g4 statement #foxdimvardeclStmt, 807 foxdimvardecl: (DIMENSION | DECLARE) foxdimvar {, foxdimvar} eos | PUBLIC [ARRAY] foxdimvar
        /// {, foxdimvar} eos | LOCAL ARRAY foxdimvar {, foxdimvar} eos. With or without the memvar option, in both modes (the grammar has
        /// only {IsFox}?). The caller checked <see cref="IsFoxArrayStatementAt"/>.
        /// </summary>
        private FoxDimensionStatementSyntax ParseFoxDimensionStatement()
        {
            // XSharp.g4: statement #foxdimvardeclStmt (foxdimvardecl)
            var keyword = EatToken();
            var arrayKeyword = keyword.Kind is XsSyntaxKind.PUBLIC or XsSyntaxKind.LOCAL && CurrentKind == XsSyntaxKind.ARRAY ? EatToken() : null;
            var variables = _pool.AllocateSeparated<FoxDimVarSyntax>();
            while (true)
            {
                variables.Add(ParseFoxDimVar());
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                variables.AddSeparator(EatToken());
            }
            return XsSyntaxFactory.FoxDimensionStatement(keyword, arrayKeyword, _pool.ToListAndFree(variables), EatEos());
        }

        /// <summary>
        /// XSharp.g4 822 foxdimvar: ['&amp;'] varidentifierName ('[' dims ']' | '(' dims ')') [foxtypedecl] | expression ('[' dims ']' | '(' dims
        /// ')') [foxtypedecl]. The expression form (DIMENSION this.aRows(10): the array of a member) is read as one expression whose last call
        /// or element access holds the dims: ANTLR's prediction leaves that '(' or '[' to foxdimvar, so the call is split into the expression
        /// and the dims. An expression without a call or index at its end gets a missing '(' and ')' (one diagnostic).
        /// </summary>
        private FoxDimVarSyntax ParseFoxDimVar()
        {
            // XSharp.g4: foxdimvar
            if (IsFoxDimVarNameAt(0) || !CanStartExpression(CurrentKind))
            {
                var amp = TryEatToken(XsSyntaxKind.AMP);
                var (mKeyword, mDot) = TryEatFoxMPrefix();
                var identifier = IsTypeKeyword(CurrentKind) ? EatToken() : EatIdentifier();
                XsGreenToken open;
                SeparatedSyntaxList<ArgumentSyntax> dims;
                XsGreenToken close;
                if (CurrentKind == XsSyntaxKind.LBRKT)
                {
                    open = EatToken();
                    dims = ParseArraySub();
                    close = EatToken(XsSyntaxKind.RBRKT);
                }
                else
                {
                    open = EatToken(XsSyntaxKind.LPAREN);
                    dims = open.IsMissing ? default : ParseParenthesizedDims();
                    close = EatToken(XsSyntaxKind.RPAREN);
                }
                return XsSyntaxFactory.FoxDimVar(amp, mKeyword, mDot, identifier, null, open, dims, close, TryParseFoxTypeDecl());
            }
            var expression = ParseExpression();
            switch (expression)
            {
                case InvocationExpressionSyntax call:
                    return XsSyntaxFactory.FoxDimVar(null, null, null, null, call.Expression, call.OpenParenToken, call.Arguments, call.CloseParenToken, TryParseFoxTypeDecl());
                case ElementAccessExpressionSyntax element:
                    return XsSyntaxFactory.FoxDimVar(null, null, null, null, element.Expression, element.OpenBracketToken, element.Arguments, element.CloseBracketToken,
                        TryParseFoxTypeDecl());
                default:
                    return XsSyntaxFactory.FoxDimVar(null, null, null, null, expression, XsGreenToken.Missing(XsSyntaxKind.LPAREN), default,
                        XsGreenToken.Missing(XsSyntaxKind.RPAREN), TryParseFoxTypeDecl());
            }
        }

        /// <summary>
        /// XSharp.g4 statement #fieldStmt, 779 fielddecl: FIELD name {, name} [IN alias] eos, in every dialect and without a memvar
        /// condition. A missing name (behind FIELD, a ',' or IN) is a missing identifier with one diagnostic.
        /// </summary>
        private FieldStatementSyntax ParseFieldStatement()
        {
            // XSharp.g4: statement #fieldStmt (fielddecl)
            var fieldKeyword = EatToken();
            var fields = _pool.AllocateSeparated<IdentifierNameSyntax>();
            while (true)
            {
                fields.Add(XsSyntaxFactory.IdentifierName(EatIdentifier()));
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                fields.AddSeparator(EatToken());
            }
            XsGreenToken? inKeyword = null;
            IdentifierNameSyntax? alias = null;
            if (CurrentKind == XsSyntaxKind.IN)
            {
                inKeyword = EatToken();
                alias = XsSyntaxFactory.IdentifierName(EatIdentifier());
            }
            return XsSyntaxFactory.FieldStatement(fieldKeyword, _pool.ToListAndFree(fields), inKeyword, alias, EatEos());
        }

        /// <summary>
        /// Keywords that start statements the parser does not model (a BEGIN that starts no known block), and the middle and end
        /// keywords of TRY, BEGIN SEQUENCE and REPEAT outside their statement (a stray CATCH, FINALLY, RECOVER, UNTIL); in Ide mode such a
        /// line is a UDC statement (ParseStatement; Compiler mode reports it). Some of them are
        /// soft keywords and could be variable names; they are only taken as a statement keyword when the next token does not
        /// continue an expression (assignment, member access, call, index or alias). The memvar and FIELD statements have nodes
        /// (<see cref="ParseMemvarStatement"/>, <see cref="ParseFieldStatement"/>, with the same look-ahead).
        /// </summary>
        private bool IsUnsupportedStatementKeyword(XsSyntaxKind kind)
        {
            switch (kind)
            {
                case XsSyntaxKind.BEGIN:
                case XsSyntaxKind.RECOVER:
                case XsSyntaxKind.CATCH:
                case XsSyntaxKind.FINALLY:
                case XsSyntaxKind.UNTIL:
                    return !ContinuesAsName(PeekKind(1), callContinues: true);
                default:
                    return false;
            }
        }

        /// <summary>
        /// True when <paramref name="next"/>, the token after a keyword that may also be a name, continues an expression that
        /// starts with that name: alias, member access, index, assignment and (with <paramref name="callContinues"/>) a call.
        /// </summary>
        private static bool ContinuesAsName(XsSyntaxKind next, bool callContinues)
        {
            switch (next)
            {
                case XsSyntaxKind.ALIAS:
                case XsSyntaxKind.COLON:
                case XsSyntaxKind.DOT:
                case XsSyntaxKind.LBRKT:
                case XsSyntaxKind.ASSIGN_OP:
                    return true;
                case XsSyntaxKind.LPAREN:
                    return callContinues;
                default:
                    return false;
            }
        }

        /// <summary>
        /// EXIT, LOOP, BREAK or THROW at the start of a statement is the statement keyword unless the next token continues an
        /// expression (XSharp.g4 jumpStmt). A '(' after EXIT / LOOP is a call ('exit()': EXIT needs the end of the statement),
        /// after BREAK / THROW it opens the expression ('BREAK (oErr)', ANTLR prefers jumpStmt, the first alternative, over the
        /// expression statement that matches too).
        /// </summary>
        private bool IsJumpKeywordStatement()
            => !ContinuesAsName(PeekKind(1), callContinues: CurrentKind is XsSyntaxKind.EXIT or XsSyntaxKind.LOOP);

        /// <summary>
        /// NOP is the statement keyword unless the next token continues an expression. 'NOP()' with nothing behind the ')' is
        /// the statement (nopStmt comes before expressionStmt, both match, ANTLR takes the first), 'NOP(1)' is a call.
        /// </summary>
        private bool IsNopStatement()
        {
            if (PeekKind(1) == XsSyntaxKind.LPAREN)
            {
                return PeekKind(2) == XsSyntaxKind.RPAREN && IsEndOfStatementKind(PeekKind(3));
            }
            return !ContinuesAsName(PeekKind(1), callContinues: false);
        }

        /// <summary>XSharp.g4 628..630, 659 jumpStmt: EXIT eos | LOOP eos | BREAK [expr] eos. A token after EXIT / LOOP is skipped by the EOS.</summary>
        private JumpStatementSyntax ParseJump()
        {
            var keyword = EatToken();
            var kind = keyword.Kind == XsSyntaxKind.EXIT ? XsSyntaxKind.ExitStatement
                : keyword.Kind == XsSyntaxKind.LOOP ? XsSyntaxKind.LoopStatement
                : XsSyntaxKind.BreakStatement;
            var expression = kind == XsSyntaxKind.BreakStatement && !IsEndOfStatement ? ParseExpression() : null;
            return XsSyntaxFactory.JumpStatement(kind, keyword, expression, EatEos());
        }

        /// <summary>XSharp.g4 659 jumpStmt: THROW [expr] eos.</summary>
        private ThrowStatementSyntax ParseThrow()
        {
            var keyword = EatToken();
            var expression = IsEndOfStatement ? null : ParseExpression();
            return XsSyntaxFactory.ThrowStatement(keyword, expression, EatEos());
        }

        /// <summary>XSharp.g4 606 nopStmt: NOP [( )] eos.</summary>
        private NopStatementSyntax ParseNop()
        {
            var keyword = EatToken();
            XsGreenToken? open = null;
            XsGreenToken? close = null;
            if (CurrentKind == XsSyntaxKind.LPAREN && PeekKind(1) == XsSyntaxKind.RPAREN)
            {
                open = EatToken();
                close = EatToken();
            }
            return XsSyntaxFactory.NopStatement(keyword, open, close, EatEos());
        }

        /// <summary>
        /// XSharp.g4 672, 673 yieldStmt: YIELD RETURN [VOID | expr] eos | YIELD (BREAK | EXIT) eos. VOID is the keyword only
        /// when it ends the line, otherwise it starts an expression.
        /// </summary>
        private YieldStatementSyntax ParseYield()
        {
            CheckSuspendLevels();
            var yieldKeyword = EatToken();
            if (CurrentKind != XsSyntaxKind.RETURN)
            {
                var breakKeyword = EatToken();
                return XsSyntaxFactory.YieldStatement(XsSyntaxKind.YieldBreakStatement, yieldKeyword, null, null, null, breakKeyword, EatEos());
            }
            var returnKeyword = EatToken();
            XsGreenToken? voidKeyword = null;
            ExpressionSyntax? expression = null;
            if (CurrentKind == XsSyntaxKind.VOID && IsEndOfStatementKind(PeekKind(1)))
            {
                voidKeyword = EatToken();
            }
            else if (!IsEndOfStatement)
            {
                expression = ParseExpression();
            }
            return XsSyntaxFactory.YieldStatement(XsSyntaxKind.YieldReturnStatement, yieldKeyword, returnKeyword, voidKeyword, expression, null, EatEos());
        }

        /// <summary>
        /// The opaque statement used for user-defined commands. The lexer has no reliable marker for UDC keywords
        /// without running the preprocessor (UDC_KEYWORD is only set by the preprocessor), so in IDE mode a statement
        /// is a UdcStatement when it starts with ? or ??, with a token that cannot start a known statement or an
        /// expression, or (Ide mode only) when it has the command shape of <see cref="IsCommandShape"/> and its
        /// expression does not end at the EOS (USE customer, INDEX ON ...). All tokens up to the EOS are kept.
        /// Ide mode with the UDC oracle: unless <paramref name="known"/> (a grammar statement kept opaque, or a line the caller
        /// already found a rule for), a line on which no rule of the rule set matches (<see cref="XsUdcAnswer.AnyMatch"/>) gets its first
        /// token marked unexpected: the XS9002 "unknown command" diagnostic, as the compiler rejects the line too. Without the oracle no
        /// line is marked. A line whose claiming rule starts a <c>#text</c> block (<c>TEXT TO cVar</c>) takes the raw lines behind it
        /// up to its ENDTEXT line (<see cref="ParseTextBlock"/>).
        /// </summary>
        /// <param name="memberLevel">The line is a member-level UDC line (<see cref="UdcMemberDeclarationSyntax"/>): a text block stops at
        /// a member boundary as at the members' level.</param>
        /// <param name="text">The line starts a text block (the oracle's answer of the caller); null: the oracle's answer for the line
        /// decides (<see cref="XsUdcAnswer.StartsText"/>: a rule that starts a text block claims it; asked only when the first word is
        /// such a rule's word, <see cref="IXsUdcOracle.IsTextWord"/>; no oracle: no text block). Final review I1: never a word test alone.</param>
        private UdcStatementSyntax ParseUdcStatement(bool known = false, bool memberLevel = false, bool? text = null)
        {
            var tokens = _pool.Allocate<XsGreenToken>();
            bool startsText = false;
            if (!IsEndOfStatement)
            {
                int start = _index;
                var first = EatToken();
                if (_udc != null)
                {
                    XsUdcAnswer? answer = null;
                    if (!known)
                    {
                        answer = AskUdc(start);
                        if (!answer.Value.AnyMatch)
                        {
                            first = first.AsUnexpected();
                        }
                    }
                    startsText = text ?? (_udc.IsTextWord(first.Text, TokenStart(start)) && (answer ?? AskUdc(start)).StartsText);
                }
                tokens.Add(first);
                while (!IsEndOfStatement)
                {
                    tokens.Add(EatToken());
                }
            }
            if (startsText && CurrentKind == XsSyntaxKind.EOS)
            {
                return ParseTextBlock(tokens, memberLevel);
            }
            return XsSyntaxFactory.UdcStatement(_pool.ToListAndFree(tokens), EatEos());
        }

        /// <summary>
        /// The raw lines of a text block behind its command line (the cursor is at the command line's EOS), as XSharpPreprocessor's text
        /// mode reads them: every line up to and including the line that starts with ENDTEXT, or whose ENDTEXT follows a line
        /// continuation (the preprocessor splits the line there, C947). They are tokens of the UdcStatement (the EOS tokens of the lines
        /// in between included), so the text is no statement and has no diagnostic. Unlike the compiler, the block also ends in front of
        /// a member boundary (<see cref="IsAtMemberBoundary"/>), so a missing ENDTEXT does not swallow the entities behind it in the IDE
        /// (and a re-parsed member never runs past its own end, as the incremental parser needs).
        /// </summary>
        private UdcStatementSyntax ParseTextBlock(SyntaxListBuilder<XsGreenToken> tokens, bool memberLevel)
        {
            bool inTypeMember = _inTypeMember;
            var eos = EatToken();
            while (true)
            {
                if (IsAtEnd || IsAtMemberBoundary(inBody: !memberLevel, inTypeMember: !memberLevel && inTypeMember))
                {
                    break;
                }
                tokens.Add(eos);
                bool end = IsEndTextLine(CurrentToken);
                XsGreenToken? previous = null;
                while (!IsEndOfStatement)
                {
                    var token = EatToken();
                    end |= previous != null && IsEndTextBehindContinuation(previous, token);
                    tokens.Add(token);
                    previous = token;
                }
                eos = EatEos();
                if (end || eos.IsMissing)
                {
                    break;
                }
            }
            return XsSyntaxFactory.UdcStatement(_pool.ToListAndFree(tokens), eos);
        }

        /// <summary>The line starts with ENDTEXT (the compiler compares the start of the line's text without blanks).</summary>
        private static bool IsEndTextLine(XsGreenToken first) => first.Text.StartsWith("ENDTEXT", StringComparison.OrdinalIgnoreCase);

        /// <summary>ENDTEXT behind a line continuation (';' at the end of the previous physical line): the preprocessor ends the text there.</summary>
        private static bool IsEndTextBehindContinuation(XsGreenToken previous, XsGreenToken token)
        {
            if (!string.Equals(token.Text, "ENDTEXT", StringComparison.OrdinalIgnoreCase))
            {
                return false;
            }
            var pieces = new List<GreenNode>();
            AddTriviaPieces(pieces, previous.TrailingTrivia);
            return pieces.Exists(t => (XsSyntaxKind)t.RawKind == XsSyntaxKind.LineContinuationTrivia);
        }

        /// <summary>
        /// XSharp.g4 699 expressionStmt: Exprs+=expression (COMMA Exprs+=expression)* end=eos (the comma list, R902). In Ide
        /// mode a command-shaped line that has more than one expression falls back to a UdcStatement, as before (a comma there is a
        /// command's own syntax, USE a, b).
        /// </summary>
        private StatementSyntax ParseExpressionStatement()
        {
            if (_mode == XsParseMode.Ide && IsCommandShape())
            {
                int start = _index;
                var command = ParseExpression();
                if (IsEndOfStatement)
                {
                    return SingleExpressionStatement(command);
                }
                Reset(start);
                return ParseUdcStatement();
            }
            // any other line: tokens after the expression list are folded into SkippedTokensTrivia by EatEos
            return FinishExpressionStatement(ParseExpression());
        }

        /// <summary>An expression statement of one expression (no comma list follows at the caller's position): expression eos.</summary>
        private ExpressionStatementSyntax SingleExpressionStatement(ExpressionSyntax expression)
        {
            var expressions = _pool.AllocateSeparated<ExpressionSyntax>();
            expressions.Add(expression);
            return XsSyntaxFactory.ExpressionStatement(_pool.ToListAndFree(expressions), EatEos());
        }

        /// <summary>
        /// XSharp.g4 699 expressionStmt behind its first expression (<paramref name="first"/>, already read): {',' expression} eos.
        /// </summary>
        private ExpressionStatementSyntax FinishExpressionStatement(ExpressionSyntax first)
        {
            // XSharp.g4: statement #expressionStmt
            var expressions = _pool.AllocateSeparated<ExpressionSyntax>();
            expressions.Add(first);
            while (CurrentKind == XsSyntaxKind.COMMA)
            {
                expressions.AddSeparator(EatToken());
                expressions.Add(ParseExpression());
            }
            return XsSyntaxFactory.ExpressionStatement(_pool.ToListAndFree(expressions), EatEos());
        }

        /// <summary>
        /// Ide mode only: an expression statement whose first token is a hard keyword of ANTLR (EXIT, LOOP, BREAK, THROW, REPEAT, PRIVATE,
        /// PUBLIC; a syntax error there, so Compiler mode never gets here) that the IDE reads as the name of a variable because the next
        /// token continues an expression ('exit := 1', 'loop:Foo()', 'repeat(3)', 'private := 2'). The keyword is
        /// the name expression at the head of the usual expression: its postfix operators and the binary tail follow.
        /// </summary>
        private StatementSyntax ParseNameStatement()
        {
            var name = XsSyntaxFactory.NameExpression(EatToken());
            var expression = ParseBinaryTail(ParsePostfixExpression(name), Precedence.Assignment);
            return FinishExpressionStatement(expression);
        }

        /// <summary>
        /// The shape of a user-defined command (USE customer, SET DELETED ON, INDEX ON ...): an identifier followed by a
        /// name, keyword or literal, which never continues an expression (operators and the postfix openers ( [ : . { are
        /// neither names, keywords nor literals).
        /// </summary>
        private bool IsCommandShape()
        {
            if (!IsIdentifierLike(CurrentKind))
            {
                return false;
            }
            var next = PeekKind(1);
            return IsIdentifierLike(next) || IsKeyword(next) || IsLiteral(next);
        }

        /// <summary>
        /// True when the token at <paramref name="offset"/> (STATIC, LOCAL, VAR or IMPLIED) is a declaration keyword and
        /// not the name of a variable: it must be followed by another declaration keyword, CONST/DIM or a name that is
        /// not itself followed by an operator that would make the first token an expression.
        /// </summary>
        private bool IsDeclarationKeyword(int offset)
        {
            var next = PeekKind(offset + 1);
            switch (next)
            {
                case XsSyntaxKind.LOCAL:
                case XsSyntaxKind.STATIC:
                case XsSyntaxKind.IMPLIED:
                case XsSyntaxKind.VAR:
                case XsSyntaxKind.CONST:
                case XsSyntaxKind.DIM:
                    return true;
                default:
                    return IsIdentifierAt(offset + 1);
            }
        }

        /// <summary>
        /// USING at the cursor starts a using declaration in the grammar's forms only (XSharp.g4 localdecl 756, 757: USING [STATIC] VAR
        /// | USING [STATIC] [LOCAL] IMPLIED), with VAR / IMPLIED a declaration keyword (<see cref="IsDeclarationKeyword"/>). LOCAL is
        /// accepted only in front of IMPLIED: USING LOCAL x := 1 and USING STATIC LOCAL x := 1 are no using declaration
        /// (ANTLR reports them as errors, and so does the expression statement on the name 'using' that the line becomes).
        /// </summary>
        private bool IsUsingDeclarationStart()
        {
            int offset = 1;
            if (PeekKind(offset) == XsSyntaxKind.STATIC)
            {
                offset++;
            }
            if (PeekKind(offset) == XsSyntaxKind.LOCAL && PeekKind(offset + 1) == XsSyntaxKind.IMPLIED)
            {
                offset++;
            }
            return PeekKind(offset) is XsSyntaxKind.VAR or XsSyntaxKind.IMPLIED && IsDeclarationKeyword(offset);
        }

        /// <summary>
        /// XSharp.g4 748..758 localdecl, 765 localvar, 775 impliedvar (the designations 759..762 are <see cref="ParseDesignationStatement"/>); with a leading USING
        /// the using declaration (756, 757: USING [STATIC] VAR | USING [STATIC] [LOCAL] IMPLIED, checked by the caller).
        /// </summary>
        private LocalDeclarationStatementSyntax ParseLocalDeclaration()
        {
            var usingKeyword = TryEatToken(XsSyntaxKind.USING);
            var keywords = _pool.Allocate<XsGreenToken>();
            keywords.Add(EatToken());           // LOCAL, or STATIC / VAR / IMPLIED checked by the caller
            while (CurrentKind is XsSyntaxKind.LOCAL or XsSyntaxKind.STATIC or XsSyntaxKind.IMPLIED or XsSyntaxKind.VAR && IsDeclarationKeyword(0))
            {
                keywords.Add(EatToken());
            }
            bool implied = false;               // VAR / IMPLIED: XSharp.g4 impliedvar (no FoxPro dims)
            for (int i = 0; i < keywords.Count; i++)
            {
                implied |= keywords[i].Kind is XsSyntaxKind.VAR or XsSyntaxKind.IMPLIED;
            }
            var declarators = _pool.AllocateSeparated<VariableDeclaratorSyntax>();
            while (true)
            {
                declarators.Add(ParseVariableDeclarator(implied: implied));
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                declarators.AddSeparator(EatToken());
            }
            return XsSyntaxFactory.LocalDeclarationStatement(usingKeyword, _pool.ToListAndFree(keywords), _pool.ToListAndFree(declarators), EatEos());
        }

        /// <summary>
        /// The '(' at <paramref name="offset"/> starts the designation of a VAR / IMPLIED deconstruction (XSharp.g4 1136 designationExpr:
        /// '(' varidentifier {',' varidentifier} ')', followed by assignoperator): names, ')' and := or =. Otherwise VAR( and IMPLIED(
        /// keep their expression reading (a call of a function named var).
        /// </summary>
        private bool IsDesignationAt(int offset)
        {
            if (PeekKind(offset) != XsSyntaxKind.LPAREN)
            {
                return false;
            }
            int i = offset + 1;
            while (true)
            {
                if (!IsIdentifierAt(i))
                {
                    return false;
                }
                i++;
                if (PeekKind(i) != XsSyntaxKind.COMMA)
                {
                    break;
                }
                i++;
            }
            return PeekKind(i) == XsSyntaxKind.RPAREN && PeekKind(i + 1) is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ;
        }

        /// <summary>
        /// XSharp.g4 localdecl #varLocalDesignation ((VAR | IMPLIED) designationExpr assignoperator expression eos) and
        /// #typeLocalDesignation (LOCAL designationTypeExpr assignoperator expression eos; 1139 designationTypeExpr: '(' localDesignation
        /// {',' localDesignation} ')', 1142 localDesignation: varidentifier AS datatype): an ExpressionStatement whose assignment has the
        /// <see cref="DeclarationExpressionSyntax"/> on its left. The caller checked VAR / IMPLIED with <see cref="IsDesignationAt"/>, or
        /// LOCAL '('. LOCAL IMPLIED ( and STATIC VAR ( are no designation (ANTLR reports both). In the LOCAL form a variable without
        /// AS type gets a missing AS and type. Resync: the EOS.
        /// </summary>
        private ExpressionStatementSyntax ParseDesignationStatement()
        {
            // XSharp.g4: localdecl #varLocalDesignation / #typeLocalDesignation
            var keyword = EatToken();
            bool typed = keyword.Kind == XsSyntaxKind.LOCAL;
            var open = EatToken();
            var variables = _pool.AllocateSeparated<VariableDeclaratorSyntax>();
            while (true)
            {
                var identifier = EatIdentifier();
                XsGreenToken? asKeyword = null;
                TypeSyntax? type = null;
                if (typed)
                {
                    asKeyword = EatToken(XsSyntaxKind.AS);
                    type = ParseType();
                }
                variables.Add(XsSyntaxFactory.VariableDeclarator(default, null, null, identifier, null, default, null, null, null, asKeyword, type));
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                variables.AddSeparator(EatToken());
            }
            var close = EatToken(XsSyntaxKind.RPAREN);
            var keywords = _pool.Allocate<XsGreenToken>();
            keywords.Add(keyword);
            var declaration = XsSyntaxFactory.DeclarationExpression(_pool.ToListAndFree(keywords), open, _pool.ToListAndFree(variables), close);
            var op = CurrentKind == XsSyntaxKind.EQ ? EatToken() : EatToken(XsSyntaxKind.ASSIGN_OP);
            var assignment = XsSyntaxFactory.AssignmentExpression(declaration, op, ParseExpression());
            // #typeLocalDesignation takes a single expression: a comma behind it is skipped by the EOS (ANTLR rejects
            // LOCAL (a AS INT, b AS INT) := G(), H()). The VAR form keeps the list: ANTLR accepts VAR (a, b) := G(), H() (oracle
            // probe, OracleTests.DesignationAndElementAccess_AgreeWithAntlr; another alternative takes it), so both accept it.
            return typed ? SingleExpressionStatement(assignment) : FinishExpressionStatement(assignment);
        }

        /// <summary>
        /// The number of local function modifiers (XSharp.g4 856 localfuncprocModifiers: UNSAFE, ASYNC) at the cursor when LOCAL
        /// FUNCTION or LOCAL PROCEDURE follows them; 0 otherwise (also when there are none).
        /// </summary>
        private int LocalFunctionModifiersLength()
        {
            int n = 0;
            while (PeekKind(n) is XsSyntaxKind.UNSAFE or XsSyntaxKind.ASYNC)
            {
                n++;
            }
            return n > 0 && PeekKind(n) == XsSyntaxKind.LOCAL && PeekKind(n + 1) is XsSyntaxKind.FUNCTION or XsSyntaxKind.PROCEDURE ? n : 0;
        }

        /// <summary>
        /// XSharp.g4 statement #localFunctionStmt / 849 localfuncproc: [UNSAFE | ASYNC ...] LOCAL FUNCTION | PROCEDURE signature eos
        /// statementBlock (ENDFUNC | ENDPROC | END FUNCTION | END PROCEDURE) eos. The signature is that of a FUNCTION
        /// (<see cref="ParseSignature"/>). While the body is parsed, <see cref="IsInLocalFunctionBody"/> is set: END FUNCTION, END
        /// PROCEDURE, ENDFUNC and ENDPROC end the local function's body and are no member boundary of the enclosing entity
        /// (<see cref="IsAtMemberBoundary"/>); either END keyword closes either kind, as in the grammar. The END line is required:
        /// without it the END keyword is missing and the body ends at the enclosing member's boundary (or at the end of an
        /// enclosing block, as every block). The caller checked LOCAL FUNCTION / LOCAL PROCEDURE behind the modifiers.
        /// </summary>
        private LocalFunctionStatementSyntax ParseLocalFunction()
        {
            // XSharp.g4: statement #localFunctionStmt (localfuncproc)
            var modifiers = _pool.Allocate<XsGreenToken>();
            while (CurrentKind is XsSyntaxKind.UNSAFE or XsSyntaxKind.ASYNC)
            {
                modifiers.Add(EatToken());
            }
            var localKeyword = EatToken(XsSyntaxKind.LOCAL);
            var keyword = EatToken();
            var s = ParseSignature(EatEntityName());
            var eos = EatEos();
            bool inTypeMember = _inTypeMember;
            _localFunctionDepth++;
            StatementBlockSyntax body;
            EndClauseSyntax end;
            try
            {
                body = ParseBodyBlock(BodyKind.LocalFunction, kind => kind is XsSyntaxKind.ENDFUNC or XsSyntaxKind.ENDPROC || IsAtMemberBoundary(inBody: true, inTypeMember));
                end = ParseEndClause(XsSyntaxKind.END, XsSyntaxKind.ENDFUNC, XsSyntaxKind.ENDPROC);
            }
            finally
            {
                _localFunctionDepth--;
            }
            return XsSyntaxFactory.LocalFunctionStatement(_pool.ToListAndFree(modifiers), localKeyword, keyword, s.Identifier, s.TypeParameters, s.Parameters,
                s.AsKeyword, s.ReturnType, s.Constraints, s.Convention, s.ExpressionBody, eos, body, end);
        }

        /// <summary>
        /// XSharp.g4 765 localvar: [CONST] [DIM] name ['[' dims ']'] [(:= | =) expr] [(AS | IS) type]. With
        /// <paramref name="anyKeywordAsName"/> (class variables) the name may be any keyword (VO: EXPORT class AS INT). A local
        /// (without <paramref name="anyKeywordAsName"/>) in FoxPro may have the M. prefix of varidentifier (<see cref="TryEatFoxMPrefix"/>), also
        /// behind CONST / DIM (localvar: [CONST] [DIM] varidentifier), and its dims in parentheses (localvar {IsFox}?: LOCAL name(dims)), but not with <paramref name="implied"/> (VAR / IMPLIED, XSharp.g4 impliedvar has no such form) or behind CONST / DIM.
        /// </summary>
        private VariableDeclaratorSyntax ParseVariableDeclarator(bool anyKeywordAsName = false, bool implied = false)
        {
            var modifiers = _pool.Allocate<XsGreenToken>();
            while (CurrentKind is XsSyntaxKind.CONST or XsSyntaxKind.DIM && IsIdentifierAt(1))
            {
                modifiers.Add(EatToken());
            }
            XsGreenToken? mKeyword = null;
            XsGreenToken? mDot = null;
            bool foxLocal = !anyKeywordAsName && _options.Dialect == XSharpDialect.FoxPro;
            if (foxLocal)
            {
                (mKeyword, mDot) = TryEatFoxMPrefix();
            }
            var identifier = anyKeywordAsName && IsKeyword(CurrentKind) ? EatToken() : EatIdentifier();
            XsGreenToken? openBracket = null;
            XsGreenToken? closeBracket = null;
            SeparatedSyntaxList<ArgumentSyntax> dimensions = default;
            if (CurrentKind == XsSyntaxKind.LBRKT)
            {
                openBracket = EatToken();
                dimensions = ParseArraySub();                                               // 379 arraysub: x,y or x][y
                closeBracket = EatToken(XsSyntaxKind.RBRKT);
            }
            else if (foxLocal && !implied && modifiers.Count == 0 && CurrentKind == XsSyntaxKind.LPAREN)
            {
                openBracket = EatToken();
                dimensions = ParseParenthesizedDims();                                      // 770 localvar {IsFox}?: name '(' arraysub ')'
                closeBracket = EatToken(XsSyntaxKind.RPAREN);
            }
            XsGreenToken? assign = null;
            ExpressionSyntax? initializer = null;
            if (CurrentKind is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ)
            {
                assign = EatToken();
                initializer = ParseExpression();
            }
            XsGreenToken? asKeyword = null;
            TypeSyntax? type = null;
            if (CurrentKind is XsSyntaxKind.AS or XsSyntaxKind.IS)
            {
                asKeyword = EatToken();
                type = ParseType();
            }
            return XsSyntaxFactory.VariableDeclarator(_pool.ToListAndFree(modifiers), mKeyword, mDot, identifier, openBracket, dimensions, closeBracket, assign, initializer,
                asKeyword, type);
        }

        /// <summary>
        /// XSharp.g4 1073 varidentifier / 1076 varidentifierName: the optional M. prefix (FOX_M DOT) in front of a declared name. The lexer
        /// makes M a keyword (FOX_M) only in FoxPro and only in front of a '.', so this reads nothing in the other dialects. Only taken when
        /// a name follows the '.' (ANTLR's (FOX_M DOT)? identifier).
        /// </summary>
        private (XsGreenToken? MKeyword, XsGreenToken? MDot) TryEatFoxMPrefix()
        {
            if (IsFoxMPrefixAt(0))
            {
                var m = EatToken();
                return (m, EatToken());
            }
            return (null, null);
        }

        /// <summary>The token at <paramref name="offset"/> starts an M. prefix with a name behind it (<see cref="TryEatFoxMPrefix"/>).</summary>
        private bool IsFoxMPrefixAt(int offset)
            => PeekKind(offset) == XsSyntaxKind.FOX_M && PeekKind(offset + 1) == XsSyntaxKind.DOT &&
                (IsIdentifierLike(PeekKind(offset + 2)) || IsTypeKeyword(PeekKind(offset + 2)));

        /// <summary>
        /// The dims of a FoxPro array in parentheses, after the '(' (XSharp.g4 localvar {IsFox}?, foxdimvar): expression {, expression}, an
        /// omitted dimension an empty argument (as <see cref="ParseArraySub"/>). The caller eats the ')'.
        /// </summary>
        private SeparatedSyntaxList<ArgumentSyntax> ParseParenthesizedDims()
        {
            var builder = _pool.AllocateSeparated<ArgumentSyntax>();
            if (CurrentKind != XsSyntaxKind.RPAREN)
            {
                while (true)
                {
                    var expression = CurrentKind is XsSyntaxKind.COMMA or XsSyntaxKind.RPAREN || IsEndOfStatement ? null : ParseExpression();
                    builder.Add(XsSyntaxFactory.Argument(null, null, null, null, null, null, null, expression));
                    if (CurrentKind != XsSyntaxKind.COMMA)
                    {
                        break;
                    }
                    builder.AddSeparator(EatToken());
                }
            }
            return _pool.ToListAndFree(builder);
        }

        /// <summary>XSharp.g4 631: RETURN [VOID | expr] eos (VOID parses as a name).</summary>
        private ReturnStatementSyntax ParseReturn()
        {
            var keyword = EatToken();
            var expression = IsEndOfStatement ? null : ParseExpression();
            return XsSyntaxFactory.ReturnStatement(keyword, expression, EatEos());
        }

        private static bool IsIfBlockEnd(XsSyntaxKind kind)
            => kind is XsSyntaxKind.ELSEIF or XsSyntaxKind.ELSE or XsSyntaxKind.ENDIF or XsSyntaxKind.END;

        /// <summary>XSharp.g4 618..621: IF cond [THEN] eos block (ELSEIF cond [THEN] eos block)* [ELSE eos block] (END [IF] | ENDIF) eos.</summary>
        private IfStatementSyntax ParseIf()
        {
            var ifKeyword = EatToken();
            var condition = ParseExpression();
            var then = TryEatToken(XsSyntaxKind.THEN);                                     // 705 condBlock
            var eos = EatEos();
            var statements = ParseStatementBlock(IsIfBlockEnd);
            var elseIfs = _pool.Allocate<ElseIfClauseSyntax>();
            while (CurrentKind == XsSyntaxKind.ELSEIF)
            {
                var elseIfKeyword = EatToken();
                var elseIfCondition = ParseExpression();
                var elseIfThen = TryEatToken(XsSyntaxKind.THEN);
                var elseIfEos = EatEos();
                var elseIfStatements = ParseStatementBlock(IsIfBlockEnd);
                elseIfs.Add(XsSyntaxFactory.ElseIfClause(elseIfKeyword, elseIfCondition, elseIfThen, elseIfEos, elseIfStatements));
            }
            ElseClauseSyntax? elseClause = null;
            if (CurrentKind == XsSyntaxKind.ELSE)
            {
                var elseKeyword = EatToken();
                var elseEos = EatEos();
                elseClause = XsSyntaxFactory.ElseClause(elseKeyword, elseEos, ParseStatementBlock(IsIfBlockEnd));
            }
            var end = ParseEndClause(XsSyntaxKind.ENDIF, XsSyntaxKind.ENDIF, XsSyntaxKind.END);
            return XsSyntaxFactory.IfStatement(ifKeyword, condition, then, eos, statements, _pool.ToListAndFree(elseIfs), elseClause, end);
        }

        private static bool IsDoWhileEnd(XsSyntaxKind kind) => kind is XsSyntaxKind.ENDDO or XsSyntaxKind.END;

        /// <summary>XSharp.g4 603..605: [DO] WHILE cond eos block (END [DO | WHILE] | ENDDO) eos.</summary>
        private DoWhileStatementSyntax ParseDoWhile()
        {
            var doKeyword = TryEatToken(XsSyntaxKind.DO);
            var whileKeyword = EatToken(XsSyntaxKind.WHILE);
            var condition = ParseExpression();
            var eos = EatEos();
            var statements = ParseStatementBlock(IsDoWhileEnd);
            var end = ParseEndClause(XsSyntaxKind.ENDDO, XsSyntaxKind.ENDDO, XsSyntaxKind.END);
            return XsSyntaxFactory.DoWhileStatement(doKeyword, whileKeyword, condition, eos, statements, end);
        }

        private static bool IsCaseBlockEnd(XsSyntaxKind kind)
            => kind is XsSyntaxKind.CASE or XsSyntaxKind.OTHERWISE or XsSyntaxKind.ENDCASE or XsSyntaxKind.END;

        /// <summary>XSharp.g4 623..626: DO CASE eos (CASE cond eos block)* [OTHERWISE eos block] (END [CASE] | ENDCASE) eos.</summary>
        private DoCaseStatementSyntax ParseDoCase()
        {
            var doKeyword = EatToken();
            var caseKeyword = EatToken();
            var eos = EatEos();
            var clauses = _pool.Allocate<CaseClauseSyntax>();
            while (CurrentKind == XsSyntaxKind.CASE)
            {
                var keyword = EatToken();
                var condition = ParseExpression();
                var caseEos = EatEos();
                clauses.Add(XsSyntaxFactory.CaseClause(keyword, condition, caseEos, ParseStatementBlock(IsCaseBlockEnd)));
            }
            OtherwiseClauseSyntax? otherwise = null;
            if (CurrentKind == XsSyntaxKind.OTHERWISE)
            {
                var keyword = EatToken();
                var otherwiseEos = EatEos();
                otherwise = XsSyntaxFactory.OtherwiseClause(keyword, otherwiseEos, ParseStatementBlock(IsCaseBlockEnd));
            }
            var end = ParseEndClause(XsSyntaxKind.ENDCASE, XsSyntaxKind.ENDCASE, XsSyntaxKind.END);
            return XsSyntaxFactory.DoCaseStatement(doKeyword, caseKeyword, eos, _pool.ToListAndFree(clauses), otherwise, end);
        }

        private static bool IsForEnd(XsSyntaxKind kind) => kind is XsSyntaxKind.NEXT or XsSyntaxKind.ENDFOR;

        /// <summary>
        /// XSharp.g4 statement #forStmt (608..616): FOR (expr (:= | =) expr | ([LOCAL] IMPLIED | VAR) id (:= | =) expr | LOCAL id
        /// (:= | =) expr [AS type]) (TO | UPTO | DOWNTO) expr [STEP expr] eos block (NEXT [id] | ENDFOR | END FOR) eos. The
        /// declaration keywords are read as in variableDeclaration (<see cref="ParseVariableDeclarationKeywords"/>); FOR EACH
        /// (FoxPro, where EACH is a keyword) is the FOREACH statement.
        /// </summary>
        private StatementSyntax ParseFor()
        {
            if (PeekKind(1) == XsSyntaxKind.EACH)
            {
                return ParseForeach();
            }
            var forKeyword = EatToken();
            var (localKeyword, varKeyword) = ParseVariableDeclarationKeywords();
            var declaration = localKeyword != null || varKeyword != null;
            var variable = declaration ? XsSyntaxFactory.NameExpression(EatIdentifier()) : ParseTerm();
            var assign = CurrentKind is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.ASSIGN_OP);
            _forHeaderDepth++;                  // TO, UPTO, DOWNTO and STEP end the values (FOR VAR i := (INT) record TO 10, CanFollowOperandHere)
            var initialValue = ParseExpression();
            XsGreenToken? asKeyword = null;
            TypeSyntax? type = null;
            if (localKeyword != null && varKeyword == null && CurrentKind == XsSyntaxKind.AS)
            {
                asKeyword = EatToken();
                type = ParseType();
            }
            var toKeyword = CurrentKind is XsSyntaxKind.TO or XsSyntaxKind.UPTO or XsSyntaxKind.DOWNTO ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.TO);
            var finalValue = ParseExpression();
            var stepKeyword = TryEatToken(XsSyntaxKind.STEP);
            var stepValue = stepKeyword != null ? ParseExpression() : null;
            _forHeaderDepth--;
            var eos = EatEos();
            var statements = ParseStatementBlock(IsForEnd);
            var end = ParseEndClause(XsSyntaxKind.NEXT, XsSyntaxKind.NEXT, XsSyntaxKind.ENDFOR);
            return XsSyntaxFactory.ForStatement(forKeyword, localKeyword, varKeyword, variable, assign, initialValue, asKeyword, type, toKeyword, finalValue,
                stepKeyword, stepValue, eos, statements, end);
        }

        /// <summary>
        /// True when the token at <paramref name="offset"/> can be the loop variable of a FOREACH: a name that is not the IN keyword
        /// in front of the container (FOREACH AWAIT in IN c names a variable 'in'). AWAIT, VAR and IMPLIED are keywords only when
        /// such a name follows them, otherwise they are the name (FOREACH await IN c). After VAR and IMPLIED the lexer makes a
        /// keyword such as IN an ID (fixPositionalKeyword), so FOREACH var IN c is an error, as for the compiler.
        /// </summary>
        private bool IsForeachVariableAt(int offset)
        {
            var kind = PeekKind(offset);
            return IsIdentifierAt(offset) && (kind != XsSyntaxKind.IN || PeekKind(offset + 1) == XsSyntaxKind.IN);
        }

        /// <summary>
        /// XSharp.g4 statement #foreachStmt (649..657): (FOREACH | FOR EACH) [AWAIT] (IMPLIED id | id [AS type] | VAR id) IN expr eos
        /// block (NEXT | ENDFOR | END FOR) eos. EACH is a keyword in FoxPro only (the compiler's lexer decides).
        /// </summary>
        private ForeachStatementSyntax ParseForeach()
        {
            XsGreenToken? foreachKeyword = null;
            XsGreenToken? forKeyword = null;
            XsGreenToken? eachKeyword = null;
            if (CurrentKind == XsSyntaxKind.FOREACH)
            {
                foreachKeyword = EatToken();
            }
            else
            {
                forKeyword = EatToken();
                eachKeyword = EatToken();
            }
            var awaitKeyword = CurrentKind == XsSyntaxKind.AWAIT && IsForeachVariableAt(1) ? EatToken() : null;
            var varKeyword = CurrentKind is XsSyntaxKind.VAR or XsSyntaxKind.IMPLIED && IsForeachVariableAt(1) ? EatToken() : null;
            var (mKeyword, mDot) = TryEatFoxMPrefix();
            var identifier = EatIdentifier();
            XsGreenToken? asKeyword = null;
            TypeSyntax? type = null;
            if (varKeyword == null && CurrentKind == XsSyntaxKind.AS)
            {
                asKeyword = EatToken();
                type = ParseType();
            }
            var inKeyword = EatToken(XsSyntaxKind.IN);
            var container = ParseExpression();
            var eos = EatEos();
            var statements = ParseStatementBlock(IsForEnd, ForeachLevels, suspends: awaitKeyword != null);
            var end = ParseEndClause(XsSyntaxKind.NEXT, XsSyntaxKind.NEXT, XsSyntaxKind.ENDFOR);
            return XsSyntaxFactory.ForeachStatement(foreachKeyword, forKeyword, eachKeyword, awaitKeyword, varKeyword, mKeyword, mDot, identifier, asKeyword, type, inKeyword,
                container, eos, statements, end);
        }

        private static bool IsTryBlockEnd(XsSyntaxKind kind)
            => kind is XsSyntaxKind.CATCH or XsSyntaxKind.FINALLY or XsSyntaxKind.ENDTRY or XsSyntaxKind.END;

        private static bool IsTryEnd(XsSyntaxKind kind) => kind is XsSyntaxKind.ENDTRY or XsSyntaxKind.END;

        /// <summary>
        /// XSharp.g4 statement #tryStmt (661..664): TRY eos block (CATCH catchBlock?)* [FINALLY eos block] (END [TRY] | ENDTRY) eos.
        /// The blocks stop at CATCH, FINALLY and the end line of the TRY (or of an enclosing block); without its end line the
        /// TRY has a missing END. ENDTRY is a keyword only where the lexer makes it one (FoxPro; XsParser's VS lexer
        /// makes it one in every dialect, quirk Q54, not reproduced).
        /// </summary>
        private TryStatementSyntax ParseTry()
        {
            var tryKeyword = EatToken();
            var eos = EatEos();
            var block = ParseStatementBlock(IsTryBlockEnd, GuardedBlockLevels);
            var catches = _pool.Allocate<CatchClauseSyntax>();
            while (CurrentKind == XsSyntaxKind.CATCH)
            {
                catches.Add(ParseCatchClause());
            }
            var finallyClause = CurrentKind == XsSyntaxKind.FINALLY ? ParseFinallyClause(IsTryEnd, GuardedBlockLevels) : null;
            var end = ParseEndClause(XsSyntaxKind.END, XsSyntaxKind.ENDTRY, XsSyntaxKind.END);
            return XsSyntaxFactory.TryStatement(tryKeyword, eos, block, _pool.ToListAndFree(catches), finallyClause, end);
        }

        /// <summary>
        /// XSharp.g4 catchBlock (718): CATCH [TO] [id] [AS type] [WHEN expr] eos block. TO (the old form) is always the keyword,
        /// as ANTLR enters the optional (TO)? first; WHEN followed by an expression is the filter, not the name.
        /// </summary>
        private CatchClauseSyntax ParseCatchClause()
        {
            var catchKeyword = EatToken();
            var toKeyword = TryEatToken(XsSyntaxKind.TO);
            var (mKeyword, mDot) = TryEatFoxMPrefix();
            XsGreenToken? identifier = null;
            if (mKeyword != null)
            {
                identifier = EatIdentifier();
            }
            else if (IsIdentifierAt(0) && !IsCatchFilterKeyword())
            {
                identifier = EatToken();
            }
            XsGreenToken? asKeyword = null;
            TypeSyntax? type = null;
            if (CurrentKind == XsSyntaxKind.AS)
            {
                asKeyword = EatToken();
                type = ParseType();
            }
            XsGreenToken? whenKeyword = null;
            ExpressionSyntax? filter = null;
            if (CurrentKind == XsSyntaxKind.WHEN)
            {
                whenKeyword = EatToken();
                filter = ParseExpression();
            }
            var eos = EatEos();
            var block = ParseStatementBlock(IsTryBlockEnd, GuardedBlockLevels);
            return XsSyntaxFactory.CatchClause(catchKeyword, toKeyword, mKeyword, mDot, identifier, asKeyword, type, whenKeyword, filter, eos, block);
        }

        /// <summary>WHEN after CATCH [TO] starts the filter unless the line ends after it or AS / WHEN follows (then it is the name).</summary>
        private bool IsCatchFilterKeyword()
            => CurrentKind == XsSyntaxKind.WHEN && !IsEndOfStatementKind(PeekKind(1)) && PeekKind(1) is not (XsSyntaxKind.AS or XsSyntaxKind.WHEN);

        /// <summary>FINALLY eos block (XSharp.g4 tryStmt and seqStmt); the block stops at <paramref name="isEnd"/>.</summary>
        private FinallyClauseSyntax ParseFinallyClause(Func<XsSyntaxKind, bool> isEnd, int levels)
        {
            var finallyKeyword = EatToken();
            var eos = EatEos();
            return XsSyntaxFactory.FinallyClause(finallyKeyword, eos, ParseStatementBlock(isEnd, levels));
        }

        private static bool IsSequenceBlockEnd(XsSyntaxKind kind)
            => kind is XsSyntaxKind.RECOVER or XsSyntaxKind.FINALLY or XsSyntaxKind.ENDSEQUENCE or XsSyntaxKind.END;

        private static bool IsRecoverBlockEnd(XsSyntaxKind kind)
            => kind is XsSyntaxKind.FINALLY or XsSyntaxKind.ENDSEQUENCE or XsSyntaxKind.END;

        private static bool IsSequenceEnd(XsSyntaxKind kind) => kind is XsSyntaxKind.ENDSEQUENCE or XsSyntaxKind.END;

        /// <summary>
        /// XSharp.g4 statement #seqStmt (636..640): BEGIN SEQUENCE eos block [RECOVER recoverBlock] [FINALLY eos block]
        /// (END [SEQUENCE] | ENDSEQUENCE) eos. ENDSEQUENCE is a keyword only where the lexer makes it one (Xbase++;
        /// XsParser's VS lexer makes it one in every dialect, quirk Q54, not reproduced).
        /// </summary>
        private SequenceStatementSyntax ParseSequence()
        {
            var beginKeyword = EatToken();
            var sequenceKeyword = EatToken();
            var eos = EatEos();
            var block = ParseStatementBlock(IsSequenceBlockEnd, SequenceLevels);
            RecoverClauseSyntax? recover = null;
            if (CurrentKind == XsSyntaxKind.RECOVER)
            {
                recover = ParseRecoverClause();
            }
            var finallyClause = CurrentKind == XsSyntaxKind.FINALLY ? ParseFinallyClause(IsSequenceEnd, SequenceLevels) : null;
            var end = ParseEndClause(XsSyntaxKind.END, XsSyntaxKind.ENDSEQUENCE, XsSyntaxKind.END);
            return XsSyntaxFactory.SequenceStatement(beginKeyword, sequenceKeyword, eos, block, recover, finallyClause, end);
        }

        /// <summary>XSharp.g4 recoverBlock (721): RECOVER [USING id] eos block.</summary>
        private RecoverClauseSyntax ParseRecoverClause()
        {
            var recoverKeyword = EatToken();
            XsGreenToken? usingKeyword = null;
            XsGreenToken? identifier = null;
            if (CurrentKind == XsSyntaxKind.USING)
            {
                usingKeyword = EatToken();
                identifier = EatIdentifier();
            }
            var eos = EatEos();
            return XsSyntaxFactory.RecoverClause(recoverKeyword, usingKeyword, identifier, eos, ParseStatementBlock(IsRecoverBlockEnd, SequenceLevels));
        }

        private static bool IsRepeatEnd(XsSyntaxKind kind) => kind == XsSyntaxKind.UNTIL;

        /// <summary>
        /// UNTIL at the cursor is the UNTIL line of a REPEAT unless the next token continues an expression that starts with the
        /// name 'until' (keywordsoft); '(' opens the condition: UNTIL (n &gt; 3).
        /// </summary>
        private bool IsUntilClause() => CurrentKind == XsSyntaxKind.UNTIL && !ContinuesAsName(PeekKind(1), callContinues: false);

        /// <summary>
        /// XSharp.g4 statement #repeatStmt (644..647): REPEAT eos block UNTIL expr eos. Without its UNTIL line (the block ends
        /// at the terminator of an enclosing block or the next member) the UNTIL keyword, the condition and its EOS are missing.
        /// </summary>
        private RepeatStatementSyntax ParseRepeat()
        {
            var repeatKeyword = EatToken();
            var eos = EatEos();
            var block = ParseStatementBlock(IsRepeatEnd);
            if (!IsUntilClause())
            {
                return XsSyntaxFactory.RepeatStatement(repeatKeyword, eos, block, XsGreenToken.Missing(XsSyntaxKind.UNTIL), CreateMissingName(),
                    XsGreenToken.Missing(XsSyntaxKind.EOS));
            }
            var untilKeyword = EatToken();
            var condition = ParseExpression();
            return XsSyntaxFactory.RepeatStatement(repeatKeyword, eos, block, untilKeyword, condition, EatEos());
        }

        /// <summary>
        /// The end line of a block that closes with END [keyword] where <see cref="CurrentBlockEndKind"/> maps END keyword to
        /// the keyword itself (END SWITCH, END LOCK, END USING, ...): it is an end line only when it starts with END, so a line
        /// that starts with the keyword (a nested SWITCH, USING VAR x := ...) is not. <paramref name="kind"/> is the
        /// CurrentBlockEndKind of the line, <paramref name="keyword"/> the keyword that may follow END.
        /// </summary>
        private bool IsEndLineOf(XsSyntaxKind kind, XsSyntaxKind keyword)
            => CurrentKind == XsSyntaxKind.END && (kind == XsSyntaxKind.END || kind == keyword);

        /// <summary>
        /// SWITCH at the start of a statement is the statement keyword unless the next token continues an expression that starts
        /// with the name 'switch' (keywordsoft). 'switch(x)' is a call, unless the line after it is a CASE or OTHERWISE line:
        /// then ANTLR's prediction takes the switchStmt (SWITCH (n) / CASE 1 / ...).
        /// </summary>
        private bool IsSwitchStatementStart()
        {
            var next = PeekKind(1);
            if (next != XsSyntaxKind.LPAREN)
            {
                return !ContinuesAsName(next, callContinues: false);
            }
            int i = 2;
            while (PeekKind(i) is not (XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken))
            {
                i++;
            }
            while (PeekKind(i) == XsSyntaxKind.EOS)
            {
                i++;
            }
            return PeekKind(i) is XsSyntaxKind.CASE or XsSyntaxKind.OTHERWISE;
        }

        private bool IsSwitchSectionEnd(XsSyntaxKind kind)
            => kind is XsSyntaxKind.CASE or XsSyntaxKind.OTHERWISE || IsEndLineOf(kind, XsSyntaxKind.SWITCH);

        private bool IsSwitchEnd(XsSyntaxKind kind) => IsEndLineOf(kind, XsSyntaxKind.SWITCH);

        /// <summary>
        /// XSharp.g4 statement #switchStmt (674..676): [BEGIN | DO] SWITCH expr eos switchBlock+ END [SWITCH] eos. The sections
        /// stop at CASE, OTHERWISE and the end line of the SWITCH (or of an enclosing block). A CASE line inside a DO CASE (or
        /// another SWITCH) of a section belongs to that inner statement while it is open: its own clause loop takes it before
        /// the section sees it. Without its end line the SWITCH has a missing END. Without any section (the grammar needs one,
        /// switchBlock+) the SWITCH gets a missing CASE section in front of its end line: missing CASE, missing name, missing EOS
        /// and an empty block (two diagnostics, both modes).
        /// </summary>
        private SwitchStatementSyntax ParseSwitch()
        {
            // XSharp.g4: statement #switchStmt
            var beginKeyword = CurrentKind == XsSyntaxKind.SWITCH ? null : EatToken();
            var switchKeyword = EatToken();
            var expression = ParseExpression();
            var eos = EatEos();
            var sections = _pool.Allocate<SwitchSectionSyntax>();
            while (CurrentKind is XsSyntaxKind.CASE or XsSyntaxKind.OTHERWISE)
            {
                sections.Add(ParseSwitchSection());
            }
            if (sections.Count == 0)
            {
                sections.Add(XsSyntaxFactory.SwitchSection(XsSyntaxKind.CaseSwitchSection, XsGreenToken.Missing(XsSyntaxKind.CASE), null, CreateMissingName(),
                    null, null, null, null, null, XsGreenToken.Missing(XsSyntaxKind.EOS), XsSyntaxFactory.StatementBlock(default)));
            }
            var end = ParseEndClause(XsSyntaxKind.END, IsSwitchEnd);
            return XsSyntaxFactory.SwitchStatement(beginKeyword, switchKeyword, expression, eos, _pool.ToListAndFree(sections), end);
        }

        /// <summary>
        /// XSharp.g4 switchBlock (710..716): CASE expr [WHEN expr] eos block | CASE name AS type [WHEN expr] eos block |
        /// OTHERWISE eos block. CASE name AS is the type pattern (an expression never continues with AS).
        /// </summary>
        private SwitchSectionSyntax ParseSwitchSection()
        {
            if (CurrentKind == XsSyntaxKind.OTHERWISE)
            {
                var otherwiseKeyword = EatToken();
                var otherwiseEos = EatEos();
                return XsSyntaxFactory.SwitchSection(XsSyntaxKind.OtherwiseSwitchSection, null, otherwiseKeyword, null, null, null, null, null, null,
                    otherwiseEos, ParseStatementBlock(IsSwitchSectionEnd, GuardedBlockLevels));
            }
            var caseKeyword = EatToken();
            var kind = XsSyntaxKind.CaseSwitchSection;
            ExpressionSyntax? value = null;
            XsGreenToken? identifier = null;
            XsGreenToken? asKeyword = null;
            TypeSyntax? type = null;
            if (IsIdentifierAt(0) && PeekKind(1) == XsSyntaxKind.AS)
            {
                kind = XsSyntaxKind.TypeCaseSwitchSection;
                identifier = EatToken();
                asKeyword = EatToken();
                type = ParseType();
            }
            else
            {
                value = ParseExpression();
            }
            XsGreenToken? whenKeyword = null;
            ExpressionSyntax? filter = null;
            if (CurrentKind == XsSyntaxKind.WHEN)
            {
                whenKeyword = EatToken();
                filter = ParseExpression();
            }
            var eos = EatEos();
            return XsSyntaxFactory.SwitchSection(kind, caseKeyword, null, value, identifier, asKeyword, type, whenKeyword, filter, eos,
                ParseStatementBlock(IsSwitchSectionEnd, GuardedBlockLevels));
        }

        /// <summary>XSharp.g4 blockTokens (702): the keywords of BEGIN SCOPE / CHECKED / UNCHECKED / UNSAFE ... END [blockTokens].</summary>
        private static bool IsBlockToken(XsSyntaxKind kind)
            => kind is XsSyntaxKind.SCOPE or XsSyntaxKind.CHECKED or XsSyntaxKind.UNCHECKED or XsSyntaxKind.UNSAFE;

        /// <summary>
        /// The end line of a BEGIN <paramref name="keyword"/> block: END, END <paramref name="keyword"/>, and for the blockTokens
        /// blocks END followed by any of the blockTokens (XSharp.g4 e=END (Key2=blockTokens)?).
        /// </summary>
        private bool IsBlockStatementEnd(XsSyntaxKind kind, XsSyntaxKind keyword)
            => IsEndLineOf(kind, keyword) || (CurrentKind == XsSyntaxKind.END && IsBlockToken(keyword) && IsBlockToken(kind));

        /// <summary>
        /// XSharp.g4 statement #blockStmt (666..668, 677..683, 688..690): BEGIN LOCK expr | BEGIN USING [AWAIT] (expr |
        /// variableDeclaration) | BEGIN FIXED variableDeclaration | BEGIN (SCOPE | CHECKED | UNCHECKED | UNSAFE), then eos block
        /// END [keyword] eos. AWAIT is the keyword unless the line ends after it or it continues an expression as a name.
        /// Without its end line the block has a missing END.
        /// </summary>
        private BlockStatementSyntax ParseBlockStatement()
        {
            var beginKeyword = EatToken();
            var keyword = EatToken();
            var keywordKind = keyword.Kind;
            var kind = keywordKind switch
            {
                XsSyntaxKind.LOCK => XsSyntaxKind.LockStatement,
                XsSyntaxKind.USING => XsSyntaxKind.UsingStatement,
                XsSyntaxKind.FIXED => XsSyntaxKind.FixedStatement,
                XsSyntaxKind.SCOPE => XsSyntaxKind.ScopeStatement,
                XsSyntaxKind.CHECKED => XsSyntaxKind.CheckedStatement,
                XsSyntaxKind.UNCHECKED => XsSyntaxKind.UncheckedStatement,
                _ => XsSyntaxKind.UnsafeStatement,
            };
            XsGreenToken? awaitKeyword = null;
            ExpressionSyntax? expression = null;
            VariableDeclarationSyntax? declaration = null;
            switch (kind)
            {
                case XsSyntaxKind.LockStatement:
                    expression = ParseExpression();
                    break;
                case XsSyntaxKind.UsingStatement:
                    if (CurrentKind == XsSyntaxKind.AWAIT
                        && (PeekKind(1) is XsSyntaxKind.LOCAL or XsSyntaxKind.VAR or XsSyntaxKind.IMPLIED || IsAwaitOperatorAt(0)))
                    {
                        awaitKeyword = EatToken();
                    }
                    if (CurrentKind is XsSyntaxKind.LOCAL or XsSyntaxKind.VAR or XsSyntaxKind.IMPLIED && IsDeclarationKeyword(0))
                    {
                        declaration = ParseVariableDeclaration();
                    }
                    else
                    {
                        expression = ParseExpression();
                    }
                    break;
                case XsSyntaxKind.FixedStatement:
                    declaration = ParseVariableDeclaration();
                    break;
            }
            var eos = EatEos();
            var block = ParseStatementBlock(k => IsBlockStatementEnd(k, keywordKind), GuardedBlockLevels, suspends: awaitKeyword != null);
            var end = ParseEndClause(XsSyntaxKind.END, k => IsBlockStatementEnd(k, keywordKind));
            return XsSyntaxFactory.BlockStatement(kind, beginKeyword, keyword, awaitKeyword, expression, declaration, eos, block, end);
        }

        /// <summary>
        /// The declaration keywords of XSharp.g4 variableDeclaration (724..726) and forStmt (610, 611): [LOCAL] IMPLIED, VAR or LOCAL,
        /// each only when a name (or IMPLIED after LOCAL) follows (<see cref="IsDeclarationKeyword"/>; 'var := 1' is a name). Var is
        /// the IMPLIED or VAR token. Both are null when no keyword is there.
        /// </summary>
        private (XsGreenToken? Local, XsGreenToken? Var) ParseVariableDeclarationKeywords()
        {
            XsGreenToken? localKeyword = null;
            XsGreenToken? varKeyword = null;
            if (CurrentKind == XsSyntaxKind.LOCAL && IsDeclarationKeyword(0))
            {
                localKeyword = EatToken();
            }
            if ((CurrentKind == XsSyntaxKind.IMPLIED || (CurrentKind == XsSyntaxKind.VAR && localKeyword == null)) && IsDeclarationKeyword(0))
            {
                varKeyword = EatToken();
            }
            return (localKeyword, varKeyword);
        }

        /// <summary>
        /// XSharp.g4 variableDeclaration (724..726): ([LOCAL] IMPLIED | VAR) variableDeclarator {, variableDeclarator} | LOCAL
        /// variableDeclarator {, variableDeclarator} [AS type]; variableDeclarator (728): name (:= | =) expr. The declarators
        /// have no type of their own. Without a declaration keyword (BEGIN FIXED p := ...) the LOCAL keyword is missing.
        /// </summary>
        private VariableDeclarationSyntax ParseVariableDeclaration()
        {
            var (localKeyword, varKeyword) = ParseVariableDeclarationKeywords();
            localKeyword ??= varKeyword == null ? XsGreenToken.Missing(XsSyntaxKind.LOCAL) : null;
            var declarators = _pool.AllocateSeparated<VariableDeclaratorSyntax>();
            while (true)
            {
                var identifier = EatIdentifier();
                var assign = CurrentKind is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.ASSIGN_OP);
                var initializer = ParseExpression();
                declarators.Add(XsSyntaxFactory.VariableDeclarator(default, null, null, identifier, null, default, null, assign, initializer, null, null));
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                declarators.AddSeparator(EatToken());
            }
            XsGreenToken? asKeyword = null;
            TypeSyntax? type = null;
            if (varKeyword == null && CurrentKind == XsSyntaxKind.AS)
            {
                asKeyword = EatToken();
                type = ParseType();
            }
            return XsSyntaxFactory.VariableDeclaration(localKeyword, varKeyword, _pool.ToListAndFree(declarators), asKeyword, type);
        }

        private static bool IsWithEnd(XsSyntaxKind kind) => kind is XsSyntaxKind.ENDWITH or XsSyntaxKind.END;

        /// <summary>
        /// WITH at the start of a statement is the statement keyword unless the next token continues an expression that starts
        /// with the name 'with' (keywordsoft: with:Value, with := 1, with(x)). A ':' or '.' separated from WITH by white space
        /// starts the implicit member of a nested WITH (WITH .Length inside WITH c, C969), which ANTLR's prediction takes as the
        /// withBlock when its END WITH follows. Ide mode decides on the blank. Compiler mode
        /// follows ANTLR's verdict instead: WITH followed by ':', '.' or '(' (with or without a blank: ANTLR sees no white
        /// space) is the statement only when an END line for it follows (<see cref="HasEndAhead"/>): with :x := 1 alone is the
        /// assignment to with:x, WITH (o) ... END WITH a WITH on the parenthesized o (probes a04..a07).
        /// </summary>
        private bool IsWithStatementStart()
        {
            var next = PeekKind(1);
            if (_mode == XsParseMode.Compiler && next is XsSyntaxKind.COLON or XsSyntaxKind.DOT or XsSyntaxKind.LPAREN)
            {
                return HasEndAhead(IsWithEnd);
            }
            if (next is XsSyntaxKind.COLON or XsSyntaxKind.DOT)
            {
                return CurrentToken.TrailingTrivia != null || PeekToken(1).LeadingTrivia != null;
            }
            return !ContinuesAsName(next, callContinues: true);
        }

        /// <summary>What a line means for the block nesting scan of <see cref="HasEndAhead"/>.</summary>
        private enum BlockLine
        {
            /// <summary>Any other line.</summary>
            Other,
            /// <summary>A line that opens a statement block closed by an END line (IF, DO WHILE, FOR, TRY, BEGIN SEQUENCE, a plain WITH, ...).</summary>
            Opener,
            /// <summary>A middle line of an enclosing statement (ELSE, ELSEIF, CASE, OTHERWISE, CATCH, FINALLY, RECOVER).</summary>
            Middle,
            /// <summary>An END line that can close a WITH: a lone END, END WITH, ENDWITH.</summary>
            WithEnd,
            /// <summary>Any other END line of a statement block (ENDIF, END IF, ENDDO, NEXT, ENDCASE, UNTIL, END TRY, ...).</summary>
            OtherEnd,
        }

        /// <summary>
        /// The kind of the line that starts at token <paramref name="offset"/> for the nesting scan (nothing is consumed). Soft keywords
        /// (FOREACH, TRY, REPEAT, SWITCH, UNTIL) count only when the next token does not continue an expression; a WITH line counts as an
        /// opener only without the ambiguity <see cref="IsWithStatementStart"/> resolves (not before ':', '.', '(' or another name
        /// continuation), as ANTLR then prefers the outer WITH (probe w05).
        /// </summary>
        private BlockLine BlockLineAt(int offset)
        {
            var first = PeekKind(offset);
            var second = PeekKind(offset + 1);
            switch (first)
            {
                case XsSyntaxKind.ENDWITH:
                    return BlockLine.WithEnd;
                case XsSyntaxKind.END:
                    return second is XsSyntaxKind.WITH or XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken ? BlockLine.WithEnd : BlockLine.OtherEnd;
                case XsSyntaxKind.ENDIF:
                case XsSyntaxKind.ENDDO:
                case XsSyntaxKind.ENDCASE:
                case XsSyntaxKind.NEXT:
                case XsSyntaxKind.ENDFOR:
                case XsSyntaxKind.ENDTRY:
                case XsSyntaxKind.ENDSEQUENCE:
                    return BlockLine.OtherEnd;
                case XsSyntaxKind.UNTIL:
                    // as IsUntilClause: '(' opens the condition (UNTIL (n > 3) ends the REPEAT)
                    return ContinuesAsName(second, callContinues: false) ? BlockLine.Other : BlockLine.OtherEnd;
                case XsSyntaxKind.LOCAL:
                case XsSyntaxKind.UNSAFE:
                case XsSyntaxKind.ASYNC:
                    // [UNSAFE | ASYNC] LOCAL FUNCTION / PROCEDURE: its body is a block that its END FUNCTION / END PROCEDURE closes
                    return IsLocalFunctionStartAt(offset) ? BlockLine.Opener : BlockLine.Other;
                case XsSyntaxKind.IF:
                case XsSyntaxKind.WHILE:
                case XsSyntaxKind.FOR:
                    return BlockLine.Opener;
                case XsSyntaxKind.DO:
                    return second is XsSyntaxKind.WHILE or XsSyntaxKind.CASE or XsSyntaxKind.SWITCH ? BlockLine.Opener : BlockLine.Other;
                case XsSyntaxKind.BEGIN:
                    return second is XsSyntaxKind.SEQUENCE or XsSyntaxKind.SWITCH or XsSyntaxKind.LOCK or XsSyntaxKind.USING or XsSyntaxKind.FIXED
                        or XsSyntaxKind.SCOPE or XsSyntaxKind.CHECKED or XsSyntaxKind.UNCHECKED or XsSyntaxKind.UNSAFE ? BlockLine.Opener : BlockLine.Other;
                case XsSyntaxKind.FOREACH:
                case XsSyntaxKind.TRY:
                case XsSyntaxKind.REPEAT:
                case XsSyntaxKind.SWITCH:
                    return ContinuesAsName(second, callContinues: true) || (IsEndOfStatementKind(second) && first is XsSyntaxKind.FOREACH or XsSyntaxKind.SWITCH)
                        ? BlockLine.Other : BlockLine.Opener;
                case XsSyntaxKind.WITH:
                    return ContinuesAsName(second, callContinues: true) || second is XsSyntaxKind.COLON or XsSyntaxKind.DOT || IsEndOfStatementKind(second)
                        ? BlockLine.Other : BlockLine.Opener;
                case XsSyntaxKind.ELSE:
                case XsSyntaxKind.ELSEIF:
                case XsSyntaxKind.CASE:
                case XsSyntaxKind.OTHERWISE:
                case XsSyntaxKind.CATCH:
                case XsSyntaxKind.FINALLY:
                case XsSyntaxKind.RECOVER:
                    return BlockLine.Middle;
                default:
                    return BlockLine.Other;
            }
        }

        /// <summary>
        /// The line at token <paramref name="offset"/> starts a local function (XSharp.g4 localfuncproc: [UNSAFE | ASYNC ...] LOCAL
        /// FUNCTION | PROCEDURE), as <see cref="LocalFunctionModifiersLength"/> and the statement dispatcher see it.
        /// </summary>
        private bool IsLocalFunctionStartAt(int offset)
        {
            int n = offset;
            while (PeekKind(n) is XsSyntaxKind.UNSAFE or XsSyntaxKind.ASYNC)
            {
                n++;
            }
            return PeekKind(n) == XsSyntaxKind.LOCAL && PeekKind(n + 1) is XsSyntaxKind.FUNCTION or XsSyntaxKind.PROCEDURE;
        }

        /// <summary>The line at token <paramref name="offset"/> is the END line of a local function: END FUNCTION, END PROCEDURE, ENDFUNC, ENDPROC.</summary>
        private bool IsLocalFunctionEndAt(int offset)
            => PeekKind(offset) is XsSyntaxKind.ENDFUNC or XsSyntaxKind.ENDPROC
                || (PeekKind(offset) == XsSyntaxKind.END && PeekKind(offset + 1) is XsSyntaxKind.FUNCTION or XsSyntaxKind.PROCEDURE);

        /// <summary>What an IF line is by itself (<see cref="IfLineAt"/>).</summary>
        private enum IfLine
        {
            /// <summary>The ifStmt: no conditional call.</summary>
            Block,
            /// <summary>IF(cond, a, b) at the start of the line: the ifStmt with a condition in parentheses of three expressions, or an expression.</summary>
            Either,
            /// <summary>An expression statement: IF(cond, a, ) with an empty argument, or an expression list IF(cond, a, b), c.</summary>
            Expression,
        }

        /// <summary>
        /// The kind of the IF line at token <paramref name="offset"/> (nothing is consumed): XSharp.g4 618 ifStmt and 1050 iif, which
        /// takes the keyword IF as well as IIF, start alike when three expressions in parentheses follow (<c>IF(cond, a(), b())</c>).
        /// </summary>
        private IfLine IfLineAt(int offset)
        {
            int i = offset + 1;
            if (PeekKind(i) != XsSyntaxKind.LPAREN)
            {
                return IfLine.Block;
            }
            int commas = 1;                 // bit n: the parentheses have a reading with n commas (n <= 2)
            bool emptyArgument = false;
            int depth = 0;
            int curly = 0;
            bool inQuery = false;
            bool inOrderBy = false;
            while (true)
            {
                var kind = PeekKind(i);
                switch (kind)
                {
                    case XsSyntaxKind.LPAREN:
                    case XsSyntaxKind.LBRKT:
                        depth++;
                        break;
                    case XsSyntaxKind.LCURLY:
                        depth++;
                        curly++;
                        break;
                    case XsSyntaxKind.RBRKT:
                        depth--;
                        break;
                    case XsSyntaxKind.RCURLY:
                        depth--;
                        curly--;
                        break;
                    case XsSyntaxKind.COMMA when depth == 1 && !inOrderBy:
                        commas <<= 1;
                        emptyArgument |= PeekKind(i + 1) is XsSyntaxKind.COMMA or XsSyntaxKind.RPAREN;
                        break;
                    case XsSyntaxKind.FROM when depth == 1 && IsQueryStartAt(i):
                        inQuery = true;
                        break;
                    case XsSyntaxKind.ORDERBY or XsSyntaxKind.SELECT or XsSyntaxKind.GROUP when depth == 1:
                        inOrderBy = inQuery && kind == XsSyntaxKind.ORDERBY;    // its orderings, up to the SELECT or GROUP
                        break;
                    case XsSyntaxKind.LT or XsSyntaxKind.ASTYPE or XsSyntaxKind.IS when depth == 1:
                        int end = SkipTypeWithCommas(i);
                        if (kind == XsSyntaxKind.LT && IsIdentifierLike(PeekKind(i - 1))
                            && PeekKind(end) is XsSyntaxKind.LPAREN or XsSyntaxKind.LCURLY or XsSyntaxKind.COLON or XsSyntaxKind.DOT)
                        {
                            // a < b, c > (d) is a generic call or two comparisons (also with an array, or with :P and .P in a WITH block)
                            // the commas of generic arguments in the second comparison (a < b, c<INT, STRING>.d > (e)) separate no arguments
                            commas |= commas << CommasOfTypeArguments(i, end, nested: true) | commas << CommasOfTypeArguments(i, end, nested: false);
                        }
                        i = end;
                        continue;
                    case XsSyntaxKind.RPAREN:
                        depth--;
                        break;
                    case XsSyntaxKind.EndOfFileToken:
                    case XsSyntaxKind.EOS when curly == 0:      // the statements of a block lambda have their own ends
                        return IfLine.Block;
                }
                i++;
                if (depth <= 0)
                {
                    break;
                }
            }
            if ((commas & 0b100) == 0)
            {
                return IfLine.Block;
            }
            if (emptyArgument)
            {
                return IfLine.Expression;
            }
            while (true)
            {
                var kind = PeekKind(i);
                switch (kind)
                {
                    case XsSyntaxKind.LPAREN:
                    case XsSyntaxKind.LBRKT:
                    case XsSyntaxKind.LCURLY:
                        depth++;
                        break;
                    case XsSyntaxKind.RPAREN:
                    case XsSyntaxKind.RBRKT:
                    case XsSyntaxKind.RCURLY:
                        depth--;
                        break;
                    case XsSyntaxKind.COMMA when depth == 0:
                        return IfLine.Expression;
                    case XsSyntaxKind.LT or XsSyntaxKind.ASTYPE or XsSyntaxKind.IS when depth == 0:
                        i = SkipTypeWithCommas(i);
                        continue;
                    case XsSyntaxKind.THEN when depth == 0:
                        return IfLine.Block;
                    case XsSyntaxKind.EndOfFileToken:
                    case XsSyntaxKind.EOS when depth <= 0:
                        return IfLine.Either;
                }
                i++;
            }
        }

        /// <summary>
        /// The offset behind the type at token <paramref name="offset"/> of an expression, when one starts there: the commas of generic
        /// arguments separate no arguments of the IF(cond, a, b) around it. A '&lt;' starts generic arguments by the rule that makes a name
        /// in an expression generic (<see cref="IsAtGenericArgumentsInExpression"/>), or the element type of a literal array
        /// (&lt;Pair&lt;INT, STRING&gt;&gt;{ ... }); behind ASTYPE and IS stands a type. Otherwise the offset of the next token (a comparison).
        /// </summary>
        private int SkipTypeWithCommas(int offset)
        {
            int end = offset + 1;
            if (PeekKind(offset) != XsSyntaxKind.LT)
            {
                return ScanType(ref end) ? end : offset + 1;
            }
            if (!ScanTypeArgumentList(offset, out end))
            {
                return offset + 1;
            }
            var previous = PeekKind(offset - 1);
            bool isType = IsIdentifierLike(previous)
                ? IsGenericNameEndAt(end) || IsArrayRanksBeforeBraceAt(end)
                : PeekKind(end) == XsSyntaxKind.LCURLY && !IsOperandEnd(previous);
            return isType ? end : offset + 1;
        }

        /// <summary>A token that ends an operand and is no name: a '&lt;' behind it compares (A(1) &lt; b, c &gt; {d}).</summary>
        private static bool IsOperandEnd(XsSyntaxKind kind)
            => kind is XsSyntaxKind.RPAREN or XsSyntaxKind.RBRKT or XsSyntaxKind.RCURLY || IsLiteral(kind);

        /// <summary>
        /// The commas between the generic arguments from the '&lt;' at token <paramref name="offset"/> up to <paramref name="end"/>, the
        /// nested lists included if <paramref name="nested"/> and array ranks not; 3 stands for more (<see cref="IfLineAt"/> looks for two).
        /// </summary>
        private int CommasOfTypeArguments(int offset, int end, bool nested)
        {
            int commas = 0;
            int brackets = 0;
            int lists = 0;
            for (int i = offset; i < end && commas < 3; i++)
            {
                switch (PeekKind(i))
                {
                    case XsSyntaxKind.LBRKT:
                        brackets++;
                        break;
                    case XsSyntaxKind.RBRKT:
                        brackets--;
                        break;
                    case XsSyntaxKind.LT:
                        lists++;
                        break;
                    case XsSyntaxKind.GT:
                        lists--;
                        break;
                    case XsSyntaxKind.COMMA when brackets == 0 && (nested || lists == 1):
                        commas++;
                        break;
                }
            }
            return commas;
        }

        /// <summary>
        /// The IF at the start of a statement is the statement keyword (618 ifStmt), not the conditional call IF(cond, a, b) as an
        /// expression statement (<see cref="IfLineAt"/>). ANTLR's prediction reads the whole body and takes the ifStmt, the first
        /// alternative, when the body has an END line for it: <see cref="HasEndAhead"/>. The same in both modes.
        /// </summary>
        private bool IsIfStatementStart() => IfLineAt(0) switch
        {
            IfLine.Block => true,
            IfLine.Expression => false,
            _ => HasSpareIfEnd() && HasEndAhead(IsIfBlockEnd),
        };

        /// <summary>
        /// The lines behind the current one have an END line that is left over when every nested statement and every open block has
        /// its own: the simple condition that an IF(cond, a, b) without a block fails in front of the exact <see cref="HasEndAhead"/>.
        /// It reads the lines up to the end of the member, so the cost of many such lines in one body grows with their square
        /// (some thousand of them take seconds, as with ANTLR).
        /// </summary>
        private bool HasSpareIfEnd() => SpareEnds() > 0;

        /// <summary>
        /// The END lines from the cursor to the end of the member, less one for each nested statement and each block open at the cursor:
        /// at most so many IF(cond, a, b) lines can be statement blocks.
        /// </summary>
        private int SpareEnds()
        {
            int start = _index;
            int body = _blockTerminators.Count > 0 ? Math.Min(_bodyBlockBase, _blockTerminators.Count - 1) : -1;
            int spare = body < 0 ? 0 : -(_blockTerminators.Count - 1 - body);
            bool inTypeMember = _inTypeMember;
            try
            {
                int i = 0;
                while (true)
                {
                    _index = start;
                    while (PeekKind(i) is not (XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken))
                    {
                        i++;
                    }
                    if (PeekKind(i) == XsSyntaxKind.EndOfFileToken)
                    {
                        return spare;
                    }
                    i++;
                    var line = BlockLineAt(i);
                    if (line is BlockLine.WithEnd or BlockLine.OtherEnd || IsLocalFunctionEndAt(i))
                    {
                        spare++;
                        continue;
                    }
                    _index = start + i;
                    if (IsAtMemberBoundary(inBody: true, inTypeMember))
                    {
                        return spare;
                    }
                    _index = start;
                    if (line == BlockLine.Opener && (PeekKind(i) != XsSyntaxKind.IF || IfLineAt(i) == IfLine.Block))
                    {
                        spare--;
                    }
                }
            }
            finally
            {
                _index = start;
            }
        }

        /// <summary>
        /// Speculative scan (nothing is consumed) standing in for ANTLR's full-context prediction of a statement block that would start at
        /// the cursor and end on a line of <paramref name="isEnd"/>: a WITH (Compiler mode, <see cref="IsWithStatementStart"/>)
        /// or an IF(cond, a, b) (<see cref="IsIfStatementStart"/>). It models the blocks that are
        /// open at the cursor as the parse sees them: the would-be block innermost, then the statement blocks on
        /// <see cref="_blockTerminators"/> down to the innermost body block (<see cref="_bodyBlockBase"/>: an entity
        /// body, an accessor body, a local function body or a block lambda body, <see cref="ParseBodyBlock"/>). The lines behind the
        /// current one are read in order; on a line outside nested statements (nested ones by <see cref="BlockLineAt"/>) the
        /// innermost open block is asked first, with its own terminator predicate, as <see cref="IsAtBlockTerminator"/> does in the parse:
        /// <list type="bullet">
        /// <item>while the block is open, a line it ends on (WITH: a lone END, END WITH, ENDWITH) closes it, a middle line of it (ELSE of
        /// an IF) keeps it open; a line any block below it ends on (an ELSE, an ENDIF, END GET, the body's END line or the next member,
        /// '}') makes it no block: it would stop there without its END;</item>
        /// <item>then each enclosing statement block in turn: a line its predicate holds on is its END line (Top is lowered) or a middle line
        /// (ELSE, CASE, CATCH ...: it stays open); a line an outer block ends on first means that block loses its END (the lone
        /// END was the IF's);</item>
        /// <item>when every enclosing block is closed, the body itself must end on a line it can end on (<see cref="IsBodyEndLineAtCursor"/>:
        /// any for an entity body, also the end of the file; the accessor's END line; END FUNCTION of a local function; the lambda's
        /// '}'), so the block did not take the END line the body needs (a GET body whose lone END the WITH
        /// took: no WITH).</item>
        /// </list>
        /// A member boundary inside nested statements makes it no block; a nested local function is a block whose END FUNCTION / END
        /// PROCEDURE / ENDFUNC / ENDPROC closes it and is no member boundary. Without an open block (a parser that parses single statements)
        /// only the block's end is looked for. A nested line IF(cond, a, b) that can be both (<see cref="IfLine.Either"/>) is read both ways:
        /// the scan keeps a set of states, and one that gets to the end makes the block.
        /// </summary>
        private bool HasEndAhead(Func<XsSyntaxKind, bool> isEnd)
        {
            int start = _index;
            int body = _blockTerminators.Count > 0 ? Math.Min(_bodyBlockBase, _blockTerminators.Count - 1) : -1;
            bool inTypeMember = _inTypeMember;
            int spareEnds = -1;                         // read when the first IF(cond, a, b) line needs it
            var states = new List<ScanState> { new ScanState("", open: true, _blockTerminators.Count - 1) };
            var next = new List<ScanState>();
            try
            {
                int i = 0;
                while (states.Count > 0)
                {
                    // to the start of the next line
                    _index = start;
                    while (PeekKind(i) is not (XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken))
                    {
                        i++;
                    }
                    if (PeekKind(i) == XsSyntaxKind.EndOfFileToken)
                    {
                        // an entity body may end at the end of the file (its END line is optional), the other bodies need theirs
                        return _bodyBlockKind == BodyKind.Entity && states.Exists(s => !s.Open && s.Top <= body && s.Nested.Length == 0);
                    }
                    i++;
                    var line = BlockLineAt(i);
                    bool localFunction = line == BlockLine.Opener && IsLocalFunctionStartAt(i);
                    bool localFunctionEnd = IsLocalFunctionEndAt(i);
                    var ifLine = PeekKind(i) == XsSyntaxKind.IF ? IfLineAt(i) : IfLine.Block;
                    _index = start + i;
                    var kind = BlockEndKindAtCursor();
                    next.Clear();
                    foreach (var state in states)
                    {
                        if (state.Nested.Length > 0)
                        {
                            if (localFunctionEnd && state.Nested.IndexOf(NestedLocalFunction) >= 0)
                            {
                                // the END line of a nested local function closes it and is no member boundary (IsInLocalFunctionBody)
                                next.Add(state.WithNested(state.Nested.Substring(0, state.Nested.Length - 1)));
                                continue;
                            }
                            if (IsAtMemberBoundary(inBody: true, inTypeMember))
                            {
                                continue;
                            }
                            char innermost = state.Nested[state.Nested.Length - 1];
                            if (line == BlockLine.Middle)
                            {
                                if (innermost != NestedEitherIf || IsIfBlockEnd(kind))
                                {
                                    next.Add(state);
                                }
                                continue;
                            }
                            if (line is BlockLine.WithEnd or BlockLine.OtherEnd)
                            {
                                if (innermost == NestedEitherIf ? IsIfBlockEnd(kind) : innermost == NestedIf || kind != XsSyntaxKind.ENDIF)
                                {
                                    next.Add(state.WithNested(state.Nested.Substring(0, state.Nested.Length - 1)));
                                }
                                continue;
                            }
                        }
                        else if (state.Open)
                        {
                            if (isEnd(kind))
                            {
                                if (line == BlockLine.Middle)
                                {
                                    next.Add(state);    // the ELSE or ELSEIF of the IF
                                    continue;
                                }
                                if (body < 0)
                                {
                                    return true;        // no block model (a parser of single statements)
                                }
                                next.Add(new ScanState("", open: false, state.Top));    // its END line; then the enclosing blocks, then the body's own end
                                continue;
                            }
                            if (FirstTerminatedBlock(kind, state.Top, body) >= 0)
                            {
                                continue;               // a block below ends here: the block would have no END line
                            }
                        }
                        else if (state.Top > body)
                        {
                            int ended = FirstTerminatedBlock(kind, state.Top, body);
                            if (ended == state.Top)
                            {
                                // the END line or a middle line of the innermost enclosing block
                                next.Add(line == BlockLine.Middle ? state : new ScanState("", open: false, state.Top - 1));
                                continue;
                            }
                            if (ended >= 0)
                            {
                                continue;               // an outer block ends before the inner one got its END line
                            }
                        }
                        else if (_blockTerminators[body](kind))
                        {
                            if (IsBodyEndLineAtCursor(kind))
                            {
                                return true;            // every block is closed: the body must end on a line it can end on
                            }
                            continue;
                        }
                        if (line != BlockLine.Opener || ifLine != IfLine.Block)
                        {
                            next.Add(state);
                        }
                        if (line == BlockLine.Opener && ifLine != IfLine.Expression)
                        {
                            char nested = localFunction ? NestedLocalFunction : ifLine == IfLine.Either ? NestedEitherIf
                                : kind == XsSyntaxKind.IF ? NestedIf : NestedBlock;
                            if (nested == NestedEitherIf)
                            {
                                if (spareEnds < 0)
                                {
                                    _index = start;
                                    spareEnds = Math.Max(0, SpareEnds());
                                    _index = start + i;
                                }
                                if (state.Nested.Split(NestedEitherIf).Length > spareEnds)
                                {
                                    continue;           // more blocks than END lines
                                }
                            }
                            next.Add(state.WithNested(state.Nested + nested));
                        }
                    }
                    if (ifLine == IfLine.Either || next.Count > 1)
                    {
                        states = next.Distinct().Take(MaxScanStates).ToList();
                    }
                    else
                    {
                        (states, next) = (next, states);
                    }
                }
                return false;
            }
            finally
            {
                _index = start;
            }
        }

        /// <summary>The nested blocks of a <see cref="ScanState"/>: an IF, an IF(cond, a, b) read as a statement, a local function, any other.</summary>
        private const char NestedIf = 'I', NestedEitherIf = 'E', NestedLocalFunction = 'F', NestedBlock = 'B';

        /// <summary>The states <see cref="HasEndAhead"/> follows at most (the readings with the fewest nested blocks first).</summary>
        private const int MaxScanStates = 256;

        /// <summary>One reading of the lines so far in <see cref="HasEndAhead"/>.</summary>
        private readonly struct ScanState : IEquatable<ScanState>
        {
            public ScanState(string nested, bool open, int top)
            {
                Nested = nested;
                Open = open;
                Top = top;
            }

            /// <summary>The nested blocks open at the line, innermost last.</summary>
            public readonly string Nested;

            /// <summary>The block the scan is for has not ended.</summary>
            public readonly bool Open;

            /// <summary>The innermost open enclosing block (index on <see cref="_blockTerminators"/>).</summary>
            public readonly int Top;

            public ScanState WithNested(string nested) => new ScanState(nested, Open, Top);

            public bool Equals(ScanState other) => Nested == other.Nested && Open == other.Open && Top == other.Top;

            public override bool Equals(object? obj) => obj is ScanState other && Equals(other);

            public override int GetHashCode() => (Nested.GetHashCode() * 397) ^ (Top * 2 + (Open ? 1 : 0));
        }

        /// <summary>
        /// The highest index from <paramref name="top"/> down to <paramref name="body"/> whose block terminator holds for the line at the
        /// cursor (<paramref name="kind"/> from <see cref="BlockEndKindAtCursor"/>), -1 when none does (<see cref="HasEndAhead"/>).
        /// </summary>
        private int FirstTerminatedBlock(XsSyntaxKind kind, int top, int body)
        {
            for (int b = top; b >= body && b >= 0; b--)
            {
                if (_blockTerminators[b](kind))
                {
                    return b;
                }
            }
            return -1;
        }

        /// <summary>The innermost body block being parsed: its index on <see cref="_blockTerminators"/> (<see cref="ParseBodyBlock"/>).</summary>
        private int _bodyBlockBase;

        /// <summary>The kinds of body blocks (<see cref="ParseBodyBlock"/>), by the line they end on.</summary>
        private enum BodyKind
        {
            /// <summary>A function, method, constructor ... body: ends at the next member or its optional END line.</summary>
            Entity,
            /// <summary>A multi-line accessor body: its END line (END, END GET ...) is required in Compiler mode.</summary>
            Accessor,
            /// <summary>A LOCAL FUNCTION / LOCAL PROCEDURE body: ends at END FUNCTION, END PROCEDURE, ENDFUNC, ENDPROC.</summary>
            LocalFunction,
            /// <summary>A block lambda or multi-line codeblock body: ends at its '}'.</summary>
            Lambda,
        }

        /// <summary>The kind of the innermost body block being parsed (<see cref="_bodyBlockBase"/>).</summary>
        private BodyKind _bodyBlockKind;

        /// <summary>
        /// <see cref="ParseStatementBlock"/> for a body of <paramref name="kind"/>: records its index as <see cref="_bodyBlockBase"/>, the
        /// bottom of the block model of <see cref="HasEndAhead"/>, and its kind.
        /// </summary>
        private StatementBlockSyntax ParseBodyBlock(BodyKind kind, Func<XsSyntaxKind, bool> isTerminator)
        {
            int outer = _bodyBlockBase;
            var outerKind = _bodyBlockKind;
            _bodyBlockBase = _blockTerminators.Count;
            _bodyBlockKind = kind;
            var block = ParseStatementBlock(isTerminator);
            _bodyBlockBase = outer;
            _bodyBlockKind = outerKind;
            return block;
        }

        /// <summary>
        /// The line at the cursor, on which the innermost body's terminator holds (<paramref name="kind"/> from
        /// <see cref="BlockEndKindAtCursor"/>), is a line the body can end on without a diagnostic: any (the next member, END FUNCTION ...)
        /// for an entity body, the accessor's END line for an accessor (Compiler mode), END FUNCTION / END PROCEDURE for a local function,
        /// the '}' for a block lambda (<see cref="HasEndAhead"/>).
        /// </summary>
        private bool IsBodyEndLineAtCursor(XsSyntaxKind kind) => _bodyBlockKind switch
        {
            BodyKind.Accessor => CurrentKind == XsSyntaxKind.END && IsAccessorEndFollower(PeekKind(1)),
            BodyKind.LocalFunction => kind is XsSyntaxKind.ENDFUNC or XsSyntaxKind.ENDPROC,
            BodyKind.Lambda => kind == XsSyntaxKind.RCURLY,
            _ => true,
        };

        /// <summary>
        /// XSharp.g4 statement #withBlock (684..686): WITH expr [AS type [foxclasslib]] eos block (END [WITH] | ENDWITH) eos.
        /// ENDWITH is a keyword only where the lexer makes it one (FoxPro); the FoxPro class library after the type is not
        /// supported (skipped tokens on the EOS). Without its end line the WITH has a missing END.
        /// </summary>
        private WithStatementSyntax ParseWith()
        {
            var withKeyword = EatToken();
            var expression = ParseExpression();
            XsGreenToken? asKeyword = null;
            TypeSyntax? type = null;
            if (CurrentKind == XsSyntaxKind.AS)
            {
                asKeyword = EatToken();
                type = ParseType();
            }
            var eos = EatEos();
            var block = ParseStatementBlock(IsWithEnd, GuardedBlockLevels);
            var end = ParseEndClause(XsSyntaxKind.END, XsSyntaxKind.ENDWITH, XsSyntaxKind.END);
            return XsSyntaxFactory.WithStatement(withKeyword, expression, asKeyword, type, eos, block, end);
        }
    }
}
