//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// The token logic of the line formatter and of the line keywords, moved
// verbatim out of LineFormatter and XSharpClassifier.BuildLineKeywords. No Microsoft.VisualStudio types: the callers keep the
// editor work (ITextEdit, line states, settings) and pass what the logic reads.
using System;
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.LanguageService.Colorizer;
using XSharpModel;

namespace XSharp.LanguageService
{
    /// <summary>The token decisions of the line formatter and the line keywords over the token seam (IXsTokenSource).</summary>
    internal static class LineTokenConsumers
    {
        /// <summary>
        /// The case changes of one line (LineFormatter.FormatToken for every token of the line, in order): for every change the
        /// start, the length and the new text, as the formatter passes them to ITextEdit.Replace (the length is the new
        /// text's, as today).
        /// </summary>
        /// <param name="lineTokens">The line lexed alone (IXsTokenSource.LexLine).</param>
        /// <param name="formatKeyword">The keyword case transform (XLiterals.FormatKeyword with the KeywordCase setting).</param>
        /// <param name="syncKeywords">The KeywordCase setting is not None.</param>
        /// <param name="udcKeywordCase">XEditorSettings.UDCKeywordCase.</param>
        /// <param name="identifierCase">XEditorSettings.IdentifierCase.</param>
        /// <param name="identifierCaseOf">The spelling of an identifier (its first occurrence in the document, else the
        /// identifier itself); called only for identifiers whose case is synced.</param>
        internal static IList<(int Start, int Length, string Text)> CaseEdits(IList<IToken> lineTokens, Func<string, string> formatKeyword,
            bool syncKeywords, bool udcKeywordCase, bool identifierCase, Func<string, string> identifierCaseOf)
        {
            var edits = new List<(int Start, int Length, string Text)>();
            IToken lastToken = null;
            foreach (var token in lineTokens)
            {
                FormatToken(edits, token, lastToken, formatKeyword, syncKeywords, udcKeywordCase, identifierCase, identifierCaseOf);
                lastToken = token;
            }
            return edits;
        }

        private static void FormatToken(List<(int Start, int Length, string Text)> edits, IToken token, IToken lastToken,
            Func<string, string> formatKeyword, bool syncKeywordCase, bool udcKeywordCase, bool identifierCase,
            Func<string, string> identifierCaseOf)
        {
            if (token.Channel == XSharpLexer.Hidden ||
                token.Channel == XSharpLexer.PREPROCESSORCHANNEL ||
                token.Type == XSharpLexer.TEXT_STRING_CONST)
                return;
            bool syncKeyword = false;
            bool syncID = false;
            switch (token.Type)
            {
                case XSharpLexer.ID:
                    if (lastToken != null)
                    {
                        switch (lastToken.Type)
                        {
                            // do not sync case in Fields, Methods, Namespaces
                            // These require a lookup in the Database.
                            // We can do that later if we want.
                            case XSharpLexer.COLON:
                            case XSharpLexer.DOT:
                                syncID = false;
                                break;
                            case XSharpLexer.WS:
                            default:
                                syncID = identifierCase;
                                break;
                        }
                    }
                    else
                    {
                        syncID = identifierCase;
                    }
                    break;
                case XSharpLexer.UDC_KEYWORD:                   // This is a keyword but we handle
                    syncKeyword = udcKeywordCase;
                    break;
                //case XSharpLexer.NAMEOF:
                //case XSharpLexer.SIZEOF:
                //case XSharpLexer.TYPEOF:
                //    // these are keywords but should be excluded I think
                //    syncKeyword = false;
                //    break;

                case XSharpLexer.TRUE_CONST:        // Constant
                case XSharpLexer.FALSE_CONST:       // Constant
                case XSharpLexer.MACRO:             // __TERM__
                    syncKeyword = syncKeywordCase;
                    break;
                default:
                    if (token.Type >= XSharpLexer.FIRST_NULL && token.Type <= XSharpLexer.LAST_NULL)
                    {
                        syncKeyword = syncKeywordCase;
                    }
                    else if (XSharpLexer.IsPPKeyword(token.Type))
                    {
                        syncKeyword = false;
                    }
                    else if (XSharpLexer.IsKeyword(token.Type) || XSharpLexer.IsWordOperator(token.Type))
                    {
                        syncKeyword = syncKeywordCase;
                    }
                    break;
            }
            if (syncKeyword)
            {
                var keyword = token.Text;
                var transform = formatKeyword(keyword);
                if (string.Compare(transform, keyword) != 0)
                {
                    edits.Add((token.StartIndex, transform.Length, transform));
                }
            }
            if (syncID)
            {
                var id = token.Text;
                var transform = identifierCaseOf(id);
                if (string.Compare(transform, id) != 0)
                {
                    edits.Add((token.StartIndex, transform.Length, transform));
                }
            }
        }

        /// <summary>
        /// The token part of LineFormatter.CanChangeLine (the caller answers an empty line and a TEXT block line first): false
        /// for a line without tokens, a line whose first token other than whitespace is a comment or the text of a TEXT block.
        /// </summary>
        /// <param name="lineTokens">The tokens that start on the line (IXsTokenSource.LineTokens(line, false)).</param>
        internal static bool CanChangeLine(IList<IToken> lineTokens)
        {
            var tokens = lineTokens;
            if (tokens.Count > 0)
            {
                var token = tokens.Where((t) => t.Type != XSharpLexer.WS).FirstOrDefault();
                if (token == null)
                    return true;  // should not happen
                if (XSharpLexer.IsComment(token.Type))
                    return false;
                if (token.Type == XSharpLexer.TEXT_STRING_CONST)
                    return false;
                return true;
            }
            return false;
        }

        /// <summary>
        /// The first keywords of every line that has tokens (XSharpLineKeywords.Tokens2Keyword of LineTokens(line, false)), in
        /// line order; the whole-file read of XSharpClassifier.BuildLineKeywords (0 based lines).
        /// </summary>
        internal static IEnumerable<(int Line, XKeyword Keyword)> LineKeywords(IXsTokenSource s)
        {
            int count = s.LineCount;
            for (int line = 0; line < count; line++)
            {
                var tokens = s.LineTokens(line, false);
                if (tokens.Count > 0)
                {
                    yield return (line, XSharpLineKeywords.Tokens2Keyword(tokens));
                }
            }
        }

        // ---- group 1b: comment command, identifier matching, implement-interface light bulb, proximity expressions ----

        /// <summary>
        /// The ML_COMMENT token that starts the block comment <paramref name="line"/> is in (CommentCommand.OnMultiLineComment):
        /// when the line has the MultiLineComments flag, the first ML_COMMENT that starts on the line or on a line above it,
        /// walking upward to line 0; null otherwise.
        /// </summary>
        /// <param name="line">The 0 based line of the selection start.</param>
        /// <param name="hasMultiLineComments">The line state of a line holds LineFlags.MultiLineComments (asked for
        /// <paramref name="line"/> only).</param>
        internal static IToken MultiLineCommentStart(IXsTokenSource s, int line, Func<int, bool> hasMultiLineComments)
        {
            if (hasMultiLineComments(line))
            {
                do
                {
                    // Find token that starts the ML comment
                    var tokens = s.LineTokens(line, false);
                    foreach (XSharpToken t in tokens)
                    {
                        if (t.Type == XSharpLexer.ML_COMMENT)
                        {
                            return t;
                        }
                    }
                    if (line > 0)
                    {
                        line = line - 1;
                    }
                    else
                    {
                        break;
                    }
                } while (true);
            }
            return null;
        }

        /// <summary>
        /// The position rule of the matching taggers (AbstractMatchingTagger.matchesPosition): <paramref name="position"/> is
        /// in <paramref name="token"/> (start and stop index inclusive).
        /// </summary>
        internal static bool MatchesPosition(IToken token, int position)
        {
            return token.StartIndex <= position && token.StopIndex >= position;
        }

        /// <summary>
        /// The identifier at <paramref name="position"/> (IdentifierMatchingTagger.GetTags): the first ID token of
        /// <paramref name="lineTokens"/> that <see cref="MatchesPosition"/>; null when there is none.
        /// </summary>
        /// <param name="lineTokens">The tokens of the caret line with its continued lines (LineTokens(line, true)).</param>
        internal static IToken IdentifierAt(IList<IToken> lineTokens, int position)
        {
            foreach (var token in lineTokens)
            {
                if (token.Type == XSharpLexer.ID && MatchesPosition(token, position))
                {
                    return token;
                }
            }
            return null;
        }

        /// <summary>
        /// The token part of ImplementInterfaceSuggestedActionsSource.SearchImplement (the caller checks the EntityStart state
        /// of <paramref name="entityLine"/> first): an IMPLEMENTS token on the entity line or on the lines after it whose flags
        /// hold IsContinued. False when the entity line has no tokens.
        /// </summary>
        /// <param name="flagsOf">The line state of a line (XSharpLineState.Get).</param>
        internal static bool EntityImplements(IXsTokenSource s, int entityLine, Func<int, LineFlags> flagsOf)
        {
            var fulllineTokens = new List<IToken>();
            var lineNumber = entityLine;
            LineFlags lineState;
            // the old per-line dictionary had no list for a line without tokens
            var lineTokens = s.LineTokens(lineNumber, false);
            if (lineTokens.Count == 0)
                return false;
            //
            fulllineTokens.AddRange(lineTokens);
            // Check if the following line is continuing this one
            do
            {
                lineNumber++;
                lineState = flagsOf(lineNumber);
                if (lineState.HasFlag(LineFlags.IsContinued))
                {
                    lineTokens = s.LineTokens(lineNumber, false);
                    fulllineTokens.AddRange(lineTokens);
                    continue;
                }
            } while (lineState.HasFlag(LineFlags.IsContinued));
            // Now, search for IMPLEMENT
            bool found = false;
            foreach (var token in fulllineTokens)
            {
                if (token.Type == XSharpLexer.IMPLEMENTS)
                {
                    found = true;
                    break;
                }
            }
            return found;
        }

        /// <summary>
        /// The proximity expressions of the debugger (XSharpLanguageService.GetProximityExpressions and addtokens): the tokens
        /// of every line from <paramref name="firstLine"/> on for <paramref name="lineCount"/> lines, each with its continued
        /// lines (LineTokens(line, true)), in one list; then every identifier chain (ID, ':', '.', SELF, SUPER; any other
        /// token, hidden ones included, ends it) and every literal is added to <paramref name="list"/>. Throws when a line is
        /// out of range, before anything is added (the old per-line read threw there).
        /// </summary>
        /// <param name="firstLine">The 0 based first line.</param>
        /// <param name="localName">The spelling of a chain's first identifier (the declared name of a local or parameter, else
        /// the identifier).</param>
        internal static void AddProximityExpressions(IXsTokenSource s, int firstLine, int lineCount, Func<string, string> localName, IList<string> list)
        {
            var tokens = new List<IToken>();
            for (int i = firstLine; i < firstLine + lineCount; i++)
            {
                if (i < 0 || i >= s.LineCount)
                    throw new ArgumentOutOfRangeException(nameof(firstLine), "line " + i.ToString() + " is out of range");
                tokens.AddRange(s.LineTokens(i, true));
            }
            AddTokens(tokens, list, localName);
        }

        private static void AddTokens(List<IToken> tokens, IList<string> list, Func<string, string> localName)
        {
            try
            {
                string expression = "";
                foreach (var token in tokens)
                {
                    var type = token.Type;
                    switch (type)
                    {
                        case XSharpLexer.ID:
                            if (expression.Length == 0)
                            {
                                expression = localName(token.Text);
                            }
                            else
                            {
                                expression += token.Text;
                            }
                            if (!list.Contains(expression))
                            {

                                list.Add(expression);
                            }
                            break;
                        case XSharpLexer.COLON:
                        case XSharpLexer.DOT:
                        case XSharpLexer.SELF:
                        case XSharpLexer.SUPER:
                            expression += token.Text;
                            break;
                        default:
                            if (XSharpLexer.IsLiteral(token.Type))
                            {
                                list.Add(token.Text);
                            }
                            expression = "";
                            break;
                    }
                }
            }
            catch (Exception e)
            {
                XSharp.Support.Logger.Exception(e, "Add Auto Tokens");
            }
        }
    }
}
