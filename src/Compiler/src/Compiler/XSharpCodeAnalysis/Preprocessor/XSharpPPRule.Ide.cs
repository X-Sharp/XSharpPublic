//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using System;
using System.Collections.Generic;
#if !MACROCOMPILER
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
#endif

namespace Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax
{
    /// <summary>The read-only questions of the IDE parser to a rule, and the marking of UDC keywords; the compile path calls none of them.</summary>
    internal partial class PPRule
    {
        /// <summary>
        /// A token of the rule's result (also inside an optional result clause) is a <c>#text</c> directive
        /// (<see cref="XSharpLexer.PP_TEXT"/>): the result starts a text block (<c>TEXT TO x</c> of the standard header). The IDE
        /// parser's TEXT decision.
        /// </summary>
        internal bool ResultStartsText => HasTextToken(_resulttokens);

        private static bool HasTextToken(PPResultToken[] tokens)
        {
            if (tokens == null)
            {
                return false;
            }
            foreach (var token in tokens)
            {
                if (token.Token?.Type == XSharpLexer.PP_TEXT || HasTextToken(token.OptionalElements))
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>
        /// The rule's first match token takes <paramref name="word"/> as the preprocessor compares a source token with it
        /// (<see cref="stringEquals"/>): the rule word itself, for a #command or #translate also an abbreviation of at least four
        /// characters, never a longer word; #ycommand and #ytranslate case-sensitive. For a restricted first marker each of its first
        /// words counts. A read-only question for the IDE parser's first-word tests; the preprocessor does not call it.
        /// </summary>
        internal bool FirstWordMatches(string word)
        {
            if (string.IsNullOrEmpty(word) || _matchtokens.Length == 0)
            {
                return false;
            }
            var first = _matchtokens[0];
            if (!hasMultiKeys)
            {
                return first.Token != null && stringEquals(_type, first.Token.Text, word, VOPreprocessorBehaviour);
            }
            var words = first.Tokens;
            for (int i = 0; i < words.Length; i++)
            {
                // a restricted marker's word list with its commas: a word at the start or behind a comma starts an alternative
                if ((i == 0 || words[i - 1].Type == XSharpLexer.COMMA) && words[i].Type != XSharpLexer.COMMA
                    && stringEquals(_type, words[i].Text, word, VOPreprocessorBehaviour))
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>The first token of the rule's match pattern: the rule location of a marked UDC keyword (VSParser <c>UDCLocation</c>).</summary>
        internal XSharpToken FirstMatchToken => _matchtokens.Length > 0 ? _matchtokens[0].Token : null;

        /// <summary>
        /// Marks the tokens that were matched with tokens in the UDC with the keyword color, as the VSParser build does after a match:
        /// every token that is not an operator gets the type UDC_KEYWORD and keeps a copy of itself as <c>Original</c>; in the VSParser
        /// build it also gets the rule location and type. Since our token may be a clone, we change the Type of the source token.
        /// <paramref name="marked"/> is called for every marked token. The compiler path never calls this method.
        /// </summary>
        internal void MarkUdcKeywords(List<XSharpToken> matched, Action<XSharpToken> marked = null)
        {
            foreach (var token in matched)
            {
                if (!token.IsOperator())
                {
                    var original = new XSharpToken(token);
                    token.Type = XSharpLexer.UDC_KEYWORD;
#if VSPARSER
                    token.UDCLocation = this.FirstMatchToken;
                    token.UDCType = (byte)this.Type;
#endif
                    token.Original = original;
                    marked?.Invoke(token);
                }
            }
        }
    }

    /// <summary>The questions of the IDE rule set to a rule dictionary, and the copy of a rules-only run.</summary>
    internal partial class PPRuleDictionary
    {
        /// <summary>
        /// A copy with new lists that holds the same rule objects in the same order: rules added to the copy do not reach this
        /// dictionary.
        /// </summary>
        internal PPRuleDictionary Clone()
        {
            var clone = new PPRuleDictionary();
            foreach (var pair in _rules)
            {
                var list = new PPRules(pair.Value.Key);
                list.AddRange(pair.Value);
                clone._rules.Add(pair.Key, list);
            }
            return clone;
        }

        /// <summary>Every rule once (a rule with several keys is listed under each of them), in no particular order; tests and the IDE rule set.</summary>
        internal IEnumerable<PPRule> Rules
        {
            get
            {
                var seen = new HashSet<PPRule>();
                foreach (var list in _rules.Values)
                {
                    foreach (var rule in list)
                    {
                        if (seen.Add(rule))
                        {
                            yield return rule;
                        }
                    }
                }
            }
        }

        /// <summary>The keys of the rule lists (the lookup keys of <see cref="HasKeyFor"/>); the IDE rule set's prefilter.</summary>
        internal IEnumerable<string> Keys => _rules.Keys;

        /// <summary>
        /// <see cref="FindMatchingRule(IList{XSharpToken}, out PPMatchRange[], out List{XSharpToken}, int)"/> would find a rule list
        /// for a first token <paramref name="text"/>: the full text or, when longer than four characters, its first four are a key
        /// (ignoring case, as the dictionary). The IDE parser's UDC prefilter.
        /// </summary>
        internal bool HasKeyFor(string text)
        {
            if (string.IsNullOrEmpty(text))
            {
                return false;
            }
            if (_rules.ContainsKey(text))
            {
                return true;
            }
            return text.Length > 4 && _rules.ContainsKey(text.Substring(0, 4));
        }
    }
}
