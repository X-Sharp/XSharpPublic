//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
//------------------------------------------------------------------------------

using System.Collections.Generic;
using System.Linq;
using XSharpModel;
using LanguageService.SyntaxTree;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.VisualStudio.Shell;
using XSharp.Settings;
namespace XSharp.LanguageService
{

    /// <summary>
    /// Static class Tools. Offer services to get TokenList, Search members, ...
    /// </summary>
    ///
    public static class XSharpTokenTools
    {

        public static bool StringEquals(string lhs, string rhs)
        {
            return XSharpCompletionSource.StringEquals(lhs, rhs);
        }

        internal static IList<IToken> GetTokenListBeforeCaret(XSharpSearchLocation location, out CompletionState state)
        {
            // The token logic is in TokenListCore and reads the location's token source
            location = AdjustStartLineNumber(location);
            return TokenListCore.GetTokenListBeforeCaret(location.Tokens, location.LineNumber, location.Position, AllowDot(location), out state);
        }

        /// <summary>The project's AllowDotForInstanceMembers (false without a project).</summary>
        private static bool AllowDot(XSharpSearchLocation location)
        {
            return location.Project?.ParseOptions?.AllowDotForInstanceMembers ?? false;
        }

        /// <summary>
        /// Call the classifier to classify the buffer. This fills the linestate and lines array
        /// </summary>
        /// <param name="location"></param>
        static void ClassifyBuffer(XSharpSearchLocation location)
        {
            var classifier = location.Snapshot.TextBuffer.GetClassifier();
            ThreadHelper.JoinableTaskFactory.Run(async ( )=>
            {
                await classifier.ClassifyWhenNeededAsync();
            });
        }


        private static XSharpSearchLocation AdjustStartLineNumber(XSharpSearchLocation location)
        {
            var line = location.LineNumber;
            var doc = location.GetDocument();
            // Without a document (Disable Syntax Colorization ticked) there are no line states; the token source is null too
            // and the token lists are empty
            if (doc == null)
                return location;
            while (line > 0  && doc.HasLineState(line, LineFlags.IsContinued))
            {
                line--;
            }
            return location.With(line, location.Position);
        }


        internal static IList<IToken> GetTokensUnderCursor(XSharpSearchLocation location, out CompletionState state)
        {
            // The token logic is in TokenListCore and reads the location's token source
            location = AdjustStartLineNumber(location);
            return TokenListCore.GetTokensUnderCursor(location.Tokens, location.LineNumber, location.Position, AllowDot(location), out state);
        }

        internal static IList<IToken> GetTokenList(XSharpSearchLocation location, out CompletionState state,
            bool includeKeywords = false, bool underCursor = false)
        {
            // The token logic is in TokenListCore and reads the location's token source (null without a document:
            // an empty list)
            location = AdjustStartLineNumber(location);
            return TokenListCore.GetTokenList(location.Tokens, location.LineNumber, location.Position, AllowDot(location), out state,
                includeKeywords, underCursor);
        }

        public static XSourceTypeSymbol FindNamespace(int position, XFile file)
        {
            if (file == null)
            {
                return null;
            }
            if (file.TypeList == null)
                return null;
            //
            XSourceTypeSymbol found = null;
            foreach (XSourceTypeSymbol eltType in file.TypeList.Values)
            {

                if (eltType.Interval.ContainsInclusive(position))
                {
                    if (eltType.Kind.IsType() && eltType.Kind != Kind.Delegate)
                    {
                        found = eltType;
                    }
                    if (eltType.Kind == Kind.Namespace)
                        return eltType;
                }
            }
            //
            if (found != null)
            {
                string name = found.Name;
                if (found.Namespace?.Length > 0)
                    name = found.Namespace + "." + name;
                var pos = name.LastIndexOf('.');
                if (pos > 0)
                {
                    name = name.Substring(0, pos);
                }
                var nSpace = new XSourceNamespaceSymbol(name, found.Range, found.Interval, file,null);
                return nSpace;
            }
#if TRACE
                // a source file without a namespace is really not a problem
                //Support.Debug(String.Format("Cannot find namespace at position {0} in file {0} .", position, fileName));
#endif
            return null;
        }

    }


}
