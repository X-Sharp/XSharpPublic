//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
namespace XSharp.Syntax
{
    /// <summary>Input mode of the Roslyn-style X# parser.</summary>
    internal enum XsParseMode
    {
        /// <summary>
        /// Editor input: the preprocessor has not run, so user-defined commands are still in the source. A line with
        /// the shape of a command (a name followed by a name, keyword or literal) is kept as an opaque UdcStatement.
        /// </summary>
        Ide = 0,

        /// <summary>
        /// Compiler input (preprocessed): there are no user-defined commands left, so no UdcStatement fallback for
        /// expression statements; unexpected tokens become skipped-tokens trivia.
        /// </summary>
        Compiler = 1,
    }
}
