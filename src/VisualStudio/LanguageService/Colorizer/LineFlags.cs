//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;

namespace XSharp.LanguageService
{
    // Moved here from Classifier\LineState.cs, unchanged, so that the files of the Colorizer folder compile
    // without any Microsoft.VisualStudio assembly (they are linked into the color seam tool).
    [Flags]
    internal enum LineFlags
    {
        None = 0,
        /// <summary>
        /// This line is a continuation of the previous line
        /// </summary>
        IsContinued = 1 << 0,
        /// <summary>
        /// This line is the start of an entity
        /// </summary>
        EntityStart = 1 << 1,
        /// <summary>
        /// This line is a single line comment
        /// </summary>
        SingleLineComments = 1 << 2,
        /// <summary>
        ///  This line is a multi line comment
        /// </summary>
        MultiLineComments = 1 << 3,
        /// <summary>
        ///  This line is a documentation comment
        /// </summary>
        DocComments = 1 << 4,
        /// <summary>
        /// This line is in an inactive preprocessor region
        /// </summary>
        Inactive = 1 << 5,
        /// <summary>
        /// This line is a single line entity
        /// </summary>
        SingleLineEntity = 1 << 6,
        /// <summary>
        /// This line contains a preprocessor instruction
        /// </summary>
        Preprocessor = 1 << 7,
        /// <summary>
        /// This line starts with an attribute
        /// </summary>
        StartsWithAttribute = 1 << 8,
        /// <summary>
        /// This line contains a text block
        /// </summary>
        TextBlock = 1 << 9,
    }
}
