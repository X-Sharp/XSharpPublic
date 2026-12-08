//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
namespace XSharp.Settings
{
    /// <summary>
    /// The one setting of the code model's XSettings that the linked colorizer core reads (TreeTokenSource.WholeFileOptions):
    /// this project does not reference the code model, so it has its own copy. The color seam compares the paths on the
    /// product default, the native lexer.
    /// </summary>
    internal static class XSettings
    {
        internal static bool UseNativeLexer { get; set; } = true;
    }
}
