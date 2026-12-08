//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.IO;
using System.Runtime.CompilerServices;
using XSharp.Syntax.Shared;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The standard headers (XSharpDefs.xh, dbcmd.xh, ...) come from the repo's src\Common folder. The default include
    /// folder is the INCLUDE environment variable followed by the include folder of an installed X#; without this, the
    /// results depend on the X# installed on the machine, and on a build server without X# the headers are not found.
    /// The variable is set before the first parse reads it, and child processes (XsParserBaseline) inherit it.
    /// </summary>
    internal static class RepoHeaders
    {
        [ModuleInitializer]
        internal static void Initialize()
        {
            var common = Path.Combine(CorpusFiles.RepoRoot, "src", "Common");
            if (File.Exists(Path.Combine(common, "XSharpDefs.xh")))
            {
                Environment.SetEnvironmentVariable("INCLUDE", common);
            }
        }
    }
}
