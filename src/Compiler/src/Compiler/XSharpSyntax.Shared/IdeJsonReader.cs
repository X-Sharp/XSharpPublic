//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.IO;
using System.Text.Json;

namespace XSharp.Syntax.Ide
{
    /// <summary>
    /// Reads the JSON that <see cref="IdeJson.Write"/> writes. Compiled into XSharp.Syntax.Diff and XSharp.Syntax.Tests
    /// (linked file), so that XSharp.Syntax.Ide, which the VS integration loads, needs no System.Text.Json at run time.
    /// </summary>
    internal static class IdeJsonReader
    {
        public static IdeFile Read(TextReader r)
        {
            var options = new JsonSerializerOptions { PropertyNameCaseInsensitive = true };
            var f = JsonSerializer.Deserialize<IdeFile>(r.ReadToEnd(), options);
            return f ?? new IdeFile();
        }
    }
}
