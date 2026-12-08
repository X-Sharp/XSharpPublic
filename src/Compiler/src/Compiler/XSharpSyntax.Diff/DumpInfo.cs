//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Globalization;
using System.IO;
using System.Text;
using System.Text.Json;

namespace XSharp.Syntax.Diff
{
    /// <summary>The dump-info.json of an XsParserBaseline dump: the old-side assemblies as loaded (spec D5), and the file count.</summary>
    public sealed class DumpInfo
    {
        public const string FileName = "dump-info.json";

        public string VsParserDll { get; set; }
        public DateTime VsParserTime { get; set; }
        public string CodeModelDll { get; set; }
        public DateTime CodeModelTime { get; set; }
        public int Files { get; set; }

        /// <summary>True when either assembly was loaded from the GAC (the dev build must be loaded).</summary>
        public bool LoadedFromGac => IsGac(VsParserDll) || IsGac(CodeModelDll);

        private static bool IsGac(string path) => path != null && path.IndexOf("\\GAC_MSIL\\", StringComparison.OrdinalIgnoreCase) >= 0;

        public static DumpInfo Read(string path)
        {
            using (var doc = JsonDocument.Parse(File.ReadAllText(path, Encoding.UTF8)))
            {
                var root = doc.RootElement;
                return new DumpInfo
                {
                    VsParserDll = String(root, "vsParserDll"),
                    VsParserTime = Time(root, "vsParserTime"),
                    CodeModelDll = String(root, "codeModelDll"),
                    CodeModelTime = Time(root, "codeModelTime"),
                    Files = root.TryGetProperty("files", out var files) ? files.GetInt32() : 0,
                };
            }
        }

        private static string String(JsonElement root, string name) => root.TryGetProperty(name, out var v) ? v.GetString() : null;

        // BaselineDump.Stamp: File.GetLastWriteTime, "yyyy-MM-dd HH:mm:ss", invariant culture
        private static DateTime Time(JsonElement root, string name)
        {
            var text = String(root, name);
            return text == null ? default : DateTime.ParseExact(text, "yyyy-MM-dd HH:mm:ss", CultureInfo.InvariantCulture);
        }
    }
}
