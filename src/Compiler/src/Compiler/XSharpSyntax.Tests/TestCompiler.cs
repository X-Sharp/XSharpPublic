//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>Compiles a source text in this process as xsc does, with the runtime DLLs of the compiler tests.</summary>
    internal static class TestCompiler
    {
        private static readonly string s_runtime = Path.Combine(CorpusFiles.RepoRoot, "src", "CompilerTests", "RuntimeNet8");

        private static readonly Lazy<List<MetadataReference>> s_references = new(() =>
            ((string)AppContext.GetData("TRUSTED_PLATFORM_ASSEMBLIES")!).Split(Path.PathSeparator)
                .Where(path => Path.GetFileName(path) is var name && (name.StartsWith("System.") || name is "mscorlib.dll" or "netstandard.dll"))
                .Concat(new[] { "XSharp.Core.dll", "XSharp.RT.dll", "XSharp.VFP.dll" }.Select(name => Path.Combine(s_runtime, name)))
                .Select(path => (MetadataReference)MetadataReference.CreateFromFile(path)).ToList());

        /// <summary>The errors of the compile (with the new parser without a <c>/parser</c> option); <paramref name="assembly"/> is the DLL when there are none.</summary>
        internal static List<string> Compile(string source, string dialect, out byte[]? assembly, params string[] options)
        {
            assembly = null;
            // not parallel: the methods are compiled on the calling thread
            var args = new[] { "/noconfig", "/nostdlib+", "/target:library", "/out:nested.dll", "/dialect:" + dialect, "/parallel-",
                "/r:XSharp.Core.dll", "/r:XSharp.RT.dll", "/r:XSharp.VFP.dll", "nested.prg" }.Concat(options);
            var parsed = XSharpCommandLineParser.Default.Parse(args, AppContext.BaseDirectory, null);
            Assert.Empty(parsed.Errors.Where(d => d.Severity == DiagnosticSeverity.Error));
            var parseOptions = parsed.ParseOptions;
            parseOptions.SetOptions(parsed);
            var tree = SyntaxFactory.ParseSyntaxTree(source, parseOptions, "nested.prg", System.Text.Encoding.UTF8);
            var compilation = XSharpCompilation.Create("nested", new[] { tree }, s_references.Value, parsed.CompilationOptions);
            using var dll = new MemoryStream();
            using var pdb = new MemoryStream();
            var result = compilation.Emit(dll, pdb, options: parsed.EmitOptions.WithDebugInformationFormat(LanguageService.CodeAnalysis.Emit.DebugInformationFormat.PortablePdb));
            if (result.Success)
            {
                assembly = dll.ToArray();
            }
            return result.Diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error).Select(d => d.Id + " " + d.GetMessage()).ToList();
        }

        /// <summary>Calls the static method <paramref name="name"/> without parameters in <paramref name="assembly"/>.</summary>
        internal static object? Run(byte[] assembly, string name)
        {
            var context = new System.Runtime.Loader.AssemblyLoadContext("compiled test", isCollectible: true);
            context.Resolving += (c, n) => File.Exists(Path.Combine(s_runtime, n.Name + ".dll")) ? c.LoadFromAssemblyPath(Path.Combine(s_runtime, n.Name + ".dll")) : null;
            var method = context.LoadFromStream(new MemoryStream(assembly)).GetTypes()
                .SelectMany(t => t.GetMethods(System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Static))
                .Single(m => string.Equals(m.Name, name, StringComparison.OrdinalIgnoreCase));
            return method.Invoke(null, null);
        }
    }
}
