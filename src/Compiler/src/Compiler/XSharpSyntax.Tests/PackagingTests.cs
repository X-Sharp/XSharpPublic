//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Reflection.Metadata;
using System.Reflection.PortableExecutable;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// What the VS integration loads : XSharp.Syntax.Ide must not need System.Text.Json at run
    /// time, and its public surface must not expose an XSharp.CodeAnalysis type (the code model references XSharp.VSParser,
    /// which defines the same type names).
    /// </summary>
    public class PackagingTests
    {
        /// <summary>The netstandard2.0 XSharp.Syntax.Ide.dll of the configuration this test assembly was built in.</summary>
        private static string NetStandardSyntaxIde()
        {
            var configuration = AppContext.BaseDirectory.Contains(Path.DirectorySeparatorChar + "Release" + Path.DirectorySeparatorChar, StringComparison.OrdinalIgnoreCase)
                ? "Release" : "Debug";
            return Path.Combine(Corpus.RepoRoot, "Artifacts", "bin", "XSharpSyntax.Ide", configuration, "netstandard2.0", "XSharp.Syntax.Ide.dll");
        }

        [Fact]
        public void SyntaxIde_HasNoSystemTextJsonReference()
        {
            var path = NetStandardSyntaxIde();
            Assert.True(File.Exists(path), path + " is not built");
            using var stream = File.OpenRead(path);
            using var pe = new PEReader(stream);
            var reader = pe.GetMetadataReader();
            var references = reader.AssemblyReferences.Select(h => reader.GetString(reader.GetAssemblyReference(h).Name)).ToList();
            Assert.DoesNotContain("System.Text.Json", references);
        }

        [Fact]
        public void SyntaxIde_PublicTypesExposeNoCodeAnalysisType()
        {
            var codeAnalysis = typeof(XsSyntaxTree).Assembly;
            var offenders = new List<string>();
            foreach (var type in typeof(IdeFile).Assembly.GetExportedTypes())
            {
                void Check(Type? t, string where)
                {
                    foreach (var part in Parts(t))
                    {
                        if (part.Assembly == codeAnalysis)
                        {
                            offenders.Add(type.FullName + " " + where + ": " + part.FullName);
                        }
                    }
                }
                Check(type.BaseType, "base");
                foreach (var i in type.GetInterfaces())
                {
                    Check(i, "interface");
                }
                const BindingFlags flags = BindingFlags.Public | BindingFlags.Instance | BindingFlags.Static | BindingFlags.DeclaredOnly;
                foreach (var member in type.GetMembers(flags))
                {
                    switch (member)
                    {
                        case FieldInfo f:
                            Check(f.FieldType, f.Name);
                            break;
                        case PropertyInfo p:
                            Check(p.PropertyType, p.Name);
                            break;
                        case EventInfo e:
                            Check(e.EventHandlerType, e.Name);
                            break;
                        case MethodBase m:
                            if (m is MethodInfo mi)
                            {
                                Check(mi.ReturnType, m.Name);
                            }
                            foreach (var parameter in m.GetParameters())
                            {
                                Check(parameter.ParameterType, m.Name + "(" + parameter.Name + ")");
                            }
                            break;
                    }
                }
            }
            Assert.True(offenders.Count == 0, string.Join(Environment.NewLine, offenders));
        }

        /// <summary>The type and every type it is built from (element types, generic arguments).</summary>
        private static IEnumerable<Type> Parts(Type? t)
        {
            if (t == null)
            {
                yield break;
            }
            yield return t;
            if (t.HasElementType)
            {
                foreach (var p in Parts(t.GetElementType()))
                {
                    yield return p;
                }
            }
            if (t.IsGenericType)
            {
                foreach (var a in t.GetGenericArguments())
                {
                    foreach (var p in Parts(a))
                    {
                        yield return p;
                    }
                }
            }
        }
    }
}
