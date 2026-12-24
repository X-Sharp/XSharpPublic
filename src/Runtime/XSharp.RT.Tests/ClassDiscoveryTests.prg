//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.IO
USING System.Reflection
USING System.Reflection.Emit
USING XSharp.Internal
USING Xunit

BEGIN NAMESPACE XSharp.RT.Tests

CLASS ClassDiscoveryTests
    [Fact, Trait("Category", "LateBinding")];
    METHOD PartialClassLibrary() AS VOID
        VAR folder := Path.Combine(Path.GetTempPath(), Guid.NewGuid():ToString("N"))
        Directory.CreateDirectory(folder)
        TRY
            // Neither the emitted assemblies nor their lookup caches should leak into other tests.
            InDomain({ probe => probe:BuildLibraries(folder) })
            InDomain({ probe => Assert.Null(probe:CheckLookup(folder)) })
        FINALLY
            Directory.Delete(folder, TRUE)
        END TRY
        RETURN

    PRIVATE STATIC METHOD InDomain(work AS Action<ClassLibraryProbe>) AS VOID
        VAR probeType := TYPEOF(ClassLibraryProbe)
        VAR setup := AppDomainSetup{} { ApplicationBase := AppDomain.CurrentDomain:BaseDirectory }
        VAR domain := AppDomain.CreateDomain(probeType:Name, NULL, setup)
        TRY
            work((ClassLibraryProbe)domain:CreateInstanceAndUnwrap(probeType:Assembly:FullName, probeType:FullName))
        FINALLY
            AppDomain.Unload(domain)
        END TRY
        RETURN
END CLASS

CLASS ClassLibraryProbe INHERIT MarshalByRefObject
    PRIVATE STATIC METHOD Library(folder AS STRING, name AS STRING) AS AssemblyBuilder
        VAR builder := AppDomain.CurrentDomain:DefineDynamicAssembly(AssemblyName{name}, AssemblyBuilderAccess.RunAndSave, folder)
        VAR ctor := TYPEOF(ClassLibraryAttribute):GetConstructor(<System.Type>{TYPEOF(STRING), TYPEOF(STRING)})
        builder:SetCustomAttribute(CustomAttributeBuilder{ctor, <OBJECT>{"Globals", ""}})
        RETURN builder

    METHOD BuildLibraries(folder AS STRING) AS VOID
        VAR dependency := Library(folder, "ProbeDependency")
        VAR baseModule := dependency:DefineDynamicModule("Dependency", "ProbeDependency.dll")
        VAR parent := baseModule:DefineType("Support.ProbeBase", TypeAttributes.Public):CreateType()
        dependency:Save("ProbeDependency.dll")

        VAR libraryBuilder := Library(folder, "ProbeLibrary")
        VAR types := libraryBuilder:DefineDynamicModule("Library", "ProbeLibrary.dll")
        types:DefineType("First.ProbeMissingBase", TypeAttributes.Public, parent):CreateType()
        types:DefineType("First.ProbeAvailable", TypeAttributes.Public):CreateType()
        types:DefineType("First.ProbeHidden", TypeAttributes.NotPublic):CreateType()
        libraryBuilder:Save("ProbeLibrary.dll")

        VAR other := Library(folder, "ProbeOther")
        VAR more := other:DefineDynamicModule("Other", "ProbeOther.dll")
        more:DefineType("Second.ProbeAvailable", TypeAttributes.Public):CreateType()
        more:DefineType("Second.ProbeLater", TypeAttributes.Public):CreateType()
        other:Save("ProbeOther.dll")
        RETURN

    // xUnit assertion exceptions cannot cross the AppDomain boundary.
    METHOD CheckLookup(folder AS STRING) AS STRING
        VAR failure := Record.Exception({ => VerifyLookup(folder) })
        RETURN failure?:ToString()

    PRIVATE STATIC METHOD VerifyPublicClasses() AS VOID
        // Reflection can load more framework assemblies. Compare the same set of assemblies.
        LOCAL classes AS ARRAY
        LOCAL count AS DWORD
        LOCAL loaded AS INT
        REPEAT
            loaded := AppDomain.CurrentDomain:GetAssemblies():Length
            classes := ClassList()
            count := ClassCount()
        UNTIL loaded == AppDomain.CurrentDomain:GetAssemblies():Length
        Assert.Equal((INT)count, (INT)classes:Length)
        Assert.True(AScan(classes, #ProbeAvailable) > 0)
        Assert.Equal(0, (INT)AScan(classes, #ProbeHidden))
        Assert.Equal(0, (INT)AScan(classes, #ProbeMissingBase))
        RETURN

    PRIVATE STATIC METHOD VerifyLookup(folder AS STRING) AS VOID
        // The first lookup can itself load assemblies. A repeat should cache the miss.
        VAR cache := GetCacheClassesOurAssemblies()
        Assert.False(IsClass("ProbeAvailable"))
        Assert.False(IsClass("ProbeAvailable"))
        Assert.True(cache:TryGetValue("ProbeAvailable", OUT VAR missing))
        Assert.Null(missing)

        // Loading from bytes keeps the sibling dependency outside the probing path.
        VAR partialLib := Assembly.Load(File.ReadAllBytes(Path.Combine(folder, "ProbeLibrary.dll")))
        Assert.Throws<ReflectionTypeLoadException>({ => partialLib:GetTypes() })
        Assert.False(cache:ContainsKey("ProbeAvailable"))
        VerifyPublicClasses()

        VAR available := partialLib:GetType("First.ProbeAvailable")
        LOCAL other := NULL AS Assembly
        System.Threading.Tasks.Parallel.Invoke(;
            { => other := Assembly.Load(File.ReadAllBytes(Path.Combine(folder, "ProbeOther.dll"))) }, ;
            { => Assert.Same(available, FindClass("ProbeAvailable")) }, ;
            { => Assert.False(IsClass("ProbeUnknown")) })
        Assert.Same(available, FindClass("probeavailable"))
        Assert.Same(available, CreateInstance("ProbeAvailable"):GetType())
        Assert.Same(other:GetType("Second.ProbeAvailable"), FindClass("Second.ProbeAvailable"))
        Assert.True(IsClass("ProbeLater"))
        Assert.True(IsClassOf("ProbeLater", "ProbeLater"))
        Assert.False(IsClass("ProbeUnknown"))
        Assert.Throws<XSharp.Error>({ => CreateInstance("ProbeUnknown") })
        Assert.False(cache:ContainsKey("ProbeUnknown"))
        Assert.Same(available, cache["ProbeAvailable"])
        Assert.False(IsClass("ProbeMissingBase"))
        Assert.False(cache:ContainsKey("ProbeMissingBase"))

        VAR dependency := Assembly.Load(File.ReadAllBytes(Path.Combine(folder, "ProbeDependency.dll")))
        AppDomain.CurrentDomain:AssemblyResolve += { sender, args => IIF(args:Name == dependency:FullName, dependency, NULL) }
        Assert.True(IsClassOf("ProbeMissingBase", "ProbeBase"))
        Assert.Same(available, cache["ProbeAvailable"])
        RETURN
END CLASS

END NAMESPACE
