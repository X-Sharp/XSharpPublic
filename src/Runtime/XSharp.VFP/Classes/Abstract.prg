        //
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Concurrent
USING System.Collections.Generic
using System.Text



/// <include file="XSharp.VFP.Docs.xml" path="doc/Abstract/*" />
abstract class XSharp.VFP.Abstract inherit XSharp.VFP.Empty
    property Name       as string auto
    property BaseClass  as string auto
    property @@Class    as string auto
    property ClassLibrary as string auto
    property Comment    as string auto
    property Parent     as object auto
    property ParentClass as string auto


    CONSTRUCTOR()
        SUPER()
        RETURN

    PROTECTED OVERRIDE METHOD _InitProperties AS VOID
        var info := FoxClassInfo.Get(SELF:GetType())
        SELF:Name           := info:Name
        SELF:Class          := info:Name
        SELF:ParentClass    := info:ParentClass
        SELF:ClassLibrary   := info:ClassLibrary
        SELF:Comment        := ""
        SELF:BaseClass      := info:BaseClass
    RETURN

end class

/// <summary>
/// The default values of the VFP properties Name, Class, BaseClass, ParentClass and ClassLibrary for a type.
/// Like in VFP the names start with an upper case letter, the rest is lower case: Myclass for the class MyClass.
/// </summary>
/// <remarks>For internal use, also by XSharp.VFP.UI.</remarks>
/// <exclude/>
[System.ComponentModel.EditorBrowsable(System.ComponentModel.EditorBrowsableState.Never)];
public sealed class XSharp.VFP.FoxClassInfo
    private static cache := ConcurrentDictionary<System.Type, FoxClassInfo>{} as ConcurrentDictionary<System.Type, FoxClassInfo>

    public property Name          as string auto get private set
    public property BaseClass     as string auto get private set
    public property ParentClass   as string auto get private set
    public property ClassLibrary  as string auto get private set

    public static method Get(type as System.Type) as FoxClassInfo
        local info as FoxClassInfo
        if ! cache:TryGetValue(type, out info)
            info := FoxClassInfo{type}
            cache:TryAdd(type, info)
        endif
        return info

    private constructor(type as System.Type)
        // The base class is the first class in the inheritance chain that is part of the runtime
        var baseType := type
        do while ! IsBuiltIn(baseType)
            baseType := baseType:BaseType
        enddo
        SELF:Name           := ProperName(type)
        SELF:BaseClass      := ProperName(baseType)
        // A base class of VFP has no parent class and no class library
        if baseType == type
            SELF:ParentClass    := ""
            SELF:ClassLibrary   := ""
        else
            SELF:ParentClass    := ProperName(type:BaseType)
            SELF:ClassLibrary   := iif(type:Assembly:IsDynamic, "", type:Assembly:Location)
        endif
        return

    private static method IsBuiltIn(type as System.Type) as logic
        var name := type:Assembly:GetName():Name
        return name == "XSharp.VFP" .or. name == "XSharp.VFP.UI"

    private static method ProperName(type as System.Type) as string
        var name := type:Name
        return name:Substring(0, 1):ToUpperInvariant() + name:Substring(1):ToLowerInvariant()

end class

