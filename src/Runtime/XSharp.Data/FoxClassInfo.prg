//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using System.Collections.Concurrent
using System.Reflection

/// <summary>
/// The default values of the VFP properties Name, Class, BaseClass, ParentClass and ClassLibrary for a type.
/// Like in VFP the names start with an upper case letter, the rest is lower case: Myclass for the class MyClass.
/// </summary>
/// <remarks>For internal use by XSharp.Data, XSharp.VFP and XSharp.VFP.UI. It is in XSharp.Data because the CursorAdapter needs it.</remarks>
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

    /// <summary>
    /// Give an object that was created with CREATEOBJECT() the default name of VFP, when it does not have a name yet.
    /// This is the name of its class, such as Mybutton. Some base classes have a shorter name, such as Command.
    /// Objects that do not inherit from a VFP class are not changed.
    /// </summary>
    public static method SetDefaultName(oObject as object) as void
        SetName(oObject, null)

    /// <summary>
    /// Set the name of a VFP object. When cName is empty then the object gets its default name, unless it already has a name.
    /// Objects that do not inherit from a VFP class are not changed.
    /// </summary>
    public static method SetName(oObject as object, cName as string) as void
        if oObject == null
            return
        endif
        var type := oObject:GetType()
        var baseType := type
        do while baseType != null .and. ! IsBuiltIn(baseType)
            baseType := baseType:BaseType
        enddo
        if baseType == null
            return
        endif
        switch baseType:Name
        case "Menu"
        case "Popup"
        case "ContextMenu"
        case "Bar"
        case "Pad"
            // These are not classes in VFP. The menus are registered by their name
            return
        end switch
        // A class can hide the property Name of its parent class, so take the first one that we find
        local oProp := null as System.Reflection.PropertyInfo
        var propType := type
        do while propType != null .and. oProp == null
            oProp := propType:GetProperty("Name", BindingFlags.Instance | BindingFlags.Public | BindingFlags.DeclaredOnly)
            propType := propType:BaseType
        enddo
        if oProp == null .or. ! oProp:CanRead .or. oProp:GetSetMethod() == null .or. oProp:PropertyType != typeof(string)
            return
        endif
        if ! String.IsNullOrEmpty(cName)
            oProp:SetValue(oObject, cName, null)
            return
        endif
        // CommandGroup and OptionGroup have the name of their X# class
        var cOld := (string) oProp:GetValue(oObject, null)
        if String.IsNullOrEmpty(cOld) .or. cOld == baseType:Name
            oProp:SetValue(oObject, DefaultName(type), null)
        endif
        return

    private static method DefaultName(type as System.Type) as string
        var cName := Get(type):Name
        if IsBuiltIn(type)
            switch cName
            case "Commandbutton"
                return "Command"
            case "Optionbutton"
                return "Option"
            case "Textbox"
                return "Text"
            case "Editbox"
                return "Edit"
            case "Checkbox"
                return "Check"
            case "Combobox"
                return "Combo"
            case "Listbox"
                return "List"
            end switch
        endif
        return cName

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
        return name == "XSharp.VFP" .or. name == "XSharp.Data" .or. name == "XSharp.VFP.UI"

    private static method ProperName(type as System.Type) as string
        var name := type:Name
        // These classes have another name in X#, because of the classes Cursor and Control in Windows Forms
        if IsBuiltIn(type)
            switch name
            case "DbCursor"
                name := "Cursor"
            case "FoxControl"
                name := "Control"
            end switch
        endif
        return name:Substring(0, 1):ToUpperInvariant() + name:Substring(1):ToLowerInvariant()

end class
