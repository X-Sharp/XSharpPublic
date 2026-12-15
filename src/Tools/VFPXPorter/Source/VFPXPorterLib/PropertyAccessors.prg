// PropertyAccessors.prg
// User-defined VFP properties exported as X# properties, with their _access/_assign methods
//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.

USING System
USING System.Collections.Generic
USING System.Text
USING System.Text.RegularExpressions

BEGIN NAMESPACE VFPXPorterLib

/// <summary>
/// A user-defined VFP property is exported as an X# PROPERTY with a storage field:
/// <code>
/// PROTECTED __appname AS USUAL
/// PUBLIC PROPERTY appname AS USUAL GET SELF:appname_vfpaccess() SET SELF:appname_vfpassign( value )
/// </code>
/// In VFP, any property can get an <c>&lt;name&gt;_access</c> / <c>&lt;name&gt;_assign</c> method, also in a subclass.
/// The X# FoxPro dialect only strips these suffixes (it creates a METHOD named like the property, which
/// clashes with it), so these methods are renamed <c>&lt;name&gt;_vfpaccess</c> / <c>&lt;name&gt;_vfpassign</c> and
/// called by the property. With /vo3 the property is virtual, so a subclass can override it.
/// Inside these two methods <c>This.&lt;name&gt;</c> means the storage, as in VFP; class defaults are written
/// to the storage too (VFP does not call _assign for them).
/// </summary>
STATIC CLASS PropertyAccessors

    /// <summary>Prefix of the field that stores the value of a user-defined property.</summary>
    PUBLIC CONST StoragePrefix := "__" AS STRING

    PRIVATE CONST VfpAccessSuffix := "_vfpaccess" AS STRING
    PRIVATE CONST VfpAssignSuffix := "_vfpassign" AS STRING

    /// <summary>Name of the storage field of a property.</summary>
    PUBLIC STATIC METHOD StorageName( propName AS STRING ) AS STRING
        RETURN StoragePrefix + propName

    /// <summary>
    /// TRUE if methodName is a VFP access or assign method (<c>&lt;prop&gt;_access</c> / <c>&lt;prop&gt;_assign</c>).
    /// </summary>
    PUBLIC STATIC METHOD SplitAccessorName( methodName AS STRING, propName OUT STRING, isAssign OUT LOGIC ) AS LOGIC
        propName := NULL
        isAssign := FALSE
        IF String.IsNullOrEmpty( methodName )
            RETURN FALSE
        ENDIF
        IF methodName:EndsWith( "_assign", StringComparison.OrdinalIgnoreCase )
            isAssign := TRUE
        ELSEIF !methodName:EndsWith( "_access", StringComparison.OrdinalIgnoreCase )
            RETURN FALSE
        ENDIF
        propName := methodName:Substring( 0, methodName:Length - 7 )
        RETURN propName:Length > 0

    /// <summary>
    /// Name of the exported method for a VFP access or assign method, or NULL if methodName is not one.
    /// </summary>
    PUBLIC STATIC METHOD RenamedAccessor( methodName AS STRING ) AS STRING
        IF PropertyAccessors.SplitAccessorName( methodName, OUT VAR propName, OUT VAR isAssign )
            RETURN propName + IIF( isAssign, VfpAssignSuffix, VfpAccessSuffix )
        ENDIF
        RETURN NULL

    /// <summary>
    /// The access and assign methods of a list of method names, keyed by property name.
    /// Value: 1 = access, 2 = assign, 3 = both.
    /// </summary>
    PUBLIC STATIC METHOD CollectAccessors( methodNames AS IEnumerable<STRING> ) AS Dictionary<STRING, INT>
        VAR result := Dictionary<STRING, INT>{ StringComparer.OrdinalIgnoreCase }
        IF methodNames != NULL
            FOREACH VAR methodName IN methodNames
                IF PropertyAccessors.SplitAccessorName( methodName, OUT VAR propName, OUT VAR isAssign )
                    LOCAL flags AS INT
                    result:TryGetValue( propName, OUT flags )
                    result[propName] := _OR( flags, IIF( isAssign, 2, 1 ) )
                ENDIF
            NEXT
        ENDIF
        RETURN result

    /// <summary>
    /// Declaration of a property defined by this class: storage field + property.
    /// </summary>
    PUBLIC STATIC METHOD PropertyDeclaration( modifier AS STRING, propName AS STRING, propType AS STRING, ;
        hasAccess AS LOGIC, hasAssign AS LOGIC, help AS STRING ) AS STRING
        VAR storage := "SELF:" + PropertyAccessors.StorageName( propName )
        VAR sb := StringBuilder{}
        sb:Append( "PROTECTED " + PropertyAccessors.StorageName( propName ) + " AS " + propType )
        sb:Append( Environment.NewLine )
        sb:Append( modifier + " PROPERTY " + propName + " AS " + propType )
        sb:Append( " GET " + IIF( hasAccess, "SELF:" + propName + VfpAccessSuffix + "()", storage ) )
        sb:Append( " SET " + IIF( hasAssign, "SELF:" + propName + VfpAssignSuffix + "( value )", storage + " := value" ) )
        IF !String.IsNullOrEmpty( help )
            sb:Append( " // " + help )
        ENDIF
        RETURN sb:ToString()

    /// <summary>
    /// Declaration of a property defined by an ancestor, overridden because this class has an access or
    /// assign method for it. Modifier and type must be the ancestor's.
    /// </summary>
    PUBLIC STATIC METHOD OverrideDeclaration( modifier AS STRING, propName AS STRING, propType AS STRING, ;
        hasAccess AS LOGIC, hasAssign AS LOGIC ) AS STRING
        VAR sb := StringBuilder{}
        sb:Append( modifier + " PROPERTY " + propName + " AS " + propType )
        sb:Append( " GET " + IIF( hasAccess, "SELF:" + propName + VfpAccessSuffix + "()", "SUPER:" + propName ) )
        sb:Append( " SET " + IIF( hasAssign, "SELF:" + propName + VfpAssignSuffix + "( value )", "SUPER:" + propName + " := value" ) )
        RETURN sb:ToString()

    /// <summary>
    /// In the code of an access or assign method: This.&lt;prop&gt; / thisObject.&lt;prop&gt; refer to the storage,
    /// as in VFP (otherwise the method would call itself through the property).
    /// </summary>
    PUBLIC STATIC METHOD RedirectToStorage( line AS STRING, propName AS STRING ) AS STRING
        IF String.IsNullOrEmpty( line ) .OR. line:IndexOf( propName, StringComparison.OrdinalIgnoreCase ) < 0
            RETURN line
        ENDIF
        VAR pattern := "\b(?:this|thisObject)\s*[.:]\s*" + Regex.Escape( propName ) + "\b(?!\s*\()"
        RETURN Regex.Replace( line, pattern, "SELF:" + PropertyAccessors.StorageName( propName ), RegexOptions.IgnoreCase )

    /// <summary>
    /// Default values (lines "SELF:&lt;prop&gt; := value") of user-defined properties are written to their
    /// storage: VFP does not call the _assign method for them. Their value, raw VFP text, becomes an X#
    /// literal (see VfpValueToLiteral).
    /// </summary>
    PUBLIC STATIC METHOD RedirectDefaults( code AS STRING, storedProperties AS ICollection<STRING> ) AS STRING
        RETURN PropertyAccessors.RedirectDefaults( code, storedProperties, storedProperties )

    /// <summary>
    /// As RedirectDefaults( code, storedProperties ), but only the values of userDefinedProperties are converted
    /// to X# literals: the values of native properties (with a storage field because of their _access/_assign
    /// methods) have already been converted by the PropRules.
    /// </summary>
    PUBLIC STATIC METHOD RedirectDefaults( code AS STRING, storedProperties AS ICollection<STRING>, userDefinedProperties AS ICollection<STRING> ) AS STRING
        IF String.IsNullOrEmpty( code ) .OR. storedProperties == NULL .OR. storedProperties:Count == 0
            RETURN code
        ENDIF
        RETURN Regex.Replace( code, "(?m)^([ \t]*)SELF:([A-Za-z_][A-Za-z0-9_]*)([ \t]*:=[ \t]*)([^\r\n]*)", ;
            { m => IIF( storedProperties:Contains( m:Groups[2]:Value ), ;
                m:Groups[1]:Value + "SELF:" + PropertyAccessors.StorageName( m:Groups[2]:Value ) + m:Groups[3]:Value + ;
                    IIF( userDefinedProperties != NULL .AND. userDefinedProperties:Contains( m:Groups[2]:Value ), ;
                        PropertyAccessors.VfpValueToLiteral( m:Groups[4]:Value ), m:Groups[4]:Value ), ;
                m:Value ) } )

    /// <summary>
    /// The default value of a user-defined property, as stored by VFP (text), as an X# expression.
    /// VFP keeps numbers, logicals, .NULL., dates ({...}) and expressions (entered as "=expr", stored as "(expr)");
    /// anything else is a character value: "GDI+ FFC Library" is the string "GDI+ FFC Library".
    /// An empty value (exported as Nil) is an empty string.
    /// </summary>
    /// <summary>
    /// TRUE for a value already written as one VFP string literal: "...", '...' or [...], without the
    /// closing delimiter inside (e.g. ThermCaption = [m.cMessage + ...], used with EVALUATE()).
    /// </summary>
    PRIVATE STATIC METHOD IsDelimitedString( value AS STRING ) AS LOGIC
        IF value:Length < 2
            RETURN FALSE
        ENDIF
        LOCAL closing AS CHAR
        SWITCH value[0]
        CASE c'"'
            closing := c'"'
        CASE c'\''
            closing := c'\''
        CASE c'['
            closing := c']'
        OTHERWISE
            RETURN FALSE
        END SWITCH
        RETURN value[value:Length - 1] == closing .AND. value:IndexOf( closing, 1 ) == value:Length - 1

    PUBLIC STATIC METHOD VfpValueToLiteral( vfpValue AS STRING ) AS STRING
        VAR value := IIF( vfpValue == NULL, "", vfpValue:Trim() )
        IF value:Length == 0 .OR. String.Compare( value, "Nil", TRUE ) == 0
            RETURN e"\"\""
        ENDIF
        IF Regex.IsMatch( value, "^(?i:\.T\.|\.F\.|\.NULL\.|NULL)$" ) ;
            .OR. Regex.IsMatch( value, "^[+-]?(\d+\.?\d*|\.\d+)([eE][+-]?\d+)?$" ) ;
            .OR. Regex.IsMatch( value, "^0[xX][0-9A-Fa-f]+$" ) ;
            .OR. ( value:StartsWith( "(" ) .AND. value:EndsWith( ")" ) ) ;
            .OR. ( value:StartsWith( "{" ) .AND. value:EndsWith( "}" ) ) ;
            .OR. PropertyAccessors.IsDelimitedString( value )
            RETURN value
        ENDIF
        // Character value
        IF value:IndexOfAny( <CHAR>{ c'\r', c'\n', c'\t', c'\\' } ) < 0
            IF value:IndexOf( c'"' ) < 0
                RETURN e"\"" + value + e"\""
            ENDIF
            IF value:IndexOf( c'\'' ) < 0
                RETURN "'" + value + "'"
            ENDIF
        ENDIF
        VAR escaped := value:Replace( "\", "\\" ):Replace( e"\"", e"\\\"" ):Replace( e"\r", "\r" ):Replace( e"\n", "\n" ):Replace( e"\t", "\t" )
        RETURN e"e\"" + escaped + e"\""

END CLASS

END NAMESPACE // VFPXPorterLib
