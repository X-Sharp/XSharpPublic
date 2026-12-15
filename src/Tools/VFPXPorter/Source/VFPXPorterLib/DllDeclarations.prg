// DllDeclarations.prg
// VFP "DECLARE ... IN <dll>" statements turned into X# DLL functions
//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Text
USING System.Text.RegularExpressions
USING System.Runtime.InteropServices

BEGIN NAMESPACE VFPXPorterLib

/// <summary>
/// One parameter of a VFP DLL declaration ("INTEGER @ nHandle").
/// </summary>
CLASS DllParameter
    /// <summary>VFP type: SHORT, INTEGER, LONG, SINGLE, DOUBLE, STRING or OBJECT.</summary>
    PROPERTY VfpType AS STRING AUTO
    /// <summary>Passed by reference ("@").</summary>
    PROPERTY ByRef AS LOGIC AUTO

    CONSTRUCTOR( vfpType AS STRING, byRef AS LOGIC )
        SELF:VfpType := vfpType
        SELF:ByRef := byRef
END CLASS

/// <summary>
/// One function declared with VFP's "DECLARE [type] Name IN Library [AS Alias] [type [@] [name], ...]".
/// </summary>
CLASS DllFunction
    /// <summary>VFP return type, or "" when the function returns nothing.</summary>
    PROPERTY ReturnType AS STRING AUTO
    /// <summary>Function name as written in the DECLARE (the DLL entry point, possibly without its A suffix).</summary>
    PROPERTY Name AS STRING AUTO
    /// <summary>Library as written (gdiplus.dll, kernel32, WIN32API...).</summary>
    PROPERTY Library AS STRING AUTO
    /// <summary>The AS alias, or NULL.</summary>
    PROPERTY Alias AS STRING AUTO
    PROPERTY Parameters AS List<DllParameter> AUTO
    /// <summary>The original statement, written as a comment above the wrapper.</summary>
    PROPERTY Statement AS STRING AUTO
    /// <summary>DLL that exports the function (set by <see cref="DllDeclarations.Resolve" />).</summary>
    PROPERTY ResolvedLibrary AS STRING AUTO
    /// <summary>Exact entry point (set by <see cref="DllDeclarations.Resolve" />).</summary>
    PROPERTY EntryPoint AS STRING AUTO

    /// <summary>Name used by the VFP code: the alias when there is one.</summary>
    PROPERTY WrapperName AS STRING GET IIF( String.IsNullOrEmpty( SELF:Alias ), SELF:Name, SELF:Alias )

    CONSTRUCTOR()
        SELF:Parameters := List<DllParameter>{}
        SELF:ReturnType := ""
END CLASS

/// <summary>
/// VFP declares DLL functions with a DECLARE statement executed inside the code. X# only accepts DECLARE at file level,
/// cannot pass an untyped variable by reference to a typed parameter (f(@n)), and marshals strings as text while VFP
/// passes their bytes. So the exporter comments the statements out (marked with <see cref="Marker" />) and, for each
/// project, writes one file with, per function, a DECLARE under a private name (__dll_Name) and a CLIPPER wrapper
/// function with the VFP name that converts the arguments and copies by-reference values back.
/// </summary>
STATIC CLASS DllDeclarations

    /// <summary>Prefix of the commented-out DECLARE lines in the exported code.</summary>
    PUBLIC CONST Marker := "//DLL " AS STRING

    /// <summary>Prefix of the X# DLL declarations (the wrapper keeps the VFP name).</summary>
    PUBLIC CONST ExternPrefix := "__dll_" AS STRING

    /// <summary>Libraries searched by VFP for "IN WIN32API".</summary>
    PUBLIC STATIC Win32ApiLibraries := <STRING>{ "kernel32.dll", "gdi32.dll", "user32.dll", "mpr.dll", "advapi32.dll" } AS STRING[]

    PRIVATE STATIC _paramRegex := Regex{ "^\s*([A-Za-z]+)\s*(@)?\s*([A-Za-z_][A-Za-z0-9_]*)?\s*$" } AS Regex

    /// <summary>
    /// VFP type of a DECLARE (VFP accepts abbreviations of at least 4 characters), or NULL if unknown.
    /// </summary>
    PUBLIC STATIC METHOD NormalizeType( typeName AS STRING ) AS STRING
        IF String.IsNullOrEmpty( typeName ) .OR. typeName:Length < 4
            RETURN NULL
        ENDIF
        FOREACH VAR known IN <STRING>{ "SHORT", "INTEGER", "SINGLE", "DOUBLE", "LONG", "STRING", "OBJECT" }
            IF known:StartsWith( typeName:ToUpperInvariant() )
                RETURN known
            ENDIF
        NEXT
        RETURN NULL

    /// <summary>
    /// Parses one DECLARE statement (continuation lines already joined, no comment). Returns NULL when the statement
    /// is not the DLL form (DECLARE is also a synonym of DIMENSION).
    /// </summary>
    PUBLIC STATIC METHOD Parse( statement AS STRING ) AS DllFunction
        VAR m := Regex.Match( statement, "^\s*DECLARE\s+(.+?)\s+IN\s+(""[^""]+""|'[^']+'|\S+)(.*)$", RegexOptions.IgnoreCase )
        IF !m:Success
            RETURN NULL
        ENDIF
        VAR fn := DllFunction{}
        fn:Statement := statement:Trim()
        // [type] Name
        VAR head := m:Groups[1]:Value:Trim():Split( <CHAR>{ ' ', '\t' }, StringSplitOptions.RemoveEmptyEntries ):ToList()
        IF head:Count == 1
            fn:Name := head[0]
        ELSEIF head:Count == 2
            fn:ReturnType := NormalizeType( head[0] )
            IF fn:ReturnType == NULL
                RETURN NULL
            ENDIF
            fn:Name := head[1]
        ELSE
            RETURN NULL
        ENDIF
        fn:Library := m:Groups[2]:Value:Trim( <CHAR>{ '"', '\'' } )
        // [AS Alias] [params]
        VAR rest := m:Groups[3]:Value:Trim()
        VAR alias := Regex.Match( rest, "^AS\s+([A-Za-z_][A-Za-z0-9_]*)\s*(.*)$", RegexOptions.IgnoreCase )
        IF alias:Success
            fn:Alias := alias:Groups[1]:Value
            rest := alias:Groups[2]:Value:Trim()
        ENDIF
        IF rest:Length > 0
            FOREACH VAR part IN rest:Split( ',' )
                VAR pm := _paramRegex:Match( part )
                IF !pm:Success
                    RETURN NULL
                ENDIF
                VAR vfpType := NormalizeType( pm:Groups[1]:Value )
                IF vfpType == NULL
                    RETURN NULL
                ENDIF
                fn:Parameters:Add( DllParameter{ vfpType, pm:Groups[2]:Success } )
            NEXT
        ENDIF
        RETURN fn

    /// <summary>
    /// Reads the DECLARE statements marked with <see cref="Marker" /> in the given files.
    /// </summary>
    PUBLIC STATIC METHOD ReadStatements( files AS IEnumerable<STRING> ) AS List<STRING>
        VAR result := List<STRING>{}
        FOREACH VAR fileName IN files
            IF !File.Exists( fileName )
                LOOP
            ENDIF
            VAR lines := File.ReadAllLines( fileName ):ToList()   // a List: 0-based
            LOCAL i := 0 AS INT
            DO WHILE i < lines:Count
                VAR trimmed := lines[i]:TrimStart()
                IF trimmed:StartsWith( Marker ) .AND. Regex.IsMatch( trimmed:Substring( Marker:Length ), "^\s*DECLARE\b", RegexOptions.IgnoreCase )
                    VAR sb := StringBuilder{}
                    DO WHILE TRUE
                        VAR code := lines[i]:TrimStart()
                        IF code:StartsWith( Marker )
                            code := code:Substring( Marker:Length )
                        ENDIF
                        VAR continued := CodeConverter.IsContinuedLine( code )
                        code := StripComment( code ):TrimEnd()
                        IF continued .AND. code:EndsWith( ";" )
                            code := code:Substring( 0, code:Length - 1 )
                        ENDIF
                        sb:Append( code:Trim() ):Append( ' ' )
                        IF !continued .OR. i + 1 >= lines:Count
                            EXIT
                        ENDIF
                        i++
                    ENDDO
                    result:Add( Regex.Replace( sb:ToString(), "\s+", " " ):Trim() )
                ENDIF
                i++
            ENDDO
        NEXT
        RETURN result

    /// <summary>Removes an && comment that is not inside a string.</summary>
    PRIVATE STATIC METHOD StripComment( line AS STRING ) AS STRING
        LOCAL quote := '\0' AS CHAR
        FOR VAR k := 0 TO line:Length - 2
            VAR c := line[k]
            IF quote != '\0'
                IF c == quote
                    quote := '\0'
                ENDIF
            ELSEIF c == '"' .OR. c == '\'' .OR. c == '['
                quote := IIF( c == '[', ']', c )
            ELSEIF c == '&' .AND. line[k+1] == '&'
                RETURN line:Substring( 0, k )
            ENDIF
        NEXT
        RETURN line

    /// <summary>
    /// Parses and merges the statements: one function per wrapper name. When a function is declared several times,
    /// a parameter is by reference if any declaration passes it with "@"; other differences keep the first
    /// declaration and log a warning.
    /// </summary>
    PUBLIC STATIC METHOD Merge( statements AS IEnumerable<STRING> ) AS List<DllFunction>
        VAR result := List<DllFunction>{}
        VAR byName := Dictionary<STRING, DllFunction>{ StringComparer.OrdinalIgnoreCase }
        FOREACH VAR statement IN statements
            VAR fn := Parse( statement )
            IF fn == NULL
                IF !Regex.IsMatch( statement, "^\s*DECLARE\s+[A-Za-z_][A-Za-z0-9_]*\s*[\[(]", RegexOptions.IgnoreCase )
                    XPorterLogger.Instance:Warning( "DllDeclarations: cannot read the DECLARE statement: " + statement )
                ENDIF
                LOOP
            ENDIF
            IF !byName:ContainsKey( fn:WrapperName )
                byName:Add( fn:WrapperName, fn )
                result:Add( fn )
                LOOP
            ENDIF
            VAR first := byName[fn:WrapperName]
            IF first:Parameters:Count != fn:Parameters:Count .OR. String.Compare( first:ReturnType, fn:ReturnType, TRUE ) != 0 ;
                    .OR. String.Compare( first:Name, fn:Name, TRUE ) != 0
                XPorterLogger.Instance:Warning( "DllDeclarations: " + fn:WrapperName + " is declared differently; kept: " + first:Statement + " ; ignored: " + fn:Statement )
                LOOP
            ENDIF
            FOR VAR p := 0 TO fn:Parameters:Count - 1
                VAR a := first:Parameters[p]
                VAR b := fn:Parameters[p]
                IF a:VfpType != b:VfpType
                    XPorterLogger.Instance:Warning( "DllDeclarations: " + fn:WrapperName + " parameter " + (p+1):ToString() + " is declared " + a:VfpType + " and " + b:VfpType + "; kept " + a:VfpType )
                ENDIF
                a:ByRef := a:ByRef .OR. b:ByRef
            NEXT
        NEXT
        RETURN result

    // Loads a DLL without running its initialization code: enough for GetProcAddress
    [DllImport("kernel32.dll", CharSet := CharSet.Unicode, SetLastError := TRUE)];
    PRIVATE STATIC EXTERN METHOD LoadLibraryEx( lpFileName AS STRING, hFile AS IntPtr, dwFlags AS DWORD ) AS IntPtr

    [DllImport("kernel32.dll", CharSet := CharSet.Ansi, ExactSpelling := TRUE, SetLastError := TRUE)];
    PRIVATE STATIC EXTERN METHOD GetProcAddress( hModule AS IntPtr, procName AS STRING ) AS IntPtr

    [DllImport("kernel32.dll", SetLastError := TRUE)];
    PRIVATE STATIC EXTERN METHOD FreeLibrary( hModule AS IntPtr ) AS LOGIC

    PRIVATE CONST DONT_RESOLVE_DLL_REFERENCES := 0x00000001 AS DWORD

    /// <summary>
    /// Finds the DLL and the exact entry point, as VFP does when the DECLARE runs: WIN32API means kernel32, gdi32,
    /// user32, mpr and advapi32; the name is tried as written, then with the "A" (ANSI) suffix.
    /// When it cannot be found on this machine, the name and library are kept as written, with a warning.
    /// </summary>
    PUBLIC STATIC METHOD Resolve( fn AS DllFunction ) AS VOID
        LOCAL candidates AS STRING[]
        IF String.Compare( fn:Library, "WIN32API", TRUE ) == 0
            candidates := Win32ApiLibraries
        ELSE
            VAR lib := fn:Library
            IF String.IsNullOrEmpty( Path.GetExtension( lib ) )
                lib += ".dll"
            ENDIF
            candidates := <STRING>{ lib }
        ENDIF
        FOREACH VAR lib IN candidates
            VAR h := LoadLibraryEx( lib, IntPtr.Zero, DONT_RESOLVE_DLL_REFERENCES )
            IF h == IntPtr.Zero
                LOOP
            ENDIF
            TRY
                FOREACH VAR entry IN <STRING>{ fn:Name, fn:Name + "A" }
                    IF GetProcAddress( h, entry ) != IntPtr.Zero
                        fn:ResolvedLibrary := Path.GetFileName( lib )
                        fn:EntryPoint := entry
                        RETURN
                    ENDIF
                NEXT
            FINALLY
                FreeLibrary( h )
            END TRY
        NEXT
        fn:ResolvedLibrary := Path.GetFileName( candidates:First() )
        fn:EntryPoint := fn:Name
        XPorterLogger.Instance:Warning( "DllDeclarations: " + fn:Name + " not found in " + fn:Library + " on this machine; declared as " + fn:ResolvedLibrary + "." + fn:EntryPoint )

    // X# type of the DECLARE for a VFP type
    PRIVATE STATIC METHOD ExternType( vfpType AS STRING, isReturn AS LOGIC ) AS STRING
        SWITCH vfpType
        CASE "SHORT"
            RETURN "SHORT"
        CASE "SINGLE"
            RETURN "REAL4"
        CASE "DOUBLE"
            RETURN "REAL8"
        CASE "STRING"
            RETURN IIF( isReturn, "IntPtr", "BYTE[]" )
        CASE "OBJECT"
            RETURN "OBJECT"
        OTHERWISE   // INTEGER, LONG
            RETURN "LONG"
        END SWITCH

    // Conversion of a USUAL argument to the X# type of the DECLARE
    PRIVATE STATIC METHOD Converter( vfpType AS STRING ) AS STRING
        SWITCH vfpType
        CASE "SHORT"
            RETURN "__VFPDll.ToShort"
        CASE "SINGLE"
            RETURN "__VFPDll.ToSingle"
        CASE "DOUBLE"
            RETURN "__VFPDll.ToDouble"
        CASE "STRING"
            RETURN "__VFPDll.ToBytes"
        CASE "OBJECT"
            RETURN "__VFPDll.ToObject"
        OTHERWISE
            RETURN "__VFPDll.ToInt"
        END SWITCH

    /// <summary>
    /// X# code for the given functions: per function, "DECLARE ... AS __dll_Name" and a CLIPPER wrapper named as
    /// in VFP. Call <see cref="Resolve" /> first (otherwise the name and library are used as written).
    /// </summary>
    PUBLIC STATIC METHOD GenerateCode( functions AS IEnumerable<DllFunction>, projectName AS STRING ) AS STRING
        VAR sb := StringBuilder{}
        sb:AppendLine( "// " + projectName + ".DllDeclarations.prg" )
        sb:AppendLine( "// Generated by VFPXPorter: the DLL functions declared in the VFP code with DECLARE ... IN" )
        sb:AppendLine( "// Each function is declared under a private name (" + ExternPrefix + "Name) and called by a wrapper" )
        sb:AppendLine( "// with the VFP name, which converts the arguments (strings are passed as bytes, as VFP does)" )
        sb:AppendLine( "// and copies the values passed by reference (@) back." )
        sb:AppendLine()
        sb:AppendLine( "USING XSharp.VFP.UI" )
        FOREACH VAR fn IN functions
            VAR lib := IIF( String.IsNullOrEmpty( fn:ResolvedLibrary ), fn:Library, fn:ResolvedLibrary )
            VAR entry := IIF( String.IsNullOrEmpty( fn:EntryPoint ), fn:Name, fn:EntryPoint )
            VAR externName := ExternPrefix + fn:WrapperName
            sb:AppendLine()
            sb:AppendLine( "// VFP: " + fn:Statement )
            // DECLARE [type] EntryPoint IN library AS __dll_Name type [@] pN, ...
            sb:Append( "DECLARE " )
            IF !String.IsNullOrEmpty( fn:ReturnType )
                sb:Append( ExternType( fn:ReturnType, TRUE ) ):Append( " " )
            ENDIF
            sb:Append( entry ):Append( " IN " ):Append( lib ):Append( " AS " ):Append( externName )
            FOR VAR p := 0 TO fn:Parameters:Count - 1
                VAR par := fn:Parameters[p]
                sb:Append( IIF( p == 0, " ", ", " ) )
                sb:Append( ExternType( par:VfpType, FALSE ) )
                IF par:ByRef .AND. par:VfpType != "STRING"   // a byte array is always read and written by the DLL
                    sb:Append( " @" )
                ENDIF
                sb:Append( " p" + (p+1):ToString() )
            NEXT
            sb:AppendLine()
            sb:AppendLine()
            // Wrapper
            VAR names := List<STRING>{}
            FOR VAR p := 1 TO fn:Parameters:Count
                names:Add( "p" + p:ToString() )
            NEXT
            sb:AppendLine( "INTERNAL FUNCTION " + fn:WrapperName + "( " + String.Join( ", ", names ) + " ) AS USUAL CLIPPER" )
            FOR VAR p := 0 TO fn:Parameters:Count - 1
                VAR par := fn:Parameters[p]
                sb:AppendLine( "    LOCAL a" + (p+1):ToString() + " := " + Converter( par:VfpType ) + "( p" + (p+1):ToString() + " ) AS " + ExternType( par:VfpType, FALSE ) )
            NEXT
            VAR args := List<STRING>{}
            FOR VAR p := 0 TO fn:Parameters:Count - 1
                VAR par := fn:Parameters[p]
                args:Add( IIF( par:ByRef .AND. par:VfpType != "STRING", "REF a", "a" ) + (p+1):ToString() )
            NEXT
            VAR call := externName + "( " + String.Join( ", ", args ) + " )"
            IF String.IsNullOrEmpty( fn:ReturnType )
                sb:AppendLine( "    " + call )
                sb:AppendLine( "    LOCAL result := NIL AS USUAL" )
            ELSEIF fn:ReturnType == "STRING"
                sb:AppendLine( "    LOCAL result := __VFPDll.PtrToString( " + call + " ) AS USUAL" )
            ELSE
                sb:AppendLine( "    LOCAL result := " + call + " AS USUAL" )
            ENDIF
            FOR VAR p := 0 TO fn:Parameters:Count - 1
                VAR par := fn:Parameters[p]
                IF par:ByRef
                    IF par:VfpType == "STRING"
                        sb:AppendLine( "    p" + (p+1):ToString() + " := __VFPDll.FromBytes( a" + (p+1):ToString() + ", p" + (p+1):ToString() + " )" )
                    ELSE
                        sb:AppendLine( "    p" + (p+1):ToString() + " := a" + (p+1):ToString() )
                    ENDIF
                ENDIF
            NEXT
            sb:AppendLine( "    RETURN result" )
        NEXT
        RETURN sb:ToString()

    /// <summary>
    /// Writes "&lt;projectName&gt;.DllDeclarations.prg" in the project folder when the given compiled files contain
    /// DECLARE statements. Returns the full path of the file, or NULL when there is none.
    /// </summary>
    PUBLIC STATIC METHOD WriteForProject( projectName AS STRING, projectFolder AS STRING, compiledFiles AS IEnumerable<STRING> ) AS STRING
        VAR functions := Merge( ReadStatements( compiledFiles ) )
        VAR fileName := Path.Combine( projectFolder, projectName + ".DllDeclarations.prg" )
        IF functions:Count == 0
            IF File.Exists( fileName )
                File.Delete( fileName )
            ENDIF
            RETURN NULL
        ENDIF
        FOREACH VAR fn IN functions
            Resolve( fn )
        NEXT
        File.WriteAllText( fileName, GenerateCode( functions, projectName ), UTF8Encoding{ TRUE } )
        XPorterLogger.Instance:Information( "DllDeclarations: " + functions:Count:ToString() + " DLL function(s) declared in " + fileName )
        RETURN fileName

END CLASS

END NAMESPACE
