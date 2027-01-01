// HeaderFiles.prg
// Copy of the VFP #include files (.h) used by the exported code
//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.

USING System
USING System.Collections.Generic
USING System.IO
USING System.Text
USING System.Text.RegularExpressions

BEGIN NAMESPACE VFPXPorterLib

/// <summary>
/// Copies VFP header files (.h) into the export, once each, and remembers where they went.
/// </summary>
/// <remarks>
/// While copying, each "#include name" of a header is rewritten as "#include "name"" (X# requires a
/// quoted file name, VFP does not) and the included header is copied too, at the same place relative
/// to the copy, so nested includes keep working. One instance is shared by a whole export
/// (created by XPorterProject, passed to XPorterSCXVCX and XPorterCtrlForm): a class can then find
/// where its header was copied.
/// </remarks>
CLASS HeaderFiles

    // Source full path -> output full path
    PRIVATE _copied AS Dictionary<STRING, STRING>

    /// <summary>Rewrite #ELIF as #ELSE + #IF in the copied headers (XPorterSettings.ExpandElif).</summary>
    PROPERTY ExpandElif AS LOGIC AUTO := TRUE
    /// <summary>#IF calling a function becomes #IF .F. in the copied headers (XPorterSettings.DisableFunctionIf).</summary>
    PROPERTY DisableFunctionIf AS LOGIC AUTO := TRUE
    /// <summary>Abbreviated VFP function names are expanded in the copied headers (XPorterSettings.ExpandAbbreviations).</summary>
    PROPERTY ExpandAbbreviations AS LOGIC AUTO := TRUE
    // Output files created since the last TakeNewFiles()
    PRIVATE _newFiles AS List<STRING>

    // "#include", "#INCLUDE" ... followed by the file name, possibly quoted, possibly followed by a && comment
    PRIVATE STATIC _includeLine := Regex{ "^(?<lead>\s*#\s*include\s+)(?<name>""[^""]*""|'[^']*'|<[^>]*>|[^\s&]+)(?<rest>.*)$", RegexOptions.IgnoreCase } AS Regex

    // VFP source files are ANSI
    PRIVATE STATIC _ansi := Encoding.GetEncoding( 1252 ) AS Encoding

    PUBLIC CONSTRUCTOR()
        SELF:_copied := Dictionary<STRING, STRING>{ StringComparer.OrdinalIgnoreCase }
        SELF:_newFiles := List<STRING>{}
        RETURN

    /// <summary>
    /// Output path of a header already copied, or NULL.
    /// </summary>
    PUBLIC METHOD Find( sourcePath AS STRING ) AS STRING
        IF SELF:_copied:TryGetValue( Path.GetFullPath( sourcePath ), OUT VAR outPath )
            RETURN outPath
        ENDIF
        RETURN NULL

    /// <summary>
    /// Copy a header (and the headers it includes) to outputPath, unless it was already copied.
    /// </summary>
    /// <param name="sourcePath">The VFP header file.</param>
    /// <param name="outputPath">Where to copy it if it was not copied yet.</param>
    /// <returns>Where the header is in the export, or NULL if the source file does not exist.</returns>
    PUBLIC METHOD Export( sourcePath AS STRING, outputPath AS STRING ) AS STRING
        VAR source := Path.GetFullPath( sourcePath )
        IF SELF:_copied:TryGetValue( source, OUT VAR already )
            RETURN already
        ENDIF
        IF !File.Exists( source )
            XPorterLogger.Instance:Warning( "HeaderFiles: include file not found: " + source )
            RETURN NULL
        ENDIF
        VAR target := Path.GetFullPath( outputPath )
        // Register first: a header including itself (directly or not) must not loop
        SELF:_copied:Add( source, target )
        VAR sourceFolder := Path.GetDirectoryName( source )
        VAR targetFolder := Path.GetDirectoryName( target )
        VAR lines := File.ReadAllLines( source, _ansi )
        // Arrays are 1-based in this project (no /az)
        FOR VAR i := 1 TO lines:Length
            VAR name := HeaderFiles.GetIncludeName( lines[i] )
            IF name != NULL
                lines[i] := HeaderFiles.ConvertIncludeLine( lines[i] )
                // Same relative place as in VFP, so the quoted name still resolves
                IF !HeaderFiles.IsVfpStandardHeader( name )
                    SELF:Export( Path.Combine( sourceFolder, name ), Path.Combine( targetFolder, name ) )
                ENDIF
            ENDIF
        NEXT
        VAR output := List<STRING>{ lines }
        IF SELF:ExpandElif
            CodeConverter.ExpandElif( output )
        ENDIF
        IF SELF:DisableFunctionIf
            CodeConverter.DisableFunctionIf( output )
        ENDIF
        IF SELF:ExpandAbbreviations
            CodeConverter.ExpandFunctionAbbreviations( output, CodeConverter.VfpFunctions )
        ENDIF
        Directory.CreateDirectory( targetFolder )
        File.WriteAllLines( target, output, UTF8Encoding{ TRUE } )
        SELF:_newFiles:Add( target )
        XPorterLogger.Instance:Information( "HeaderFiles: " + source + " -> " + target )
        RETURN target

    /// <summary>
    /// The output files created since the previous call (to add them to a project).
    /// </summary>
    PUBLIC METHOD TakeNewFiles() AS List<STRING>
        VAR files := SELF:_newFiles
        SELF:_newFiles := List<STRING>{}
        RETURN files

    /// <summary>
    /// The file name of an #include line, without quotes, or NULL if the line is not an #include.
    /// </summary>
    PUBLIC STATIC METHOD GetIncludeName( line AS STRING ) AS STRING
        IF String.IsNullOrEmpty( line )
            RETURN NULL
        ENDIF
        VAR m := _includeLine:Match( line )
        IF !m:Success
            RETURN NULL
        ENDIF
        VAR name := m:Groups["name"]:Value
        IF name:Length >= 2 .AND. e"\"'<":IndexOf( name[0] ) >= 0
            name := name:Substring( 1, name:Length - 2 )
        ENDIF
        RETURN name:Trim()

    /// <summary>
    /// TRUE for VFP's own FOXPRO.H: its constants are defined by the XSharp.VFP runtime, so it is
    /// neither copied nor included.
    /// </summary>
    PUBLIC STATIC METHOD IsVfpStandardHeader( name AS STRING ) AS LOGIC
        RETURN !String.IsNullOrEmpty( name ) .AND. String.Compare( Path.GetFileName( name:Trim() ), "foxpro.h", TRUE ) == 0

    /// <summary>The comment written instead of an #include of FOXPRO.H.</summary>
    PUBLIC CONST VfpStandardHeaderNote := "VFPXPorter: FOXPRO.H constants are defined in XSharp.VFP" AS STRING

    /// <summary>
    /// Convert an #include line for X#: the file name is quoted, and an #include of FOXPRO.H is
    /// commented out (<see cref="IsVfpStandardHeader" />). Other lines are unchanged.
    /// </summary>
    PUBLIC STATIC METHOD ConvertIncludeLine( line AS STRING ) AS STRING
        VAR name := HeaderFiles.GetIncludeName( line )
        IF name == NULL
            RETURN line
        ENDIF
        IF HeaderFiles.IsVfpStandardHeader( name )
            RETURN "// " + line:Trim() + "   // " + VfpStandardHeaderNote
        ENDIF
        RETURN HeaderFiles.QuoteInclude( line )

    /// <summary>
    /// Rewrite "#include name" as "#include "name"" (X# needs the quotes); other lines are unchanged.
    /// A trailing "&amp;&amp;" comment is kept.
    /// </summary>
    PUBLIC STATIC METHOD QuoteInclude( line AS STRING ) AS STRING
        VAR name := HeaderFiles.GetIncludeName( line )
        IF name == NULL
            RETURN line
        ENDIF
        VAR m := _includeLine:Match( line )
        RETURN m:Groups["lead"]:Value + e"\"" + name + e"\"" + m:Groups["rest"]:Value

END CLASS

END NAMESPACE
