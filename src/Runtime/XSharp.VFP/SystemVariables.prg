//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

/// <include file="XSharp.VFP.Docs.xml" path="doc/_ASCIICOLS/*" />
GLOBAL _ASCIICOLS := 0 AS LONG
/// <include file="XSharp.VFP.Docs.xml" path="doc/_ASCIIROWS/*" />
GLOBAL _ASCIIROWS := 0 AS LONG
/// <include file="XSharp.VFP.Docs.xml" path="doc/_MLINE/*" />
GLOBAL _MLINE     := 0 AS LONG
/// <include file="XSharp.VFP.Docs.xml" path="doc/_PAGENO/*" />
GLOBAL _PAGENO    := 1 AS LONG
/// <include file="XSharp.VFP.Docs.xml" path="doc/_PAGETOTAL/*" />
GLOBAL _PAGETOTAL := 0 AS LONG
/// <include file="XSharp.VFP.Docs.xml" path="doc/_PRETEXT/*" />
GLOBAL _PRETEXT   := "" AS STRING
/// <summary>The program that runs reports (VFP: HOME() + "ReportOutput.app"). Empty in X#: a VFP program then uses its own module.</summary>
GLOBAL _REPORTOUTPUT  := "" AS STRING
/// <summary>The program that previews reports (VFP: HOME() + "ReportPreview.app"). Empty in X#.</summary>
GLOBAL _REPORTPREVIEW := "" AS STRING
/// <summary>The program that builds reports (VFP: HOME() + "ReportBuilder.app"). Empty in X#.</summary>
GLOBAL _REPORTBUILDER := "" AS STRING
/// <include file="XSharp.VFP.Docs.xml" path="doc/_TALLY/*" />
GLOBAL _TALLY    := 0 AS LONG
/// <include file="XSharp.VFP.Docs.xml" path="doc/_TEXT/*" />
GLOBAL _TEXT     := -1 AS INT64
/// <include file="XSharp.VFP.Docs.xml" path="doc/_TRIGGERLEVEL/*" />
GLOBAL _TRIGGERLEVEL := 0 AS LONG

