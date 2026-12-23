// SystemVariables.prg
//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// VFP system variables that hold objects: _SCREEN, _VFP and _MSYSMENU.
// They are declared here, in the runtime, so that every assembly sees the same variables: the main program and
// the class libraries exported from VFP alike. The start code of the application assigns them.

/// <summary>
/// The main window of the application. Equivalent to the VFP <c>_SCREEN</c> system variable.
/// Assigned by the start code of the application.
/// </summary>
GLOBAL _Screen AS XSharp.VFP.UI.MainWindow

/// <summary>
/// The application object. Equivalent to the VFP <c>_VFP</c> system variable.
/// Assigned by the start code of the application.
/// </summary>
GLOBAL _vfp AS XSharp.VFP.UI.Application

/// <summary>
/// The menu bar of the main window. Equivalent to the VFP <c>_MSYSMENU</c> system variable.
/// </summary>
GLOBAL _MSYSMENU AS XSharp.VFP.UI.Menu
