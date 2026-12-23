// ReportListener.prg
// Created by    : fabri
// Creation Date : 11/19/2026 11:48:47 AM
// Created for   :
// WorkStation   : FABXPS16


USING System
USING System.Collections.Generic
USING System.Linq
USING System.Text

BEGIN NAMESPACE XSharp.VFP.UI

/// <summary>
/// The VFP compatible ReportListener class.
/// It inherits XSharp.VFP.Custom, as a non-visual VFP class: the constructor calls Init() (after
/// _InitProperties()), the destructor Destroy(); Error() and AddProperty() come from Custom.
/// </summary>
PARTIAL CLASS ReportListener INHERIT XSharp.VFP.Custom

    // PlaceHolder for a WinForms property to ease Export
    PROPERTY Size AS System.Drawing.Size AUTO

    /// <summary>The default values of the properties, as in VFP.</summary>
    PROTECTED OVERRIDE METHOD _InitProperties AS VOID
        SUPER:_InitProperties()
        SELF:ALLOWMODALMESSAGES     := FALSE
        SELF:CALLADJUSTOBJECTSIZE   := 0
        SELF:CALLEVALUATECONTENTS   := 0
        SELF:COMMANDCLAUSES         := DBNull.Value
        SELF:CURRENTDATASESSION     := 1
        SELF:CURRENTPASS            := 0
        SELF:DYNAMICLINEHEIGHT      := TRUE
        SELF:FRXDATASESSION         := -1
        SELF:GDIPLUSGRAPHICS        := 0
        SELF:LISTENERTYPE           := -1
        SELF:OUTPUTPAGECOUNT        := 0
        SELF:OUTPUTTYPE             := -1
        SELF:PREVIEWCONTAINER       := DBNull.Value
        SELF:PRINTJOBNAME           := ""
        SELF:QUIETMODE              := FALSE
        SELF:SENDGDIPLUSIMAGE       := 0
        SELF:TWOPASSPROCESS         := FALSE
        RETURN

    #region VFP events (called by the report engine; override them)
    /// <summary>
    /// VFP event: Before the report is run (REPORT FORM / LABEL FORM).
    /// </summary>
    VIRTUAL METHOD LoadReport() AS USUAL CLIPPER
        RETURN TRUE

    /// <summary>
    /// VFP event: After the report has run.
    /// </summary>
    VIRTUAL METHOD UnloadReport() AS USUAL CLIPPER
        RETURN TRUE

    /// <summary>
    /// VFP event: Before the first band of the report is processed.
    /// </summary>
    VIRTUAL METHOD BeforeReport() AS USUAL CLIPPER
        RETURN TRUE

    /// <summary>
    /// VFP event: After the last band of the report is processed.
    /// </summary>
    VIRTUAL METHOD AfterReport() AS USUAL CLIPPER
        RETURN TRUE

    /// <summary>
    /// VFP event: Before a band is processed. Parameters: nBandObjCode, nFRXRecNo.
    /// </summary>
    VIRTUAL METHOD BeforeBand() AS USUAL CLIPPER
        RETURN TRUE

    /// <summary>
    /// VFP event: After a band is processed. Parameters: nBandObjCode, nFRXRecNo.
    /// </summary>
    VIRTUAL METHOD AfterBand() AS USUAL CLIPPER
        RETURN TRUE

    /// <summary>
    /// VFP event: Before a field control is rendered, to change its contents. Parameters: nFRXRecNo, oObjProperties.
    /// </summary>
    VIRTUAL METHOD EvaluateContents() AS USUAL CLIPPER
        RETURN TRUE

    /// <summary>
    /// VFP event: Before a shape or picture is rendered, to change its size. Parameters: nFRXRecNo, oObjProperties.
    /// </summary>
    VIRTUAL METHOD AdjustObjectSize() AS USUAL CLIPPER
        RETURN TRUE

    #endregion

END CLASS
END NAMESPACE // XSharp.VFP.UI
