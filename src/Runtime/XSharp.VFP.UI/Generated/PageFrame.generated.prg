
// Class PageFrame   BaseClass   Pageframe  Class  Pageframe
BEGIN NAMESPACE XSharp.VFP.UI
	PARTIAL CLASS PageFrame   IMPLEMENTS IVFPControl, IVFPOwner
#include "VFPControl.xh"
#define VFP_NAMED_MEMBERS   // __NamedMembers() is in PageFrame.prg
#include "VFPContainer.xh"
#include "VFPPropertiesDynamic.xh"
#include "VFPGroup.xh"

		// ActivePage, PageCount, Pages, Tabs, TabOrientation, TabStyle — implemented in PageFrame.prg
		// TabStretch, PageHeight, PageWidth — implemented as real properties in PageFrame.prg
		// Resize/Moved events — implemented in PageFrame.prg
		PROPERTY BorderColor  AS System.Drawing.Color AUTO
		PROPERTY BorderWidth  AS LONG AUTO
		PROPERTY FontOutline  AS LOGIC AUTO
		PROPERTY FontShadow   AS LOGIC AUTO

	END CLASS
	END NAMESPACE
