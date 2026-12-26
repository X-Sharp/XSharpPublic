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
