//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//


using System
using System.Collections.Generic
using System.Text
using System.Diagnostics

begin namespace XSharp.VFP

    class Custom inherit XSharp.VFP.Abstract IMPLEMENTS IDataSession
        protected _Controls as VFP.Collection
        property Top        as long auto
        property Left       as long auto
        property Height     as long auto
        property Width      as long auto
        property Controls as VFP.Collection GET _Controls
        PROPERTY DataSession as XSharp.RDD.DataSession AUTO

        PROTECTED OVERRIDE METHOD _InitProperties AS VOID
            SUPER:_InitProperties()
            SELF:Top := 0
            SELF:Left := 0
            SELF:Height := 17
            SELF:Width := 100
            SELF:_Controls    := VFP.Collection{}
            SELF:DataSession := RuntimeState.DataSession

        RETURN
        constructor() clipper
             super()
           // The Init of an object that is added to a parent waits until that is done
           if ! FoxObjectCreator.MustWait(self)
               self:Init(_Args())
           endif
            return

        /// <summary>This is called for ADD OBJECT in a DEFINE CLASS. The object is already in a property of the class.</summary>
        /// <exclude/>
        protected method __FoxAddObject(cName as string, oMember as object) as void
            FoxClassInfo.SetName(oMember, cName:ToUpper())   // upper case, like in VFP
            if oMember is XSharp.VFP.Abstract var oAbstract
                oAbstract:Parent := self
            endif
            self:_Controls:Add(oMember, cName)
            FoxObjectCreator.InitAdded(oMember, USUAL[]{0})

        /// <summary>
        /// VFP calls Destroy() when the last reference to an object is released; .NET can only call it from the
        /// finalizer, on the finalizer thread and in no given order. When the process ends, the runtime state used by
        /// the code of Destroy() (memory variables, data sessions...) and native resources (GDI+...) may already be gone,
        /// so Destroy() is not called then. An exception in Destroy() must not end the process: it is ignored.
        /// </summary>
        destructor()
            if Environment.HasShutdownStarted .or. AppDomain.CurrentDomain:IsFinalizingForUnload()
                return
            endif
            try
                self:Destroy()
            catch e as Exception
                Debug.WriteLine("Destroy() of " + self:GetType():FullName + " failed in the finalizer: " + e:Message)
            end try
            return

        // Events defined in FoxPro
        virtual method Init() as usual clipper
        return true

        virtual method Destroy() as usual
        return true

        virtual method Error(nErrpr, cMethod, nLine) as usual clipper
            return true

        #region Nested Items

        method AddObject(cName as string , cClassName as string, cOleClass := "" as string, aInitParams PARAMS USUAL[]) as logic
            local oObject as Object
            oObject := CreateInstance(cClassName, aInitParams)
            if oObject is XSharp.VFP.Abstract var oAbstract
                oAbstract:Name := cName:ToUpper()   // upper case, like in VFP
            endif
            if ! SELF:Properties:HasProperty(cName)
                self:_AddProperty(cName, oObject, PropertyVisibility.Public, "")
            endif
            self:NoIvarPut(cName, oObject)
            self:_Controls:Add(oObject, cName)
            return true


        method AddProperty(cPropertyName, uValue, nVisibility, cDescription) as logic clipper
            return super:_AddProperty(cPropertyName, uValue, nVisibility, cDescription)

        method RemoveProperty(cPropertyName as string) as logic
            return super:_RemoveProperty(cPropertyName)


        method NewObject(cObjectName, cClassName, cModule, cInApplication, aParams) as object clipper
            return null_object

        method RemoveObject(cName) as logic clipper
            return false
            #endregion



        #region NODEFAULT
        /// <summary>
        /// Set by <see cref="NODEFAULT"/>: the default (base class) behavior of the current event must not run.
        /// </summary>
        protected _NoDefault as logic

        /// <summary>
        /// VFP NODEFAULT: prevents the default (base class) behavior of the event or method that calls it,
        /// e.g. in the Render, BeforeBand or DoStatus methods of a ReportListener.
        /// The VFP command NODEFAULT is exported as a call to this method. It sets a flag that the code
        /// running the default behavior reads with <see cref="__CheckNoDefault"/>.
        /// </summary>
        method NODEFAULT() as void
            self:_NoDefault := true
            return

        /// <summary>
        /// TRUE when <see cref="NODEFAULT"/> was called since the last check. Resets the flag.
        /// </summary>
        protected method __CheckNoDefault() as logic
            local lResult := self:_NoDefault as logic
            self:_NoDefault := false
            return lResult
        #endregion

        #region Designer Related and Other

        [Obsolete("This method is not supported in X#")];
        METHOD ResetToDefault(cName) AS VOID CLIPPER
            RETURN
       [Obsolete("This method is not supported in X#")];
        virtual method ReadExpression(cPropertyName) as string clipper
            RETURN ""

        [Obsolete("This method is not supported in X#")];
        virtual method WriteExpression(cPropertyName, uValue ) as logic clipper
            RETURN FALSE

        [Obsolete("This method is not supported in X#")];
        virtual method ReadMethod() as string strict
            RETURN ""

        [Obsolete("This method is not supported in X#")];
        virtual method SaveAsClass(cClassLib, cClass, cDescription) as logic clipper
            RETURN FALSE

        [Obsolete("This method is not supported in X#")];
        virtual method WriteMethod(cMethodName, cMethodText, lCreateMethod, nVisibility, cDescription) as string  clipper
            return ""

        [Obsolete("This method is not supported in X#")];
        METHOD ShowWhatsThis() AS LOGIC
            return false
        #endregion


        END CLASS
end namespace
