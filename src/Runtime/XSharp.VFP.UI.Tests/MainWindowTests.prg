//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XUnit
USING XSharp.VFP.UI

BEGIN NAMESPACE XSharp.VFP.UI.Tests
    CLASS MainWindowTests

        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
        END CONSTRUCTOR

        // _Screen.Forms: FOR EACH oForm IN _Screen.Forms, _Screen.Forms[i] (1-based), _Screen.Forms.Count
        [Fact, Trait("Category", "MainWindow")];
        METHOD FormsIsAOneBasedCollection AS VOID
            VAR oMain := MainWindow{}
            VAR oForm1 := XSharp.VFP.UI.Form{}
            VAR oForm2 := XSharp.VFP.UI.Form{}
            TRY
                Assert.Equal( 0, oMain:Forms:Count )
                oMain:RegisterForm( oForm1 )
                oMain:RegisterForm( oForm2 )
                Assert.Equal( 2, oMain:Forms:Count )
                Assert.Equal( 2, (INT) oMain:FormCount )
                Assert.Same( oForm1, oMain:Forms[1] )
                Assert.Same( oForm2, oMain:Forms[2] )
                VAR seen := List<XSharp.VFP.UI.Form>{}
                FOREACH oForm AS XSharp.VFP.UI.Form IN oMain:Forms
                    seen:Add( oForm )
                NEXT
                Assert.Equal( 2, seen:Count )
                Assert.Same( oForm1, seen[0] )
            FINALLY
                oForm1:Dispose()
                oForm2:Dispose()
                oMain:Dispose()
            END TRY
        END METHOD

        // _Screen.ActiveForm: NULL when no form is active (no form is shown in a test)
        [Fact, Trait("Category", "MainWindow")];
        METHOD ActiveFormIsNullWithoutActiveForm AS VOID
            VAR oMain := MainWindow{}
            TRY
                Assert.Null( oMain:ActiveForm )
            FINALLY
                oMain:Dispose()
            END TRY
        END METHOD

    END CLASS
END NAMESPACE
