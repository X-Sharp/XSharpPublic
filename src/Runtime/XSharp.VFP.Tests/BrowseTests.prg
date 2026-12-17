//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO
USING XUnit
USING XSharp.VFP

BEGIN NAMESPACE XSharp.VFP.Tests

    // Keeps the settings instead of showing a window
    CLASS BrowseTestProvider INHERIT HeadlessUIProvider IMPLEMENTS IVfpUIProvider
        PROPERTY Settings AS BrowseSettings AUTO
        OVERRIDE METHOD Browse(oSettings AS BrowseSettings) AS OBJECT
            SELF:Settings := oSettings
            RETURN "the grid"
    END CLASS

    CLASS BrowseTests
        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
        END CONSTRUCTOR

        PRIVATE STATIC METHOD Parse(cFields AS STRING) AS BrowseSettings
            VAR oSettings := BrowseSettings{}
            oSettings:Alias := "CUST"
            oSettings:ParseFields(cFields)
            RETURN oSettings

        [Fact, Trait("Category", "Browse")];
        METHOD FieldOptions AS VOID
            VAR aFields := Parse('id:R, name:H="Full, name":20, cust.city :H=[Town: x] :R'):Fields
            Assert.Equal(3, aFields:Count)
            Assert.Equal("id", aFields[0]:Name)
            Assert.True(aFields[0]:ReadOnly)
            Assert.Null(aFields[0]:Caption)
            Assert.Equal("Full, name", aFields[1]:Caption)
            Assert.Equal(20, aFields[1]:Width)
            Assert.False(aFields[1]:ReadOnly)
            Assert.Equal("city", aFields[2]:Name)
            Assert.Equal("Town: x", aFields[2]:Caption)
            Assert.False(aFields[2]:IsCalculated)
        END METHOD

        [Fact, Trait("Category", "Browse")];
        METHOD CalculatedFields AS VOID
            VAR aFields := Parse('init = IIF(id = 1, LEFT(name,1), ":"):H="I", orders.total'):Fields
            Assert.Equal(2, aFields:Count)
            Assert.Equal("init", aFields[0]:Name)
            Assert.Equal('IIF(id = 1, LEFT(name,1), ":")', aFields[0]:Expression)
            Assert.Equal("I", aFields[0]:Caption)
            Assert.True(aFields[0]:ReadOnly)
            // a field of another table
            Assert.Equal("total", aFields[1]:Name)
            Assert.Equal("orders.total", aFields[1]:Expression)
        END METHOD

        [Fact, Trait("Category", "Browse")];
        METHOD NoTableOpenIsAnError AS VOID
            DbCloseAll()
            LOCAL lError := FALSE AS LOGIC
            TRY
                __FoxBrowse()
            CATCH AS XSharp.Error
                lError := TRUE
            END TRY
            Assert.True(lError)
        END METHOD

        [Fact, Trait("Category", "Browse")];
        METHOD SettingsOfTheCommand AS VOID
            VAR cFile := Path.Combine(Path.GetTempPath(), "br" + Guid.NewGuid():ToString("N") + ".dbf")
            VAR oPrev := VfpUIService.Provider
            VAR oTest := BrowseTestProvider{}
            TRY
                VfpUIService.Provider := oTest
                DbCreate(cFile, { {"ID","N",4,0}, {"NAME","C",10,0} }, "DBFVFP")
                Assert.True(DbUseArea(TRUE, "DBFVFP", cFile, "CUST", FALSE, FALSE))
                DbAppend()
                __FoxBrowse()
                Assert.Equal("CUST", oTest:Settings:Title)
                Assert.Empty(oTest:Settings:Fields)
                Assert.True(oTest:Settings:ForCondition == NULL)
                VAR uResult := __FoxBrowse("My title", {"calc = LEFT(NAME","1)", "ID"}, {|| TRUE}, TRUE, FALSE, TRUE, TRUE, 2.5)
                Assert.Equal("the grid", (STRING) uResult)
                Assert.Equal("My title", oTest:Settings:Title)
                Assert.Equal(2, oTest:Settings:Fields:Count)
                Assert.Equal("LEFT(NAME,1)", oTest:Settings:Fields[0]:Expression)
                Assert.True(oTest:Settings:NoEdit)
                Assert.False(oTest:Settings:NoAppend)
                Assert.True(oTest:Settings:NoDelete)
                Assert.True(oTest:Settings:NoWait)
                Assert.True(oTest:Settings:Timeout == 2.5)
                Assert.NotNull(oTest:Settings:ForCondition)
            FINALLY
                DbCloseAll()
                VfpUIService.Provider := oPrev
                System.IO.File.Delete(cFile)
            END TRY
        END METHOD
    END CLASS
END NAMESPACE
