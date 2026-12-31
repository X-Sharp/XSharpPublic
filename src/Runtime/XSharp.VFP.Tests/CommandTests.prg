//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Text
USING System.IO
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests

    CLASS CommandTests
        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
        END CONSTRUCTOR

        [Fact];
        METHOD TestDirFullSuite() AS VOID
            LOCAL cOldDir AS STRING
            LOCAL cTempPath AS STRING
            LOCAL cOutFile AS STRING
            LOCAL cContent AS STRING
            cOldDir := Directory.GetCurrentDirectory()

            local oDir as DirectoryInfo
            oDir := Directory.CreateDirectory(Path.Combine(Path.GetTempPath(), "DirTest_" + Guid.NewGuid():ToString("N")))
            cTempPath := oDir:FullName

            Assert.True(Directory.Exists(cTempPath))

            TRY
                SET DEFAULT TO (cTempPath)

                CREATE TABLE NormalTest (Id INT, Name CHAR(20))
                INSERT INTO NormalTest VALUES (1, "John")
                INSERT INTO NormalTest VALUES (2, "Peter")

                CREATE TABLE this_is_a_table_with_a_long_name (Id INT)

                File.WriteAllText(Path.Combine(cTempPath, "Readme.txt"), "Test content")
                File.WriteAllText(Path.Combine(cTempPath, "NoExtensionFile"), "No extension")

                XSharp.CoreDb.CloseAll()

                cOutFile := Path.GetTempFileName()

                DIR *.dbf TO FILE (cOutFile)
                cContent := File.ReadAllText(cOutFile)
                Assert.True(cContent:Contains("NORMALTEST.DBF"))
                Assert.True(cContent:Contains("2"))
                Assert.True(cContent:Contains("Database Table/DBF files"))

                DIR *. TO FILE (cOutFile)
                cContent := File.ReadAllText(cOutFile)
                Assert.True(cContent:Contains("NOEXTENSIONFILE"))

                DIR LIKE *.* TO FILE (cOutFile)
                cContent := File.ReadAllText(cOutFile)
                Assert.True(cContent:Contains("README.TXT"))
                Assert.True(cContent:Contains("files found."))

                DIR TO FILE (cOutFile)
                cContent := File.ReadAllText(cOutFile)
                Assert.True(cContent:Contains("NORMALTEST.DBF"))

                VAR lcSubFolder := "SubTest"
                VAR subDir := System.IO.Directory.CreateDirectory(Path.Combine(cTempPath, lcSubFolder))

                Assert.True(subDir:Exists)
                DIR (lcSubFolder + "\*.dbf") TO FILE (cOutFile)
                cContent := File.ReadAllText(cOutFile)
                Assert.True(cContent:Contains("No matching files found."))

            FINALLY
                XSharp.CoreDb.CloseAll()
                SET DEFAULT TO (cOldDir)
                System.IO.Directory.SetCurrentDirectory(cOldDir)

                IF File.Exists(cOutFile)
                    File.Delete(cOutFile)
                ENDIF

                IF Directory.Exists(cTempPath)
                    System.IO.Directory.Delete(cTempPath, TRUE)
                ENDIF
            END TRY
        RETURN

        [Fact];
        METHOD TestCreateTableWithPath() AS VOID
            VAR cOldDir := Directory.GetCurrentDirectory()
            VAR cTempPath := Path.Combine(Path.GetTempPath(), "CreateTableTest_" + Guid.NewGuid():ToString("N"))
            VAR cSubDir := Path.Combine(cTempPath, "SubDir")
            System.IO.Directory.CreateDirectory(cSubDir)

            TRY
                SET DEFAULT TO (cTempPath)
                VAR cFile1 := Path.Combine(cSubDir, "TestTable1.dbf")
                CREATE TABLE (cFile1) (Id INT, Name C(20))
                Assert.True(File.Exists(cFile1))
                Assert.True(Used("TestTable1"))

                VAR cFile2 := Path.Combine(cSubDir, "TestTable2.dbf")
                CREATE TABLE (cFile2) (Id INT, Value c(10))
                Assert.True(File.Exists(cFile2))
                Assert.True(Used("TestTable2"))
                XSharp.CoreDb.CloseAll()
            FINALLY
                XSharp.CoreDb.CloseAll()
                SET DEFAULT TO (cOldDir)
                System.IO.Directory.SetCurrentDirectory(cOldDir)
                TRY
                    System.IO.Directory.Delete(cTempPath, TRUE)
                CATCH
                    NOP
                END TRY
            END TRY
        END METHOD

        [Fact];
        METHOD TestIsExclusiveAndIsReadOnly() AS VOID
            VAR cOldDir := System.IO.Directory.GetCurrentDirectory()
            VAR oDir := System.IO.Directory.CreateDirectory(Path.Combine(Path.GetTempPath(), ;
                "IsExclusiveTest_" + Guid.NewGuid():ToString("N")))
            VAR cTempPath := oDir:FullName
            VAR cFile := Path.Combine(cTempPath, "TestExcl.dbf")

            TRY
                SET DEFAULT TO (cTempPath)
                CREATE TABLE TestExcl (Id INT)
                XSharp.CoreDb.CloseAll()

                // Shared -> ISEXCLUSIVE = FALSE
                DbUseArea(TRUE, "DBFVFP", cFile, "TestExcl", TRUE, FALSE)
                Assert.False(IsExclusive())
                Assert.False(IsExclusive("TestExcl"))
                Assert.False(IsExclusive(Select()))
                XSharp.CoreDb.CloseAll()

                // Exclusive -> ISEXCLUSIVE = TRUE
                DbUseArea(TRUE, "DBFVFP", cFile, "TestExcl", FALSE, FALSE)
                Assert.True(IsExclusive())
                Assert.True(IsExclusive("TestExcl"))
                Assert.True(IsExclusive(Select()))
                XSharp.CoreDb.CloseAll()

                // ReadOnly (NOUPDATE) -> ISREADONLY = TRUE
                DbUseArea(TRUE, "DBFVFP", cFile, "TestExcl", FALSE, TRUE)
                Assert.True(IsReadOnly())
                Assert.True(IsReadOnly("TestExcl"))
                Assert.True(IsReadOnly(Select()))
                XSharp.CoreDb.CloseAll()

                // Normal -> ISREADONLY = FALSE
                DbUseArea(TRUE, "DBFVFP", cFile, "TestExcl", FALSE, FALSE)
                Assert.False(IsReadOnly())
                Assert.False(IsReadOnly("TestExcl"))
                Assert.False(IsReadOnly(Select()))
                XSharp.CoreDb.CloseAll()
            FINALLY
                XSharp.CoreDb.CloseAll()
                SET DEFAULT TO (cOldDir)
                System.IO.Directory.SetCurrentDirectory(cOldDir)
                TRY
                    System.IO.Directory.Delete(cTempPath, TRUE)
                CATCH
                    NOP
                END TRY
            END TRY
        END METHOD

        [Fact, Trait("Suite", "EmbeddedSQL")];
        METHOD TemporaryCursorIndexes() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR price_rows (id I, amount I, notes M)
                INSERT INTO price_rows VALUES (1, 30, "first")
                INSERT INTO price_rows VALUES (2, 0, "second")
                INSERT INTO price_rows VALUES (3, 10, "third")
                VAR source := DBF()
                VAR structural := Path.ChangeExtension(source, ".cdx")
                VAR independent := Path.Combine(SetDefault(), "amounts.cdx")
                INDEX ON id TAG byid
                Assert.True(DbCreateOrder("allamount", independent, "amount"))
                INDEX ON amount TAG positive FOR amount > 0
                Assert.True(File.Exists(source))
                Assert.True(File.Exists(Path.ChangeExtension(source, ".fpt")))
                Assert.True(File.Exists(independent))
                Assert.False(File.Exists(structural))
                Assert.True(OrdListRebuild())
                Assert.Equal("POSITIVE", (STRING)OrdName())
                Assert.False(DbSeek(0))
                DbGoTop()
                Assert.Equal("third", (STRING)FieldGet(3))
                DbSkip()
                Assert.Equal("first", (STRING)FieldGet(3))
                Assert.True(Seek(0, "price_rows", "allamount"))
                Assert.True(Seek(2, "price_rows", "byid"))
                Assert.False(File.Exists(structural))
                Assert.True(DbZap())
                Assert.Equal(3, (INT)OrdCount())
                Assert.False(DbSeek(30))
                INSERT INTO price_rows VALUES (4, 20, "fourth")
                Assert.True(Seek(20, "price_rows", "positive"))
                Assert.True(Seek(20, "price_rows", "allamount"))
                Assert.False(File.Exists(structural))
                DbCloseArea()
                Assert.False(File.Exists(source))
                Assert.True(File.Exists(independent))
            }, FALSE)
        END METHOD

        [Fact];
        METHOD TestIndexSeek() AS VOID
            VAR cOldDir := System.IO.Directory.GetCurrentDirectory()
            VAR oDir := System.IO.Directory.CreateDirectory(Path.Combine(Path.GetTempPath(), ;
                "IndexSeekTest_" + Guid.NewGuid():ToString("N")))
            VAR cTempPath := oDir:FullName
            TRY
                SET DEFAULT TO (cTempPath)
                CREATE TABLE SeekTest (Id INT, Name C(10))
                INSERT INTO SeekTest VALUES(1, "Alpha")
                INSERT INTO SeekTest VALUES(2, "Beta")
                INSERT INTO SeekTest VALUES(3, "Gamma")
                INDEX ON Name TAG NameIdx
                // Found -> pointer must not move.
                GO TOP
                VAR nRec := RecNo()
                Assert.True(IndexSeek("Beta"))
                Assert.Equal((INT)nRec, (INT) RecNo())

                // Not found -> pointer must not move
                nRec := RecNo()
                Assert.False(IndexSeek("Zeta"))
                Assert.Equal((INT)nRec, (INT) RecNo())

                // Found -> pointer must move
                GO TOP
                Assert.True(IndexSeek("Beta", .T.))
                Assert.Equal("Beta", ALLTRIM(SeekTest->Name))

                // Not found with lMovePointer = .T.
                Assert.False(IndexSeek("Zeta", .T.))

                // With alias string -> pointer must not move
                GO TOP
                nRec := RecNo()
                Assert.True(IndexSeek("Gamma", .F., "SeekTest"))
                Assert.Equal((INT)nRec, (INT) RecNo())

                // With workarea number -> pointer must not move
                GO TOP
                nRec := RecNo()
                Assert.True(IndexSeek("Alpha", .F., Select()))
                Assert.Equal((INT)nRec, (INT) RecNo())

                // Non-existent area -> must return false
                Assert.False(IndexSeek("Alpha", .F., "NonExistent"))
            FINALLY
                XSharp.CoreDb.CloseAll()
                SET DEFAULT TO (cOldDir)
                System.IO.Directory.SetCurrentDirectory(cOldDir)
                TRY ; System.IO.Directory.Delete(cTempPath, TRUE) ; CATCH ;NOP; END TRY
            END TRY
        END METHOD

        [Fact];
        METHOD TestGetFldStateAndSetFldState() AS VOID
            VAR previousMultiLocks := RuntimeState.GetValue<LOGIC>(Set.MultiLocks)
            VAR cOldDir := System.IO.Directory.GetCurrentDirectory()
            VAR oDir := System.IO.Directory.CreateDirectory(Path.Combine(Path.GetTempPath(), ;
                "FldStateTest_" + Guid.NewGuid():ToString("N")))
            VAR cTempPath := oDir:FullName

            TRY
                SET DEFAULT TO (cTempPath)

                // 3-field table  (field count differs from other tests -> fresh state array)
                CREATE TABLE FldTest (Id INT, Name C(10), Active L)
                INSERT INTO FldTest VALUES (1, "Alice", .T.)
                GO TOP

                SET MULTILOCKS ON
                Assert.True(CursorSetProp("Buffering", 5))
                Assert.Equal(1, (INT) GetFldState(0))           // deletion flag
                Assert.Equal(1, (INT) GetFldState(1))           // field 1 by number
                Assert.Equal(1, (INT) GetFldState("NAME"))      // field by name
                Assert.Equal("1111", (STRING) GetFldState(-1))  // all: deletion + 3 fields

                // SETFLDSTATE roundtrip: mark field 1 as modified (2)
                Assert.True(SetFldState(1, 2))
                Assert.Equal(2, (INT) GetFldState(1))
                Assert.Equal("1211", (STRING) GetFldState(-1))

                // SETFLDSTATE by name
                Assert.True(SetFldState("ACTIVE", 2))
                Assert.Equal(2, (INT) GetFldState("ACTIVE"))
                Assert.Equal(2, (INT) GetFldState(3))           // same field by number

                // Deletion field (0)
                Assert.True(SetFldState(0, 2))
                Assert.Equal(2, (INT) GetFldState(0))
                Assert.Equal("2212", (STRING) GetFldState(-1))  // deletion=2, Id=2, Name=1, Active=2

                // Reset a field back to 1
                Assert.True(SetFldState(1, 1))
                Assert.Equal(1, (INT) GetFldState(1))

                // Alias and workarea number overloads
                Assert.True(SetFldState(2, 2))
                Assert.Equal(2, (INT) GetFldState(2, "FldTest"))
                Assert.Equal(2, (INT) GetFldState(2, Select()))

                Assert.Equal(11u, Assert.ThrowsAny<Error>((Action){ => SetFldState(1, 5) }):SubCode)
                Assert.Equal(11u, Assert.ThrowsAny<Error>((Action){ => SetFldState(1, 0) }):SubCode)

                // EOF -> .NULL.  (verify as non-NIL, non-numeric — exact NULL type per runtime)
                GO BOTTOM
                SKIP
                Assert.True(Eof())
                VAR vNull := GetFldState(1)
                Assert.True((OBJECT) vNull IS System.DBNull)

                Assert.Equal(13u, Assert.ThrowsAny<Error>((Action){ => GetFldState(1, "NoSuchAlias") }):SubCode)

            FINALLY
                XSharp.CoreDb.CloseAll()
                RuntimeState.SetValue(Set.MultiLocks, previousMultiLocks)
                SET DEFAULT TO (cOldDir)
                System.IO.Directory.SetCurrentDirectory(cOldDir)
                TRY ; System.IO.Directory.Delete(cTempPath, TRUE) ; CATCH ; NOP; END TRY
            END TRY
        END METHOD

        [Fact];
        METHOD TestCursorSetPropAndCursorGetProp() AS VOID
            VAR previousMultiLocks := RuntimeState.GetValue<LOGIC>(Set.MultiLocks)
            VAR cOldDir := System.IO.Directory.GetCurrentDirectory()
            VAR oDir := System.IO.Directory.CreateDirectory(Path.Combine(Path.GetTempPath(), ;
                "CursorPropTest_" + Guid.NewGuid():ToString("N")))
            VAR cTempPath := oDir:FullName

            TRY
                SET DEFAULT TO (cTempPath)
                CREATE TABLE TmpX (Id INT, Name C(20), Active L)
                INSERT INTO TmpX VALUES (1, "Alice", .T.)
                GO TOP

                // Default buffering is 1 (off)
                Assert.Equal(1, (INT) CursorGetProp("Buffering"))
                Assert.Equal(3, (INT) CursorGetProp("SourceType"))

                SET MULTILOCKS ON
                // Set buffering to optimistic table (5)
                Assert.True(CursorSetProp("Buffering", 5))
                Assert.Equal(5, (INT) CursorGetProp("Buffering"))

                // Set buffering to pessimistic row (2) -- by alias
                Assert.True(CursorSetProp("Buffering", 2, "TmpX"))
                Assert.Equal(2, (INT) CursorGetProp("Buffering"))

                // Set buffering -- by workarea number
                Assert.True(CursorSetProp("Buffering", 3, Select()))
                Assert.Equal(3, (INT) CursorGetProp("Buffering"))

                Assert.Equal(1469u, Assert.ThrowsAny<Error>((Action){ => CursorSetProp("Buffering", 0) }):SubCode)
                Assert.Equal(1469u, Assert.ThrowsAny<Error>((Action){ => CursorSetProp("Buffering", 6) }):SubCode)
                Assert.Equal(1469u, Assert.ThrowsAny<Error>((Action){ => CursorSetProp("Buffering", "abc") }):SubCode)

                Assert.Equal(52u, Assert.ThrowsAny<Error>((Action){ => CursorSetProp("Buffering", 2, "NoSuchAlias") }):SubCode)
                Assert.Equal(52u, Assert.ThrowsAny<Error>((Action){ => CursorGetProp("Buffering", "NoSuchAlias") }):SubCode)

                // Read-only properties
                VAR cSrc := CursorGetProp("SourceName")
                Assert.True(IsString(cSrc))
                Assert.True(((STRING) cSrc):Contains(".DBF"))
                Assert.Equal("", (STRING) CursorGetProp("Database"))
                Assert.Equal(1468u, Assert.ThrowsAny<Error>((Action){ => CursorGetProp("SQL") }):SubCode)
                Assert.Equal(1467u, Assert.ThrowsAny<Error>((Action){ => CursorGetProp("ConnectHandle") }):SubCode)

                // Cargo cleared on close
                Assert.True(CursorSetProp("Buffering", 5))
                XSharp.CoreDb.CloseAll()
                DbUseArea(TRUE, "DBFVFP", Path.Combine(cTempPath, "TmpX.dbf"), "TmpX", FALSE, FALSE)
                Assert.Equal(1, (INT) CursorGetProp("Buffering"))

            FINALLY
                XSharp.CoreDb.CloseAll()
                RuntimeState.SetValue(Set.MultiLocks, previousMultiLocks)
                SET DEFAULT TO (cOldDir)
                System.IO.Directory.SetCurrentDirectory(cOldDir)
                TRY ; System.IO.Directory.Delete(cTempPath, TRUE) ; CATCH ; NOP; END TRY
            END TRY
        END METHOD

        [Fact];
        METHOD LabelCommandAbsorbed() AS VOID
            // LABEL FORM should compile and run without error (silent no-op)
            LABEL FORM "nonexistent.lbx"
            LABEL FORM "nonexistent.lbx" FOR .T.
            LABEL FORM "nonexistent.lbx" TO FILE "output.txt"
            LABEL FORM "nonexistent.lbx" TO PRINTER
            LABEL FORM "nonexistent.lbx" PREVIEW NOWAIT
            // If we get here without exception, the command is properly absorbed
            Assert.True(.T.)
        END METHOD

        [Fact, Trait("Category", "Commands")];
        METHOD ClearVariantsCompile AS VOID
            CLEAR
            CLEAR CLASS xyz
            CLEAR CLASSLIB
            CLEAR DLLS
            CLEAR FIELDS
            CLEAR GETS
            CLEAR MACROS
            CLEAR MENUS
            CLEAR POPUPS
            CLEAR PROGRAM
            CLEAR PROMPT
            CLEAR READ
            CLEAR TYPEAHEAD
            CLEAR WINDOWS
            Assert.True(TRUE)
        END METHOD

        [Fact, Trait("Category", "Commands")];
        METHOD ReleaseVariantsCompile AS VOID
            RELEASE BAR xyz
            RELEASE CLASSLIB xyz
            RELEASE LIBRARY xyz
            RELEASE MENUS
            RELEASE MODULE xyz
            RELEASE PAD xyz
            RELEASE POPUPS
            RELEASE PROCEDURE xyz
            RELEASE WINDOWS
            Assert.True(TRUE)
        END METHOD

        [Fact, Trait("Category", "NewObject")];
        METHOD NewObjectBasicTest AS VOID
            VAR o := NEWOBJECT("Custom")
            Assert.NotNull(o)
            Assert.True(o IS Custom)
        END METHOD

        [Fact, Trait("Category", "NewObject")];
        METHOD NewObjectWithEmptyModuleTest AS VOID
            VAR o := NEWOBJECT("Custom", "")
            Assert.NotNull(o)
        END METHOD

        [Fact, Trait("Category", "NewObject")];
        METHOD NewObjectWithModuleTest AS VOID
            // the class is found by its name. The library does not have to exist
            Assert.True(NEWOBJECT("Custom", "algo.vcx") IS Custom)
            Assert.True(NEWOBJECT("Custom", "algo.vcx", "algo.app") IS Custom)
            Assert.True(NEWOBJECT("Custom", NULL) IS Custom)
        END METHOD

        [Fact, Trait("Category", "NewObject")];
        METHOD NewObjectPrefersNamespaceOfModuleTest AS VOID
            // 2 libraries with a class of the same name
            Assert.True(NEWOBJECT("NewObjectSame", "NewObjLib1.vcx") IS NewObjLib1.NewObjectSame)
            Assert.True(NEWOBJECT("NewObjectSame", "NewObjLib2.vcx") IS NewObjLib2.NewObjectSame)
            Assert.True(NEWOBJECT("NEWOBJECTSAME", "c:\some dir\NEWOBJLIB2.VCX", "") IS NewObjLib2.NewObjectSame)
            Assert.True(NEWOBJECT("NewObjectSame", "newobjlib2") IS NewObjLib2.NewObjectSame)
            // the VFPXPorter replaces spaces in the file name with underscores
            Assert.True(NEWOBJECT("NewObjectSame", "NewObj Lib 3.vcx") IS NewObj_Lib_3.NewObjectSame)
        END METHOD

        [Fact, Trait("Category", "NewObject")];
        METHOD NewObjectInOtherModuleTest AS VOID
            // not in that library, but available: VFP finds it too
            Assert.True(NEWOBJECT("NewObjectOnly1", "NewObjLib2.vcx") IS NewObjLib1.NewObjectOnly1)
        END METHOD

        [Fact, Trait("Category", "NewObject")];
        METHOD NewObjectWithModuleAndInitParametersTest AS VOID
            VAR o := (NewObjLib2.NewObjectSame) NEWOBJECT("NewObjectSame", "NewObjLib2.vcx", "", 42, "abc")
            Assert.Equal(42, (INT) o:Arg1)
            Assert.Equal("abc", (STRING) o:Arg2)
        END METHOD

        [Fact, Trait("Category", "NewObject")];
        METHOD NewObjectUnknownClassWithModuleTest AS VOID
            VAR e := Assert.Throws<XSharp.Error>({ => NEWOBJECT("NewObjectNope", "NewObjLib1.vcx") })
            Assert.Equal((DWORD) EG_NOCLASS, e:Gencode)
        END METHOD

        [Fact, Trait("Category", "NewObject")];
        METHOD NewObjectWithOneInitParameterTest AS VOID
            VAR o := NEWOBJECT("NewObjectTestClass", "", "", 42)
            Assert.NotNull(o)
            VAR oTest := (NewObjectTestClass)o
            Assert.Equal(42, oTest:Arg1)
            Assert.Equal("", oTest:Arg2)
        END METHOD

        [Fact, Trait("Category", "NewObject")];
        METHOD NewObjectWithInitParametersTest AS VOID
            VAR o := NEWOBJECT("NewObjectTestClass", "", "", 42, "abc")
            Assert.NotNull(o)
            VAR oTest := (NewObjectTestClass)o
            Assert.Equal(42, oTest:Arg1)
            Assert.Equal("abc", oTest:Arg2)
        END METHOD
    END CLASS

END NAMESPACE

CLASS NewObjectTestClass
    PROPERTY Arg1 AS INT AUTO
    PROPERTY Arg2 AS STRING AUTO

    CONSTRUCTOR()
        SELF:Arg1 := 0
        SELF:Arg2 := ""

    CONSTRUCTOR(nArg1 AS INT)
        SELF:Arg1 := nArg1
        SELF:Arg2 := ""

    CONSTRUCTOR(nArg1 AS INT, cArg2 AS STRING)
        SELF:Arg1 := nArg1
        SELF:Arg2 := cArg2

END CLASS

// The classes of 3 class libraries, for the NEWOBJECT() tests
BEGIN NAMESPACE NewObjLib1
    CLASS NewObjectSame
        PUBLIC Arg1 AS USUAL
        PUBLIC Arg2 AS USUAL
        CONSTRUCTOR(a, b) CLIPPER
            SELF:Arg1 := a
            SELF:Arg2 := b
    END CLASS
    CLASS NewObjectOnly1
    END CLASS
END NAMESPACE

BEGIN NAMESPACE NewObjLib2
    CLASS NewObjectSame
        PUBLIC Arg1 AS USUAL
        PUBLIC Arg2 AS USUAL
        CONSTRUCTOR(a, b) CLIPPER
            SELF:Arg1 := a
            SELF:Arg2 := b
    END CLASS
END NAMESPACE

BEGIN NAMESPACE NewObj_Lib_3
    CLASS NewObjectSame
        PUBLIC Arg1 AS USUAL
        PUBLIC Arg2 AS USUAL
        CONSTRUCTOR(a, b) CLIPPER
            SELF:Arg1 := a
            SELF:Arg2 := b
    END CLASS
END NAMESPACE
