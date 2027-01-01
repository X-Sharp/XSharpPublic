// ExceptionTests.prg
// The FoxPro Exception object of CATCH TO oErr and CREATEOBJECT("Exception"). The error numbers are those of VFP 9.

USING System
USING System.IO
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests

    CLASS ExceptionTests

        [Fact, Trait("Category", "Exception")];
        METHOD CreateObjectTest AS VOID
            LOCAL oErr := CreateObject("Exception") AS USUAL
            Assert.Equal( "Exception", (STRING) IVarGet(oErr, "Class") )
            Assert.Equal( "Exception", (STRING) IVarGet(oErr, "Name") )
            Assert.Equal( "Exception", (STRING) IVarGet(oErr, "BaseClass") )
            Assert.Equal( 0, (INT) IVarGet(oErr, "ErrorNo") )
            Assert.Equal( 0, (INT) IVarGet(oErr, "LineNo") )
            Assert.Equal( 0, (INT) IVarGet(oErr, "StackLevel") )
            Assert.Equal( "", (STRING) IVarGet(oErr, "Message") )
            Assert.Equal( "", (STRING) IVarGet(oErr, "Details") )
            Assert.Equal( "", (STRING) IVarGet(oErr, "Procedure") )
            Assert.Equal( "", (STRING) IVarGet(oErr, "LineContents") )
            Assert.Equal( "", (STRING) IVarGet(oErr, "UserValue") )

        [Fact, Trait("Category", "Exception")];
        METHOD SubClassNamesTest AS VOID
            LOCAL oErr := MyExc{} AS USUAL
            Assert.Equal( "Myexc", (STRING) IVarGet(oErr, "Class") )
            Assert.Equal( "Myexc", (STRING) IVarGet(oErr, "Name") )
            Assert.Equal( "Exception", (STRING) IVarGet(oErr, "BaseClass") )
            Assert.Equal( "Exception", (STRING) IVarGet(oErr, "ParentClass") )

        [Fact, Trait("Category", "Exception")];
        METHOD WriteTest AS VOID
            LOCAL oErr := CreateObject("Exception") AS USUAL
            IVarPut(oErr, "Message", "my message")
            IVarPut(oErr, "ErrorNo", 77)
            IVarPut(oErr, "LineNo", 12)
            IVarPut(oErr, "Procedure", "myproc")
            IVarPut(oErr, "UserValue", 3)
            Assert.Equal( "my message", (STRING) IVarGet(oErr, "Message") )
            Assert.Equal( 77, (INT) IVarGet(oErr, "ErrorNo") )
            Assert.Equal( 12, (INT) IVarGet(oErr, "LineNo") )
            Assert.Equal( "myproc", (STRING) IVarGet(oErr, "Procedure") )
            Assert.Equal( 3, (INT) IVarGet(oErr, "UserValue") )
            // also as .NET exception
            Assert.Equal( "my message", ((System.Exception)(OBJECT) oErr):Message )
            AddProperty((OBJECT) oErr, "Extra", 5)
            Assert.Equal( 5, (INT) IVarGet(oErr, "Extra") )

        [Fact, Trait("Category", "Exception")];
        METHOD NetExceptionTest AS VOID
            CheckNumber( 1,    FileNotFoundException{"x", "nothere.txt"}, "nothere.txt" )
            CheckNumber( 1307, DivideByZeroException{}, "" )
            CheckNumber( 1234, IndexOutOfRangeException{}, "" )
            CheckNumber( 9,    InvalidCastException{}, "" )
            CheckNumber( 11,   ArgumentException{"x"}, "" )
            CheckNumber( 1924, NullReferenceException{}, "" )
            CheckNumber( 1705, UnauthorizedAccessException{}, "" )
            CheckNumber( 1098, System.Exception{"x"}, "" )

        [Fact, Trait("Category", "Exception")];
        METHOD RuntimeErrorTest AS VOID
            LOCAL oObject := CreateObject("Custom") AS USUAL
            LOCAL oNull := NULL_OBJECT AS OBJECT
            CheckError( 12,   {|| MemVarGet("nothere") }, "NOTHERE" )
            CheckError( 1733, {|| CreateObject("nothere") }, "NOTHERE" )
            CheckError( 1734, {|| IVarGet(oObject, "nothere") }, "NOTHERE" )
            CheckError( 1734, {|| Send(oObject, "nothere") }, "NOTHERE" )
            CheckError( 1924, {|| IVarGet(oNull, "nothere") }, "" )

        [Fact, Trait("Category", "Exception")];
        METHOD WrapTest AS VOID
            VAR ex   := InvalidOperationException{"inner"}
            VAR oErr := __VfpException(ex)
            Assert.Same( ex, oErr:InnerException )
            Assert.Equal( "inner", oErr:Message )
            // not wrapped twice
            Assert.Same( oErr, __VfpException(oErr) )
            Assert.True( __VfpCatchWhen(oErr, TRUE) )
            Assert.False( __VfpCatchWhen(oErr, FALSE) )

        [Fact, Trait("Category", "Exception")];
        METHOD CopyPropertiesTest AS VOID
            VAR oErr := __VfpException(ExceptionWithNumber{})
            Assert.Equal( 1234, oErr:ErrorNo )
            Assert.Equal( "my details", oErr:Details )
            Assert.Equal( 42, (INT) oErr:UserValue )

        PRIVATE STATIC METHOD CheckNumber(nExpected AS LONG, ex AS System.Exception, cDetails AS STRING) AS VOID
            VAR oErr := __VfpException(ex)
            Assert.Equal( nExpected, oErr:ErrorNo )
            Assert.Equal( cDetails, oErr:Details )

        PRIVATE STATIC METHOD CheckError(nExpected AS LONG, oBlock AS CODEBLOCK, cDetails AS STRING) AS VOID
            LOCAL oCaught := NULL AS System.Exception
            TRY
                Eval(oBlock)
            CATCH ex AS System.Exception
                oCaught := ex
            END TRY
            Assert.NotNull(oCaught)
            CheckNumber( nExpected, oCaught, cDetails )

    END CLASS

    CLASS MyExc INHERIT XSharp.VFP.Exceptions.Exception
    END CLASS

    INTERNAL CLASS ExceptionWithNumber INHERIT System.Exception
        PROPERTY ErrorNo   AS LONG   GET 1234
        PROPERTY Details   AS STRING GET "my details"
        PROPERTY UserValue AS USUAL  GET 42
    END CLASS
END NAMESPACE
