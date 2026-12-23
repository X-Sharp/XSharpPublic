USING XSharp.RDD.Enums
USING Xunit
USING XunitAssert := Xunit.Assert
BEGIN NAMESPACE XSharp.RDD.Tests
    [Xunit.Trait("Suite", "EmbeddedSQL")];
    [Xunit.Trait("Verification", "Durability")];
    PUBLIC CLASS LockLayoutTests
        [Fact];
        PUBLIC METHOD GenericLayout() AS VOID
            VAR scheme := XSharp.RDD.DbfLocking{}
            scheme:Initialize(DbfLockingModel.Clipper52)
            XunitAssert.Equal((INT64)1000000001, scheme:FileLockOffSet)
            XunitAssert.Equal((INT64)1000000002, scheme:RecnoOffSet(2, 20, 200))
            scheme:Initialize(DbfLockingModel.VoAnsi)
            XunitAssert.Equal((INT64)2147483649, scheme:FileLockOffSet)
            scheme:Initialize(DbfLockingModel.FoxPro)
            XunitAssert.Equal((INT64)1073741825, scheme:FileLockOffSet)
            XunitAssert.Equal((INT64)1073742044, scheme:RecnoOffSet(2, 20, 200))
            RETURN
    END CLASS
END NAMESPACE
