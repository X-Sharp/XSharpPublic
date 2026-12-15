USING System
USING System.IO
USING Xunit
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Core.Tests
    [Trait("Suite", "EmbeddedSQL")];
    [Trait("Verification", "Durability")];
    PUBLIC CLASS JournalFormatTests
        // Fixed preparing control records with GUID bytes 00..0F.
        [Fact];
        PUBLIC METHOD DurableFormatReference() AS VOID
            SELF:CheckHeader(JournalFormat.Dml, "WFNKQ2QAAAABAAAAAAAAAAAAAAAAAAAAAQAAAAABAgMEBQYHCAkKCwwNDg8BAAAAAAAAAAAwAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABAA3N1Scu2Zq+WdtU0r+L/5Htx7BAN5ODol/KAMwRLY")
            RETURN

        [Fact];
        PUBLIC METHOD DdlControlReference() AS VOID
            SELF:CheckHeader(JournalFormat.Ddl, "WFNKQ2QAAAABAAAAAQAAAAEAAAAAAAAAAgAAAAABAgMEBQYHCAkKCwwNDg8BAAAAAAAAAAAwAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAJMwblbt5IapixPywq0Ac7Xt98hqs8//GB/DWySjQOc0")
            RETURN

        PRIVATE METHOD CheckHeader(operation AS INT, expected AS STRING) AS VOID
            USING VAR buffer := MemoryStream{}
            VAR id := Guid.Parse("03020100-0504-0706-0809-0a0b0c0d0e0f")
            JournalFormat.WriteHeader(buffer, JournalFormat.Coordinator, id, operation)
            VAR writer := BinaryWriter{buffer}
            writer:Write((INT64)1)
            writer:Write((INT64)12288)
            writer:Write(0)
            writer:Write(0)
            writer:Write(BYTE[]{32})
            Assert.Equal<BYTE>(Convert.FromBase64String(expected), JournalFormat.Finish(buffer))
            RETURN
    END CLASS
END NAMESPACE
