USING System
USING System.Collections.Generic
USING XSharp.Data.Sql
USING Xunit
USING XSharp.RDD
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.EmbeddedSql.DialectTests

// A work area without a DBF, index or physical path.
PUBLIC CLASS MemoryRows INHERIT Workarea
    PRIVATE rows := List<INT>{} AS List<INT>
    PRIVATE current AS DWORD
    PUBLIC OVERRIDE PROPERTY Driver AS STRING GET "MEMORYROWS"
    PUBLIC OVERRIDE PROPERTY RecCount AS DWORD GET (DWORD)SELF:rows:Count
    PUBLIC OVERRIDE PROPERTY RecNo AS DWORD GET SELF:current

    PUBLIC OVERRIDE METHOD Open(info AS DbOpenInfo) AS LOGIC
        SELF:rows:AddRange(<INT>{1,2,3})
        RETURN SELF:CreateFields(<RddFieldInfo>{RddFieldInfo{"ID","N",8,0}}) .AND. SELF:GoTop()

    PUBLIC OVERRIDE METHOD GoTop() AS LOGIC
        RETURN SELF:GoTo(1u)

    PUBLIC OVERRIDE METHOD GoBottom() AS LOGIC
        RETURN SELF:GoTo(SELF:RecCount)

    PUBLIC OVERRIDE METHOD GoTo(number AS DWORD) AS LOGIC
        SELF:EoF := number == 0 .OR. number > SELF:RecCount
        SELF:BoF := SELF:RecCount == 0
        SELF:current := IIF(SELF:EoF, SELF:RecCount + 1u, number)
        RETURN TRUE

    PUBLIC OVERRIDE METHOD Skip(count AS INT) AS LOGIC
        VAR nextRow := (INT)SELF:current + count
        SELF:GoTo((DWORD)Math.Max(1, nextRow))
        SELF:BoF := nextRow < 1 .OR. SELF:RecCount == 0
        RETURN TRUE

    PUBLIC OVERRIDE METHOD GetValue(position AS INT) AS OBJECT
        IF position != 1
            THROW ArgumentOutOfRangeException{"position"}
        ENDIF
        RETURN IIF(SELF:EoF, 0, SELF:rows[(INT)SELF:current - 1])

    PUBLIC OVERRIDE METHOD GoCold() AS LOGIC
        RETURN TRUE

    PUBLIC OVERRIDE METHOD Flush() AS LOGIC
        RETURN TRUE
END CLASS

PUBLIC CLASS RegisteredRows INHERIT MemoryRows
END CLASS

PUBLIC CLASS ChildRows INHERIT RegisteredRows
END CLASS

PUBLIC CLASS CapabilityTests
    [Fact];
    PUBLIC METHOD ExactRegistration() AS VOID
        SqlRddDrivers.Register(TYPEOF(RegisteredRows), SqlRddCapabilities.AutoOpen)
        SqlRddDrivers.Register(TYPEOF(RegisteredRows), SqlRddCapabilities.AutoOpen)
        Assert.Equal(SqlRddCapabilities.AutoOpen, SqlRddDrivers.Capabilities(RegisteredRows{}))
        Assert.Equal(SqlRddCapabilities.None, SqlRddDrivers.Capabilities(ChildRows{}))
        Assert.Equal(SqlRddCapabilities.None, SqlRddDrivers.Capabilities(MemoryRows{}))
        Assert.Throws<InvalidOperationException>({ => SqlRddDrivers.Register(TYPEOF(RegisteredRows), SqlRddCapabilities.Write) })
        Assert.Throws<ArgumentException>({ => SqlRddDrivers.Register(TYPEOF(STRING), SqlRddCapabilities.None) })
        Assert.Throws<ArgumentOutOfRangeException>({ => SqlRddDrivers.Register(TYPEOF(ChildRows), (SqlRddCapabilities)(-1)) })
        RETURN
END CLASS
END NAMESPACE
