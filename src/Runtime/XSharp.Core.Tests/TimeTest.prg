//
// Copyright (c) XSharp B.V.  All Rights Reserved.  
// Licensed under the Apache License, Version 2.0.  
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING System.Linq
USING System.Text
USING XUnit

BEGIN NAMESPACE XSharp.Core.Tests
    [Collection("Runtime settings")];
    CLASS TimeTests IMPLEMENTS IDisposable
        PRIVATE INITONLY oldAmPm := GetAmPm() AS LOGIC
        PRIVATE INITONLY oldAM := GetAMExt() AS STRING
        PRIVATE INITONLY oldPM := GetPMExt() AS STRING

        PUBLIC METHOD Dispose() AS VOID
            SetAmPm(oldAmPm)
            SetAMExt(oldAM)
            SetPMExt(oldPM)
        END METHOD


	[Fact, Trait("Category", "Time")];
	METHOD AmPmTest() AS VOID
		VAR time := "16:55:23"
		SetAmPm(TRUE)
		SetAMExt(" AM")
		SetPMExt(" PM")
		Assert.Equal("04:55:23 PM",AmPm(time))
		time := "26:55:23"
		Assert.Equal("",AmPm(time))
		Assert.Equal("",AmPm(NULL))
	RETURN

		[Fact, Trait("Category", "Time")];
		METHOD ElapTimeTest() AS VOID
			LOCAL lAmPm := GetAmPm() AS LOGIC
			SetAmPm(FALSE)
			Assert.Equal("11:23:34",ElapTime("12:00:00","23:23:34"))
			Assert.Equal("12:36:26",ElapTime("23:23:34","12:00:00"))	
			Assert.Equal("06:36:26",ElapTime("29:23:34","12:00:00"))

			Assert.Equal(3600U,Secs(ElapTime("10:00:0","11:00:00")))
			Assert.Equal(3600U,Secs(ElapTime("10:00:0","11:00:0")))
			Assert.Equal(3600U,Secs(ElapTime("10:00:","11:00:")))
			Assert.Equal(3600U,Secs(ElapTime("10:00","11:00")))
			Assert.Equal(3600U,Secs(ElapTime("10:0","11:0")))
			Assert.Equal(3600U,Secs(ElapTime("10","11")))
			SetAmPm(lAmPm)
		RETURN

		[Fact, Trait("Category", "Time")];
		METHOD SecondsTest() AS VOID
			LOCAL r81, r82 AS REAL8
            VAR before := DateTime.Now
            r81 := Seconds()
            VAR after := DateTime.Now
            // Seconds() rounds to hundredths and resets at midnight.
            VAR elapsed := (after - before):TotalSeconds
            VAR delta := Math.Abs(r81 - before:TimeOfDay:TotalSeconds)
            Assert.True(Math.Min(delta, 86400.0 - delta) <= elapsed + 0.01)
            Assert.InRange(r81, 0.0, 86400.0)
			r81 := Secs("12:00:00")
			r82 := Secs("12:00:01")
			Assert.True(r82 == r81 + 1.0)

			Assert.Equal(0U,    Secs("1"))
			Assert.Equal(3600U, Secs("01"))
			Assert.Equal(36000U,Secs("10"))
			Assert.Equal(3600U, Secs("01:"))
			Assert.Equal(3600U, Secs("01:00"))
			Assert.Equal(3600U, Secs("01:00:00"))

			Assert.Equal(3661U, Secs("01:01:01"))
			Assert.Equal(40260U,Secs("11:11"))
			Assert.Equal(39600U,Secs("11"))

		[Fact, Trait("Category", "Time")];
		METHOD ConTimeTest() AS VOID
			LOCAL cTime AS STRING
			cTime := ConTime(12,0,0)
			Assert.Equal("12:00:00", cTime)
			cTime := ConTime(24,0,0)
			Assert.Equal("", cTime)
			cTime := ConTime(23,60,0)
			Assert.Equal("", cTime)
			cTime := ConTime(23,59,60)
			Assert.Equal("", cTime)

		[Fact, Trait("Category", "Time")];
		METHOD TimeTest() AS VOID
            SetAMExt("")
            SetPMExt("")
            FOREACH VAR useAmPm IN <LOGIC>{FALSE, TRUE}
                SetAmPm(useAmPm)
                VAR before := Time24()
                VAR actual := Time()
                VAR after := Time24()
                IF useAmPm
                    before := AmPm(before)
                    after := AmPm(after)
                ENDIF
                Assert.True(actual == before .OR. actual == after)
            NEXT
        RETURN

	END CLASS
END NAMESPACE
