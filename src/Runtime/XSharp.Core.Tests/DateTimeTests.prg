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
    CLASS DateTimeTests

		[Trait("Category", "DateTime")];
		[Fact];
		METHOD Conversions() AS VOID 
			Assert.Equal(DateTime.MinValue, SToDt(" "))
			Assert.Equal(DateTime.MinValue, SToDt("424242"))
			Assert.Equal(DateTime{2021,1,1}, SToDt("20210101"))
		    Assert.Equal(DtToS(	DateTime{2021,1,1}), "20210101")
		    Assert.Equal(DtToS(	DateTime.MinValue), "        ")
            Assert.Equal(CToDtAnsi(	"2021.10.21") , DateTime{2021,10,21} )
            VAR oldEpoch := SetEpoch(1930)
            TRY
                Assert.Equal(DateTime{2021, 10, 21}, CToDt("21.10.21", "YY.MM.DD"))
                Assert.Equal(DateTime{2029, 12, 31}, CToDt("29.12.31", "YY.MM.DD"))
                Assert.Equal(DateTime{1930, 1, 1}, CToDt("30.01.01", "YY.MM.DD"))
                Assert.Equal(DateTime{1930, 1, 1}, SToDt("00300101"))
                Assert.Equal(DateTime{2029, 12, 31}, SToDt("00291231"))
                Assert.Equal(DateTime{1931, 1, 1}, ConDateTime(31, 1, 1))
                Assert.Equal(DateTime.MinValue, SToDt("00300229"))
                Assert.Equal(DateTime{2030, 1, 1}, SToDt("20300101"))
            FINALLY
                SetEpoch(oldEpoch)
            END TRY
            Assert.Equal(	DateTime{2021,1,1}, DateTime(2021,1,1))
            Assert.Equal(	DateTime{2021,1,2}, DateTime(2021,1,2,0))
            Assert.Equal(	DateTime{2021,1,3}, DateTime(2021,1,3,0,0))
            Assert.Equal(	DateTime{2021,1,4}, DateTime(2021,1,4,0,0,0))
		RETURN

	END CLASS
END NAMESPACE // XSharp.Runtime.Tests
