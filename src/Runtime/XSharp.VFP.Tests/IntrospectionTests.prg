//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING System.Linq
USING System.Text
USING System.IO
USING System.Threading.Tasks
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests
	CLASS IntrospectionTests
	    STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
        END CONSTRUCTOR

        [Fact, Trait("Category", "Introspection")];
        METHOD AClassFromObjectReturnsHierarchy AS VOID
            VAR o := Custom{}
            LOCAL ARRAY aClasses(1)
            VAR nCount := AClass(aClasses, o)
            Assert.True(nCount > 0)
            Assert.Equal(nCount, ALen(aClasses, 1))
            Assert.Equal("CUSTOM", aClasses[1])
        END METHOD

        [Fact, Trait("Category", "Introspection")];
        METHOD AClassInvalidTypeReturnsZero AS VOID
            LOCAL ARRAY aClasses(1)
            VAR nCount := AClass(aClasses, "NonExistentClass")
            Assert.Equal(0, (INT)nCount)
        END METHOD

        [Fact, Trait("Category", "Introspection")];
        METHOD ASessionsReturnsSessions AS VOID
            LOCAL ARRAY laSessions(1)
            VAR nCount := ASessions(laSessions)
            Assert.True(nCount > 0)
            Assert.Equal((INT)nCount, (INT)ALen(laSessions))
            Assert.Equal(0, (INT)ALen(laSessions, 2))
            VAR ids := HashSet<INT>{}
            FOR VAR i := 1 TO (INT)nCount
                VAR id := (INT)laSessions[i]
                Assert.True(id > 0)
                Assert.True(ids:Add(id))
            NEXT
            Assert.Contains(XSharp.RuntimeState.DataSession:Id, ids)
        END METHOD

        [Fact, Trait("Category", "Introspection")];
        METHOD ASessionsExcludesDatabaseContainerSession() AS VOID
            Assert.NotNull(XSharp.RDD.DbcManager.Databases)
            LOCAL ARRAY sessions(2, 2)
            VAR count := (INT)ASessions(sessions)
            Assert.True(count > 0)
            Assert.Equal(0, (INT)ALen(sessions, 2))
            FOR VAR i := 1 TO count
                Assert.True((INT)sessions[i] > 0)
            NEXT
        END METHOD

        [Fact, Trait("Category", "Introspection")];
        METHOD ASessionsIncludesMultipleSessions() AS VOID
            VAR currentId := XSharp.RuntimeState.DataSession:Id
            // Use a dedicated thread so normal session cleanup can reclaim its session.
            VAR worker := Task.Factory:StartNew(Action{ { =>
                VAR extraSession := XSharp.RDD.DataSession{"ASessions test"}
                LOCAL ARRAY ids(1)
                VAR count := (INT)ASessions(ids)
                Assert.True(count >= 2)
                Assert.True(AScan(ids, currentId) > 0)
                Assert.True(AScan(ids, extraSession:Id) > 0)
            } }, TaskCreationOptions.LongRunning)
            Assert.True(worker:Wait(TimeSpan.FromSeconds(10)))
        END METHOD

        [Fact, Trait("Category", "Introspection")];
        METHOD AStackInfoReturnsStack AS VOID
            LOCAL ARRAY aStack(1)
            VAR nLevels := AStackInfo(aStack)
            Assert.True(nLevels > 0)
            Assert.Equal(6, (INT)ALen(aStack, 2))
            Assert.Equal(1, (INT)aStack[1, 1])
        END METHOD

	END CLASS
END NAMESPACE // XSharp.VFP.Tests
