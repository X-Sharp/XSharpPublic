//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests
    // The expected values are the results of VFP 9
    CLASS TypeOfFieldTests
        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            RegisterFoxMemVarSupport()
        END CONSTRUCTOR

        PRIVATE METHOD CreateTestCursor AS VOID
            CREATE CURSOR typefoo (c C(10), n N(8,2), i I, b B, y Y, f F(8,2), l L, d D, t T, m M, g G, v V(10), q Q(10), w W, cn C(5) NULL, mn M NULL)
        END METHOD

        PRIVATE METHOD CheckAllFields AS VOID
            FOREACH cItem AS STRING IN "c=C,n=N,i=N,b=N,y=Y,f=N,l=L,d=D,t=T,m=M,g=G,v=C,q=Q,w=W,cn=C,mn=M":Split(c',')
                LOCAL cName := cItem:Substring(0, cItem:IndexOf('=')) AS STRING
                LOCAL cResult AS STRING
                cResult := cName + "=" + Type("typefoo." + cName)
                Assert.Equal(cItem, cResult)
                cResult := cName + "=" + Type("typefoo->" + cName)
                Assert.Equal(cItem, cResult)
                cResult := cName + "=" + Type(cName)
                Assert.Equal(cItem, cResult)
            NEXT
        END METHOD

        [Fact, Trait("Category", "Type")];
        METHOD FieldTypeIsTheTypeOfTheColumn AS VOID
            TRY
                SELF:CreateTestCursor()
                SELF:CheckAllFields()       // no record
                APPEND BLANK
                SELF:CheckAllFields()       // empty values
                REPLACE c WITH "a", m WITH "memo text", v WITH "v", cn WITH NULL, mn WITH NULL
                SELF:CheckAllFields()       // values and NULL
                SKIP
                SELF:CheckAllFields()       // end of file
            FINALLY
                USE IN typefoo
            END TRY
        END METHOD

        [Fact, Trait("Category", "Type")];
        METHOD FieldOfAnotherWorkarea AS VOID
            TRY
                SELF:CreateTestCursor()
                CREATE CURSOR typebar (z C(1))
                Assert.Equal("M", Type("typefoo.m"))
                Assert.Equal("M", Type("TYPEFOO.M"))
                Assert.Equal("M", Type(" typefoo.m "))
                Assert.Equal("M", Type("(typefoo.m)"))
                Assert.Equal("U", Type("m"))
                Assert.Equal("U", Type("typefoo.nofield"))
                Assert.Equal("U", Type("notypealias.m"))
                Assert.Equal("U", Type("typefoo.m", 1))
            FINALLY
                USE IN typebar
                USE IN typefoo
            END TRY
        END METHOD

        [Fact, Trait("Category", "Type")];
        METHOD ExpressionHasTheTypeOfItsValue AS VOID
            TRY
                SELF:CreateTestCursor()
                APPEND BLANK
                REPLACE m WITH "memo text"
                Assert.Equal("C", Type("typefoo.m + 'x'"))
                Assert.Equal("C", Type("ALLTRIM(typefoo.m)"))
                Assert.Equal("N", Type("(typefoo.n) + (typefoo.i)"))
                Assert.Equal("N", Type("1.5"))
                Assert.Equal("L", Type(".T."))
                Assert.Equal("U", Type(""))
            FINALLY
                USE IN typefoo
            END TRY
        END METHOD

        [Fact, Trait("Category", "Type")];
        METHOD FieldComesBeforeVariable AS VOID
            TRY
                SELF:CreateTestCursor()
                MemVarPut("mn", 5)
                MemVarPut("typevar", "text")
                Assert.Equal("M", Type("mn"))
                Assert.Equal("N", Type("m.mn"))
                Assert.Equal("U", Type("m.m"))
                Assert.Equal("C", Type("typevar"))
                USE IN typefoo
                Assert.Equal("N", Type("mn"))
            FINALLY
                _MClear()
            END TRY
        END METHOD
    END CLASS
END NAMESPACE
