//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING Xunit

BEGIN NAMESPACE XSharp.RT.Tests

    // RuntimeState.Dialect is shared by all test collections.
    [CollectionDefinition("Runtime dialect", DisableParallelization := TRUE)];
    CLASS DialectTestCollection
    END CLASS

    ABSTRACT CLASS DialectTestBase IMPLEMENTS IDisposable
        PRIVATE INITONLY oldDialect := RuntimeState.Dialect AS XSharpDialect

        PUBLIC METHOD Dispose() AS VOID
            RuntimeState.Dialect := SELF:oldDialect
        END METHOD
    END CLASS

END NAMESPACE
