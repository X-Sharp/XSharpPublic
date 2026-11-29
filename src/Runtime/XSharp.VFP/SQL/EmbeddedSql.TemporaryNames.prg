//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

BEGIN NAMESPACE XSharp.VFP

INTERNAL STATIC CLASS SqlTemporaryNames

    INTERNAL STATIC METHOD NewToken() AS STRING
        RETURN System.Guid.NewGuid():ToString("N")

    INTERNAL STATIC METHOD NewAlias(prefix AS STRING) AS STRING
        RETURN NewAliasWithToken(prefix, NewToken())

    INTERNAL STATIC METHOD NewAliasWithToken(prefix AS STRING, uniqueToken AS STRING) AS STRING
        LOCAL aliasName := prefix + uniqueToken:Substring(0, 8):ToUpperInvariant() AS STRING
        RETURN __UniqueAlias(aliasName)

    INTERNAL STATIC METHOD NewTemporaryPath(prefix AS STRING, extension AS STRING) AS STRING
        RETURN CreatePath(System.IO.Path.GetTempPath(), prefix, extension, NewToken())

    INTERNAL STATIC METHOD CreatePath(directory AS STRING, prefix AS STRING, ;
        extension AS STRING, uniqueToken AS STRING) AS STRING
        RETURN System.IO.Path.Combine(directory, prefix + uniqueToken + extension)

END CLASS

END NAMESPACE
