//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlTemporaryNames

    PRIVATE STATIC temporaryDirectoryForTesting := NULL AS STRING

    INTERNAL STATIC METHOD NewToken() AS STRING
        RETURN System.Guid.NewGuid():ToString("N")

    INTERNAL STATIC METHOD NewAlias(prefix AS STRING) AS STRING
        RETURN NewAliasWithToken(prefix, NewToken())

    INTERNAL STATIC METHOD NewAliasWithToken(prefix AS STRING, uniqueToken AS STRING) AS STRING
        LOCAL aliasName := prefix + uniqueToken:Substring(0, 8):ToUpperInvariant() AS STRING
        RETURN __UniqueAlias(aliasName)

    INTERNAL STATIC METHOD NewTemporaryPath(prefix AS STRING, extension AS STRING) AS STRING
        LOCAL directory := temporaryDirectoryForTesting AS STRING
        IF System.String.IsNullOrEmpty(directory)
            directory := System.IO.Path.GetTempPath()
        ENDIF
        RETURN CreatePath(directory, prefix, extension, NewToken())

    INTERNAL STATIC METHOD SetTemporaryDirectoryForTesting(directory AS STRING) AS STRING
        LOCAL previousDirectory := temporaryDirectoryForTesting AS STRING
        temporaryDirectoryForTesting := directory
        RETURN previousDirectory

    INTERNAL STATIC METHOD CreatePath(directory AS STRING, prefix AS STRING, ;
        extension AS STRING, uniqueToken AS STRING) AS STRING
        RETURN System.IO.Path.Combine(directory, prefix + uniqueToken + extension)

END CLASS

END NAMESPACE
