//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Concurrent
USING XSharp.RDD
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

/// Optional guarantees in addition to ordinary IRdd navigation.
[Flags];
PUBLIC ENUM SqlRddCapabilities
    MEMBER None := 0
    MEMBER AutoOpen := 1
    MEMBER IndependentReaders := 2
    MEMBER Insert := 4
    MEMBER Update := 8
    MEMBER Delete := 16
    MEMBER Write := 28
    MEMBER StableFields := 32
    MEMBER TypedSeek := 64
    MEMBER Sequential := 128
END ENUM

/// Open an empty private work area using the requested alias and schema.
/// Publish must atomically create a new destination without replacing one.
/// Dispose rolls back unpublished stages and leaves a published area open.
PUBLIC INTERFACE ISqlTableStage INHERIT IDisposable
    PROPERTY Target AS IRdd GET
    METHOD Publish() AS VOID
END INTERFACE

PUBLIC DELEGATE SqlTableFactory(name AS STRING, aliasName AS STRING, fields AS RddFieldInfo[]) AS ISqlTableStage

/// Register custom driver guarantees at application startup. Registrations are
/// immutable and apply only to the exact type, never to its subclasses.
PUBLIC STATIC CLASS SqlRddDrivers
    PRIVATE STATIC INITONLY drivers := ConcurrentDictionary<Type, SqlRddCapabilities>{} AS ConcurrentDictionary<Type, SqlRddCapabilities>

    INTERNAL STATIC INITONLY factories := ConcurrentDictionary<Type, SqlTableFactory>{} AS ConcurrentDictionary<Type, SqlTableFactory>

    PRIVATE STATIC METHOD CheckDriver(driver AS Type) AS VOID
        IF driver == NULL .OR. !TYPEOF(IRdd):IsAssignableFrom(driver) .OR. driver:IsAbstract .OR. driver:ContainsGenericParameters
            THROW ArgumentException{"Expected a concrete IRdd type", NAMEOF(driver)}
        ENDIF
        RETURN

    PUBLIC STATIC METHOD RegisterStorage(driver AS Type, factory AS SqlTableFactory) AS VOID
        CheckDriver(driver)
        IF factory == NULL
            THROW ArgumentNullException{NAMEOF(factory)}
        ENDIF
        IF !factories:GetOrAdd(driver, factory):Equals(factory)
            THROW InvalidOperationException{"SQL storage already registered for " + driver:FullName}
        ENDIF
        RETURN

    PUBLIC STATIC METHOD Register(driver AS Type, capabilities AS SqlRddCapabilities) AS VOID
        CheckDriver(driver)
        IF (INT)capabilities < 0 .OR. (INT)capabilities > 255
            THROW ArgumentOutOfRangeException{NAMEOF(capabilities)}
        ENDIF
        IF drivers:GetOrAdd(driver, capabilities) != capabilities
            THROW InvalidOperationException{"SQL capabilities already registered for " + driver:FullName}
        ENDIF
        RETURN

    PUBLIC STATIC METHOD Capabilities(rdd AS IRdd) AS SqlRddCapabilities
        IF rdd == NULL
            THROW ArgumentNullException{NAMEOF(rdd)}
        ENDIF
        RETURN Resolve(rdd:Driver, rdd:GetType())

    INTERNAL STATIC METHOD Resolve(name AS STRING, driver AS Type) AS SqlRddCapabilities
        IF driver == NULL
            RETURN SqlRddCapabilities.None
        ENDIF
        IF drivers:TryGetValue(driver, OUT VAR declared)
            RETURN declared
        ENDIF
        IF RegisteredRDD.Find(name)?:RddType == driver
            SWITCH name
            CASE "SDF"
            CASE "DELIM"
            CASE "CSV"
            CASE "TSV"
                RETURN SqlRddCapabilities.Sequential
            CASE "DBFNTX"
                RETURN SqlRddCapabilities.AutoOpen | SqlRddCapabilities.IndependentReaders | ;
                    SqlRddCapabilities.Write | SqlRddCapabilities.StableFields | SqlRddCapabilities.TypedSeek
            CASE "CAVODBF"
            CASE "DBF"
            CASE "DBFCDX"
            CASE "DBFVFP"
            CASE "DBFDBT"
            CASE "DBFFPT"
            CASE "DBFMEMO"
            CASE "DBFMEMOCDX"
                RETURN SqlRddCapabilities.AutoOpen | SqlRddCapabilities.IndependentReaders | ;
                    SqlRddCapabilities.Write | SqlRddCapabilities.StableFields
            END SWITCH
        ENDIF
        RETURN SqlRddCapabilities.None
END CLASS

END NAMESPACE
