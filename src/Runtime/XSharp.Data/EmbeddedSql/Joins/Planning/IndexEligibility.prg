//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlJoinIndexEligibility
    PRIVATE STATIC METHOD IsIndexJoinSeekFieldPair(outerFieldType AS STRING, innerFieldType AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(outerFieldType) .OR. String.IsNullOrEmpty(innerFieldType)
            RETURN FALSE
        ENDIF
        SWITCH innerFieldType:ToUpperInvariant()
        CASE "I"
            // Require matching integer outer key so CDX integer seek never rounds fractional values.
            RETURN String.Equals(outerFieldType, "I", StringComparison.OrdinalIgnoreCase)
        CASE "N"
        CASE "B"
        CASE "F"
        CASE "D"
            RETURN TRUE
        OTHERWISE
            // Leave C, V, Y, T, L to hash joins (which support exact/ANSI/collation/sub-day semantics).
            RETURN FALSE
        END SWITCH

    INTERNAL STATIC METHOD VerifyJoinTagCoverage(tableName AS STRING, tagOrder AS LONG, recordCount AS LONG) AS LOGIC
        VAR rdd := SqlWorkarea.TryGetRdd(tableName)
        IF rdd == NULL
            RETURN FALSE
        ENDIF
        USING VAR areaScope := SqlWorkAreaScope.CaptureAndSelect(rdd:Area)
        VAR focus := SqlOrderScope{}
        LOCAL readFailure := NULL AS Exception
        TRY
            RETURN focus:TryActivate(rdd, tagOrder, TRUE) .AND. SqlIndexHelper.HasCompleteKeyCoverage(tagOrder, recordCount)
        CATCH failure AS Exception
            IF SqlErrors.IsFatalOrStorageException(failure)
                readFailure := failure
                THROW
            ENDIF
            RETURN FALSE
        FINALLY
            focus:Restore(readFailure)
        END TRY

    INTERNAL STATIC METHOD FindJoinOrder(pair AS SqlEqualityKeyFieldPair, inner := NULL AS IRdd) AS LONG
        IF !pair:Compatible .OR. !IsIndexJoinSeekFieldPair(SqlKeySemantics.FieldType(pair:OuterTable, pair:OuterField:Name), ;
                SqlKeySemantics.FieldType(pair:InnerTable, pair:InnerField:Name))
            RETURN 0
        ENDIF
        IF inner != NULL .AND. !SqlIndexHelper.SupportsBinaryKeyOptimization(inner)
            IF !SqlRddDrivers.Capabilities(inner):HasFlag(SqlRddCapabilities.TypedSeek)
                RETURN 0
            ENDIF
            USING VAR area := SqlWorkAreaScope.CaptureAndSelect(inner:Area)
            TRY
                VAR tag := SqlIndexHelper.FindTypedOrder(inner, inner:FieldIndex(pair:InnerField:Name))
                RETURN IIF(tag == NULL, 0, tag:OrderNumber)
            CATCH failure AS Exception WHEN !SqlErrors.IsFatalOrStorageException(failure)
                RETURN 0
            END TRY
        ENDIF
        RETURN SqlIndexHelper.FindSimpleFieldOrder(pair:InnerTable, pair:InnerField:Name, TRUE)

    INTERNAL STATIC METHOD JoinProbeField(pair AS SqlEqualityKeyFieldPair, scope AS SqlAliasScope, innerRdd AS IRdd, ;
        fieldPos AS INT, order AS LONG, probes AS List<SqlJoinIndexProbe>) AS RddFieldInfo
        IF fieldPos == 0 .OR. !SqlIndexHelper.SupportsBinaryKeyOptimization(innerRdd) .OR. ;
            (probes != NULL .AND. probes:Exists({ p => p:Order == order }))
            RETURN NULL
        ENDIF
        VAR field := innerRdd:GetField(fieldPos)
        IF !SqlKeySemantics.SupportsOrderedKey(field) .OR. SqlFieldBinding.EarlyExitField(pair:OuterField, scope, TRUE)?:FieldType != field:FieldType .OR. ;
           SqlCdxProbe.IsDescendingOrder(innerRdd, order) .OR. !QueryOptimizer.HasExactFieldKey(innerRdd, order, field)
            RETURN NULL
        ENDIF
        RETURN field
END CLASS

END NAMESPACE
