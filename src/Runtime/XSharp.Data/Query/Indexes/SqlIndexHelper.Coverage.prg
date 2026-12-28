//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Sql
USING System.Collections.Generic
USING System.Text
USING XSharp
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

PUBLIC PARTIAL STATIC CLASS SqlIndexHelper
    // The calling optimizer scope restores the previous order after the seek.
    INTERNAL STATIC METHOD TryActivateCoveredOrder(tagMatch AS SqlIndexTagMatch, savedOrder AS LONG, ;
        recordCount AS LONG) AS LOGIC
        VAR rdd := RuntimeState.DataSession:CurrentWorkarea
        IF tagMatch:OrderNumber == savedOrder
            IF SqlWorkarea.CurrentOrder(rdd) != savedOrder
                RETURN FALSE
            ENDIF
        ELSEIF !SqlWorkarea.TrySetOrder(rdd, tagMatch:OrderNumber, TRUE)
            RETURN FALSE
        ENDIF
        RETURN HasValidKeyCoverage(tagMatch, recordCount)

    /// <summary>
    /// Verifies in O(1) via IDbIndexCapabilities (falling back to metadata checks on non-capability RDDs)
    /// that the active matched tag covers all visible records without scanning index pages.
    /// </summary>
    PUBLIC STATIC METHOD HasValidKeyCoverage(tagMatch AS SqlIndexTagMatch, recordCount AS LONG) AS LOGIC
        IF tagMatch == NULL .OR. tagMatch:OrderNumber <= 0 .OR. recordCount < 0
            RETURN FALSE
        ENDIF
        IF tagMatch:IsNotDeletedFiltered .AND. !SetDeleted()
            RETURN FALSE
        ENDIF
        TRY
            VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
            IF oRdd IS IDbIndexCapabilities VAR caps
                IF !caps:HasCompleteOrderCoverage((INT)tagMatch:OrderNumber, tagMatch:IsNotDeletedFiltered, OUT VAR isNotDeleted)
                    RETURN FALSE
                ENDIF
                RETURN !tagMatch:IsNotDeletedFiltered .OR. isNotDeleted
            ENDIF
            IF !tagMatch:IsNotDeletedFiltered
                RETURN HasCompleteKeyCoverage(tagMatch:OrderNumber, recordCount)
            ENDIF
            IF (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != tagMatch:OrderNumber
                RETURN FALSE
            ENDIF
            VAR keyCount := (USUAL)DbOrderInfo(DBOI_KEYCOUNT, "", tagMatch:OrderNumber)
            IF IsNil(keyCount) .OR. keyCount:IsNull
                RETURN FALSE
            ENDIF
            LOCAL count := (LONG)keyCount AS LONG
            RETURN count >= 0 .AND. count <= recordCount
        CATCH ex AS Exception
            IF SqlErrors.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN FALSE
        END TRY

    /// <summary>
    /// Verifies that the active orderNumber in the currently selected, unfiltered
    /// workarea covers every physical record (DBOI_KEYCOUNT == recordCount with
    /// SET DELETED OFF). Restores SET DELETED before returning.
    /// </summary>
    PUBLIC STATIC METHOD HasCompleteKeyCoverage(orderNumber AS LONG, recordCount AS LONG) AS LOGIC
        IF orderNumber <= 0 .OR. recordCount < 0
            RETURN FALSE
        ENDIF
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd IS IDbIndexCapabilities VAR caps
            RETURN caps:HasCompleteOrderCoverage((INT)orderNumber, FALSE, OUT VAR _)
        ENDIF
        // NTX key counting can navigate after an unchecked GoCold. Surface a
        // pending write failure before asking the driver to count the order.
        RuntimeState.LastRddError := NULL
        IF !oRdd:GoCold()
            SqlWorkarea.ThrowRddError("Save index source", oRdd:Alias)
        ENDIF
        LOCAL savedDeleted := SetDeleted() AS LOGIC
        TRY
            SetDeleted(FALSE)
            IF (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != orderNumber
                RETURN FALSE
            ENDIF
            VAR keyCount := (USUAL)DbOrderInfo(DBOI_KEYCOUNT, "", orderNumber)
            IF IsNil(keyCount) .OR. keyCount:IsNull
                RETURN FALSE
            ENDIF
            RETURN (LONG)keyCount == recordCount
        CATCH ex AS Exception
            IF SqlErrors.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN FALSE
        FINALLY
            SetDeleted(savedDeleted)
        END TRY
END CLASS

END NAMESPACE
