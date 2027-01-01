//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Data
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.RDD

    /// <summary>Remove a constraint from an exclusive, detached schema replacement.</summary>
    INTERFACE IVfpSchemaIndex
        METHOD DropStagedKey(orderInfo AS DbOrderInfo) AS LOGIC
    END INTERFACE

    /// <summary>Protect a FoxPro seek including temporary order selection and restoration.</summary>
    INTERFACE IVfpOrderRead
        METHOD BeginOrderRead() AS IDisposable
        METHOD IsCurrentTag(tagName AS STRING, bagName AS STRING) AS LOGIC
    END INTERFACE

    /// <summary>Request supplied values in field order after reserving AUTOINC counters.</summary>
    INTERFACE IVfpValidatedAppend
        METHOD AppendValidatedValues(supplied AS Predicate<INT>, valueAt AS Func<INT,OBJECT>) AS LOGIC
    END INTERFACE

    /// <summary>Private edits belonging to a single local FoxPro work area.</summary>
    INTERFACE IVfpBuffering
        PROPERTY BufferMode AS INT GET
        PROPERTY BufferRecord AS INT GET
        METHOD ReadBufferView(includeEdits AS LOGIC, readRows AS Action) AS LOGIC
        METHOD FinishBufferLevel(level AS INT, rollback AS LOGIC) AS VOID
        METHOD SetBufferMode(mode AS INT) AS LOGIC
        METHOD BufferValue(position AS INT, original AS LOGIC) AS OBJECT
        METHOD FieldState(position AS INT, state AS INT) AS INT
        METHOD NextModified(record AS INT) AS INT
        METHOD RevertRows(allRows AS LOGIC) AS INT
        METHOD SubmitRows(rows AS INT, force AS LOGIC, failures AS System.Collections.Generic.List<INT>) AS LOGIC
    END INTERFACE

    INTERNAL INTERFACE IVfpAutoIncrement
        PROPERTY AutoIncError AS LOGIC GET SET
        METHOD CheckAutoIncrement(supplied AS Predicate<INT>) AS LOGIC
    END INTERFACE

    INTERNAL INTERFACE IVfpBufferedDml INHERIT IVfpBuffering
        PROPERTY OpenSequence AS INT64 GET
        PROPERTY HasCurrentLock AS LOGIC GET
        METHOD HasSiblingLock(record AS DWORD, fileLock AS LOGIC) AS LOGIC
        METHOD UnlockShared(record AS OBJECT) AS LOGIC
        METHOD PromoteLock(record AS DWORD) AS VOID
        METHOD PrepareBufferedWrite() AS LOGIC
        METHOD SkipImportRow() AS LOGIC
        METHOD AppendTransfer(source AS IRdd, info AS DbTransInfo) AS LOGIC
        METHOD AppendProvisionalRows(appendRows AS Func<IVfpBufferedDml, LOGIC>) AS LOGIC
        METHOD ReplaceRow(assignments AS Action) AS LOGIC
        METHOD VisitPendingRecords(visit AS Action<DWORD>) AS VOID
        PROPERTY HasCurrentOrder AS LOGIC GET
        METHOD ProbeIndex(seek AS Func<LOGIC>, keyMatch AS LOGIC, move AS LOGIC, hit OUT LOGIC) AS LOGIC
        METHOD KeyMatch(seek AS Func<LOGIC>) AS LOGIC
        METHOD FoxSeek(info AS DbSeekInfo) AS LOGIC
    END INTERFACE

    INTERNAL INTERFACE IVfpBufferTransaction
        METHOD BeginBufferLevel(level AS INT) AS VOID
    END INTERFACE

    INTERFACE IVfpBufferAccess
        METHOD CopyBufferSnapshot(target AS IRdd, copyRows AS Action) AS LOGIC
        METHOD ProbeIndex(seek AS Func<LOGIC>) AS LOGIC
        PROPERTY HasValidationRules AS LOGIC GET
        METHOD NextModified(record AS INT, noFire AS LOGIC) AS INT
        METHOD EvaluateBuffer(expression AS STRING, original AS LOGIC) AS OBJECT
    END INTERFACE

    /// <summary>Explicit FoxPro record-zero locks, independent of automatic append locks.</summary>
    INTERFACE IVfpHeaderLock
        PROPERTY HasExplicitHeaderLock AS LOGIC GET
        METHOD SetExplicitHeaderLock(acquire AS LOGIC) AS LOGIC
    END INTERFACE

    /// <summary>
    /// Implemented by RDD drivers that support database catalog backlinks in their table headers.
    /// </summary>
    INTERFACE IDbCatalogLink
        /// <summary>Gets or sets the fully-qualified path to the catalog this table is linked to,
        /// or an empty string when the table is free.</summary>
        PROPERTY CatalogName AS STRING GET SET

        /// <summary>Computes and writes a relative backlink path to <paramref name="cCatalogPath"/>.</summary>
        METHOD WriteRelativeBacklink(cCatalogPath AS STRING) AS VOID

        /// <summary>Clears the table header backlink so the table becomes a free table.</summary>
        METHOD ClearBacklink() AS VOID
    END INTERFACE

    /// <summary>Prepare a catalog link change and capture the exact previous header bytes.</summary>
    INTERFACE IDbCatalogLinkEdit INHERIT IDbCatalogLink
        METHOD PrepareBacklink(catalogPath AS STRING, restore OUT Action) AS Action
    END INTERFACE

    /// <summary>
    /// Runtime hook allowing higher-level SQL/expression layers to supply a compiled rule predicate evaluator.
    /// </summary>
    STATIC CLASS DbRuleEvaluation
        STATIC PROPERTY CompilePredicate AS System.Func<STRING, System.Func<OBJECT>> AUTO
    END CLASS

    /// <summary>
    /// Implemented by RDD drivers that support field/record write rules and staged write validation.
    /// </summary>
    INTERFACE IDbWriteRules
        PROPERTY RecordRuleProperties AS DatabasePropertyCollection GET SET
        PROPERTY HasWriteRules AS LOGIC GET
        METHOD AppendValues(assignments AS System.Action) AS LOGIC
        METHOD EditRecord(assignments AS System.Action) AS LOGIC
    END INTERFACE

    /// <summary>
    /// Implemented by RDD drivers that expose fast index-optimization capabilities and O(1) order coverage checks.
    /// </summary>
    INTERFACE IDbIndexCapabilities
        /// <summary>True when the driver supports binary CDX-compatible key seeking, range scanning, and NULL scans.</summary>
        PROPERTY SupportsBinaryKeyOptimization AS LOGIC GET

        /// <summary>Checks in O(1) whether the specified order covers all visible records without scanning index pages.</summary>
        METHOD HasCompleteOrderCoverage(orderNumber AS INT, allowNotDeletedFilter AS LOGIC, isNotDeletedFiltered OUT LOGIC) AS LOGIC
    END INTERFACE

    /// <summary>
    /// Implemented by cursor drivers backed by an in-memory <see cref="System.Data.DataTable"/>.
    /// </summary>
    INTERFACE IDataTableCursor
        PROPERTY DataTable AS System.Data.DataTable GET SET
    END INTERFACE

END NAMESPACE
