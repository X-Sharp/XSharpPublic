//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlTableCatalog
    INTERNAL STATIC METHOD GetLinkedCatalogPath(rdd AS IRdd) AS STRING
        IF rdd IS IDbCatalogLink VAR catalogLink
            RETURN catalogLink:CatalogName
        ENDIF
        RETURN ""

    INTERNAL STATIC METHOD WriteRelativeBacklink(rdd AS IRdd, catalogPath AS STRING) AS VOID
        IF !(rdd IS IDbCatalogLink VAR catalogLink)
            THROW Error{"Table driver does not support database catalog backlinks"}
        ENDIF
        catalogLink:WriteRelativeBacklink(catalogPath)
        IF !rdd:Flush()
            THROW Error{"Could not flush the table database backlink"}
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ClearBacklink(rdd AS IRdd) AS VOID
        IF !(rdd IS IDbCatalogLink VAR catalogLink)
            THROW Error{"Table driver does not support clearing database catalog backlinks"}
        ENDIF
        catalogLink:ClearBacklink()
        IF !rdd:Flush()
            THROW Error{"Could not flush the detached table backlink"}
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ThrowIfTargetInTransaction(commandName AS STRING, targetDbc AS DbcDatabase, ;
        tablePath AS STRING, openAlias := "" AS STRING) AS VOID
        IF DbTransactionManager.CurrentLevel <= 0
            RETURN
        ENDIF
        IF targetDbc != NULL_OBJECT
            DbTransactionManager.ThrowIfInTransaction(commandName)
        ENDIF
        IF !String.IsNullOrEmpty(openAlias)
            VAR openRdd := SqlDatabaseAdapter.MatchingArea(openAlias, tablePath)
            IF openRdd != NULL .AND. DbTransactionManager.IsRddTransactable(openRdd)
                DbTransactionManager.ThrowIfInTransaction(commandName)
            ENDIF
        ENDIF
        IF !String.IsNullOrEmpty(tablePath) .AND. DbTransactionManager.IsPathTransactable(tablePath)
            DbTransactionManager.ThrowIfInTransaction(commandName)
        ENDIF
        RETURN
END CLASS

END NAMESPACE
