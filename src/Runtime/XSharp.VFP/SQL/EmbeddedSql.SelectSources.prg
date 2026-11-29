//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic

BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlSelectSourceSet
    INTERNAL TableNames AS ARRAY
    PRIVATE _originalAreas AS ARRAY

    INTERNAL CONSTRUCTOR(tableNames AS ARRAY, originalAreas AS ARRAY)
        SELF:TableNames := tableNames
        SELF:_originalAreas := originalAreas
        RETURN

    // This method is deliberately called only after successful execution.
    // SELECT currently keeps newly opened sources open when execution fails.
    INTERNAL METHOD CloseNewlyOpenedSources() AS VOID
        FOR LOCAL i := 1 AS DWORD TO ALen(SELF:TableNames)
            IF !SELF:_originalAreas[i]
                (SELF:TableNames[i])->DbCloseArea()
            ENDIF
        NEXT
        RETURN
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD PrepareSelectSources(tableList AS IList<STRING>) AS SqlSelectSourceSet
        LOCAL tableNames AS ARRAY
        LOCAL originalAreas AS ARRAY
        tableNames := {}
        originalAreas := {}

        FOREACH VAR tableName IN tableList
            // Selecting an already open source is observable. Keep the same
            // source order and selection side effects as the original loop.
            LOCAL wasAlreadyOpen := DbSelectArea(tableName) AS LOGIC
            AAdd(originalAreas, wasAlreadyOpen)

            IF !wasAlreadyOpen .AND. !OpenArea(tableName)
                THROW Error{"Could not open table: " + tableName}
            ENDIF

            AAdd(tableNames, tableName)
        NEXT

        RETURN SqlSelectSourceSet{tableNames, originalAreas}
END CLASS

END NAMESPACE
