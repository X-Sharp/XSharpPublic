//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL SEALED CLASS SqlHashEntry INHERIT SqlJoinCount
    INTERNAL Rows AS List<LONG>

    INTERNAL METHOD Append(row AS LONG, countOnly AS LOGIC) AS VOID
        IF SELF:Matches > 0 .AND. !countOnly
            IF SELF:Rows == NULL
                SELF:Rows := List<LONG>{}
                SELF:Rows:Add(SELF:First)
            ENDIF
            SELF:Rows:Add(row)
        ENDIF
        SELF:Add(row)
        RETURN
END CLASS

// Keys are borrowed for probes and owned on insertion. First is an ordinal,
// so only Matches distinguishes an empty bucket from a match at position zero.
INTERNAL SEALED CLASS SqlHashIndex
    PRIVATE _entries := Dictionary<USUAL[],SqlHashEntry>{SqlEqualityKeyComparer{}} AS Dictionary<USUAL[],SqlHashEntry>
    INTERNAL PROPERTY Count AS INT GET SELF:_entries:Count
    INTERNAL PROPERTY Keys AS IEnumerable<USUAL[]> GET SELF:_entries:Keys

    INTERNAL METHOD Find(key AS USUAL[]) AS SqlHashEntry
        SELF:_entries:TryGetValue(key, OUT VAR entry)
        RETURN entry

    INTERNAL METHOD GetOrAdd(key AS USUAL[], added OUT LOGIC) AS SqlHashEntry
        added := !SELF:_entries:TryGetValue(key, OUT VAR entry)
        IF added
            entry := SqlHashEntry{}
            SELF:_entries:Add(key, entry)
        ENDIF
        RETURN entry

    INTERNAL METHOD IntersectKeys(later AS SqlHashIndex) AS VOID
        VAR common := Dictionary<USUAL[],SqlHashEntry>{later:Count, SELF:_entries:Comparer}
        FOREACH VAR key IN later:Keys
            IF SELF:_entries:TryGetValue(key, OUT VAR entry)
                common:Add(key, entry)
            ENDIF
        NEXT
        SELF:_entries := common
        RETURN
END CLASS
END NAMESPACE
