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

INTERNAL CLASS SqlJoinIndexProbe
    INTERNAL CONST SampleCount := 3 AS INT
    INTERNAL CONST BroadKey := 8 AS INT
    INTERNAL Lookup AS SqlIndexLookup
    INTERNAL Order AS LONG
    INTERNAL Field AS RddFieldInfo
    INTERNAL Keys := OBJECT[]{SampleCount} AS OBJECT[]
    INTERNAL Rows AS List<LONG>[]
    INTERNAL Entries AS INT
    INTERNAL Capped AS LOGIC

    INTERNAL METHOD Measure(samples AS INT, limit AS INT, compareRows AS LOGIC) AS LOGIC
        IF compareRows
            SELF:Rows := List<LONG>[]{samples}
        ENDIF
        LOCAL matches := NULL AS List<LONG>
        LOCAL countEntry := { recNo =>
            SELF:Entries++
            IF matches != NULL .AND. SELF:Lookup:IsAllowedInnerRecord(recNo)
                matches:Add(recNo)
            ENDIF
        } AS Action<LONG>
        TRY
            FOR LOCAL n := 1 AS INT TO samples
                IF SELF:Rows != NULL
                    matches := List<LONG>{SqlKeyProbe.DuplicateLimit + 1}
                    SELF:Rows[n] := matches
                ENDIF
                VAR before := SELF:Entries
                VAR complete := SqlIndexHelper.TryCollectEqualitySeekRecNos(SELF:Keys[n], Math.Min(SqlKeyProbe.DuplicateLimit, limit - before), ;
                    countEntry, SELF:Field:Name, SELF:Field:Ordinal)
                // The inclusive walk can reach EOF on the extra entry and still report success.
                IF SELF:Entries > limit
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoinKeyEarlyStops)
                    SELF:Capped := TRUE
                    RETURN TRUE
                ELSEIF SELF:Entries - before > SqlKeyProbe.DuplicateLimit
                    SELF:Capped := TRUE
                ELSEIF !complete
                    RETURN FALSE
                ENDIF
                IF matches != NULL .AND. matches:Count < BroadKey
                    SELF:Rows := NULL
                    matches := NULL
                ENDIF
            NEXT
        CATCH failure AS Exception
            IF SqlErrors.IsFatalOrStorageException(failure)
                THROW
            ENDIF
            RETURN FALSE
        END TRY
        RETURN TRUE
END CLASS

INTERNAL STATIC CLASS SqlJoinIndexSampling
    // Sample the same outer rows for every tag. A NULL or unusable key must not look like a cheap miss.
    PRIVATE STATIC METHOD SampleJoinKeys(probes AS List<SqlJoinIndexProbe>, outerRdd AS IRdd, innerRdd AS IRdd, ;
        getOuterRecords AS Func<IList<LONG>>, prefix AS SqlSelectOuterRows) AS INT
        VAR samples := 0
        SqlWorkarea.RunIndexProbe(outerRdd, { =>
            VAR rows := getOuterRecords?:Invoke()
            VAR count := IIF(prefix != NULL, prefix:BufferedCount, IIF(rows != NULL, rows:Count, (INT)outerRdd:RecCount))
            FOREACH VAR pos IN <INT>{0, count >> 1, count - 1}
                IF pos >= count
                    EXIT
                ENDIF
                IF prefix != NULL
                    prefix:PositionRow(pos)
                ELSE
                    SqlWorkarea.GoToChecked(outerRdd, (DWORD)IIF(rows != NULL, rows[pos], pos + 1))
                ENDIF
                VAR valid := TRUE
                FOREACH VAR probe IN probes
                    VAR value := probe:Lookup:OuterKeyPlan:Value()
                    IF !SqlKeyProbe.TryNormalize(innerRdd, probe:Field, probe:Order, value, OUT VAR normalized)
                        valid := FALSE
                        EXIT
                    ENDIF
                    probe:Keys[samples + 1] := normalized
                NEXT
                IF valid
                    samples++
                ENDIF
                IF pos == count - 1
                    EXIT
                ENDIF
            NEXT
            RETURN TRUE
        })
        RETURN samples

    // Intersect the sampled duplicate runs only to estimate work. Execution always reads complete keys.
    PRIVATE STATIC METHOD PreferJoinHash(probes AS List<SqlJoinIndexProbe>, threshold AS INT) AS LOGIC
        VAR total := 0
        VAR overlap := 0
        FOR LOCAL n := 1 AS INT TO SqlJoinIndexProbe.SampleCount
            VAR common := probes[0]:Rows[n]
            VAR smallest := common:Count
            FOR LOCAL i := 1 AS INT TO probes:Count - 1
                VAR rows := probes[i]:Rows[n]
                smallest := Math.Min(smallest, rows:Count)
                common:RemoveAll({ recNo => !rows:Contains(recNo) })
            NEXT
            total += smallest
            overlap += common:Count
        NEXT
        RETURN overlap * 2 <= total .AND. total - overlap >= threshold

    INTERNAL STATIC METHOD ChooseJoinIndex(probes AS List<SqlJoinIndexProbe>, outerRdd AS IRdd, innerRdd AS IRdd, ;
        getOuterRecords AS Func<IList<LONG>>, hashThreshold AS INT, prefix AS SqlSelectOuterRows) AS SqlIndexLookup
        VAR first := probes[0]
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoinKeyTrials)
        VAR samples := SampleJoinKeys(probes, outerRdd, innerRdd, getOuterRecords, prefix)
        IF samples == 0
            RETURN first:Lookup
        ENDIF
        VAR compareRows := hashThreshold > 0 .AND. samples == SqlJoinIndexProbe.SampleCount
        IF compareRows
            // Repeated driving keys can reuse the index lookup cache.
            VAR a := SqlIndexLookup.CacheKey(first:Keys[1])
            VAR b := SqlIndexLookup.CacheKey(first:Keys[2])
            VAR c := SqlIndexLookup.CacheKey(first:Keys[3])
            compareRows := a != b .AND. b != c .AND. a != c
        ENDIF
        VAR bestCost := Int32.MaxValue
        VAR best := first
        FOREACH VAR probe IN probes
            // Keep measuring through an exact tie. Beyond it this tag cannot win.
            VAR limit := IIF(compareRows .OR. probe == first, Int32.MaxValue, Math.Min(bestCost, first:Entries >> 1))
            VAR complete := SqlWorkarea.RunIndexProbe(innerRdd, { => probe:Measure(samples, limit, compareRows) }, probe:Order)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.IndexJoinKeyEntries, probe:Entries)
            IF !complete .OR. first:Entries < SqlJoinIndexProbe.BroadKey * samples
                RETURN first:Lookup
            ENDIF
            compareRows := probe:Rows != NULL
            // Only a unique, fully measured alternative that halves the original cost can win.
            IF !probe:Capped .AND. probe:Entries * 2 <= first:Entries .AND. probe:Entries <= bestCost
                best := IIF(probe:Entries == bestCost, first, probe)
                bestCost := probe:Entries
            ENDIF
        NEXT
        IF best != first
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoinKeySwitches)
        ELSEIF compareRows
            first:Lookup:PreferHash := PreferJoinHash(probes, hashThreshold)
        ENDIF
        RETURN best:Lookup
END CLASS

END NAMESPACE
