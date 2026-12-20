//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlCorrelatedKeyProbe
    PRIVATE _plans AS IList<SqlExpressionPlan>

    INTERNAL CONSTRUCTOR(plans AS IList<SqlExpressionPlan>)
        SELF:_plans := plans
        RETURN

    INTERNAL METHOD EvaluateProbeKey(hasNullKey OUT LOGIC, stopOnNull := TRUE AS LOGIC) AS USUAL[]
        hasNullKey := FALSE
        VAR probeKey := USUAL[]{SELF:_plans:Count}
        FOR LOCAL keyIndex := 1 AS INT TO SELF:_plans:Count
            VAR value := SELF:_plans[keyIndex - 1]:Value()
            probeKey[keyIndex] := value
            IF value:IsNull
                hasNullKey := TRUE
                IF stopOnNull
                    EXIT
                ENDIF
            ENDIF
        NEXT
        RETURN probeKey

END CLASS

INTERNAL CLASS SqlCorrelatedScalarMemo
    INTERNAL CanShortcutNull AS LOGIC
    INTERNAL NullKeyValue AS USUAL
    PRIVATE _values AS Dictionary<USUAL[],USUAL>
    PRIVATE INITONLY _allowNullKeyComponents AS LOGIC
    PRIVATE _probe AS SqlCorrelatedKeyProbe

    INTERNAL CONSTRUCTOR(outerValuePlans AS IList<SqlExpressionPlan>, allowNullKeyComponents := FALSE AS LOGIC)
        SELF:_values := Dictionary<USUAL[],USUAL>{SqlEqualityKeyComparer{}}
        SELF:_allowNullKeyComponents := allowNullKeyComponents
        SELF:_probe := SqlCorrelatedKeyProbe{outerValuePlans}
        RETURN

    INTERNAL METHOD TryGetValue(probeKey OUT USUAL[], value OUT USUAL) AS LOGIC
        probeKey := SELF:_probe:EvaluateProbeKey(OUT VAR hasNull, !SELF:_allowNullKeyComponents)
        IF hasNull .AND. !SELF:_allowNullKeyComponents
            // A partial key must never be stored, even when the query runs.
            probeKey := NULL
            value := SELF:NullKeyValue
            IF !SELF:CanShortcutNull
                RETURN FALSE
            ENDIF
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarNullKeys)
            RETURN TRUE
        ENDIF
        IF !SELF:_values:TryGetValue(probeKey, OUT value)
            RETURN FALSE
        ENDIF
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCacheHits)
        RETURN TRUE

    INTERNAL METHOD StoreValue(probeKey AS USUAL[], value AS USUAL) AS VOID
        IF probeKey != NULL
            SELF:_values[probeKey] := value
        ENDIF
        RETURN
END CLASS

INTERNAL CLASS SqlCorrelatedInBucket
    INTERNAL Values AS HashSet<USUAL>
    INTERNAL HasNull AS LOGIC

    INTERNAL CONSTRUCTOR()
        SELF:Values := HashSet<USUAL>{SqlEqualityValueComparer.Instance}
        RETURN
END CLASS

INTERNAL CLASS SqlCorrelatedInEvaluator
    PRIVATE _probe AS SqlCorrelatedKeyProbe
    PRIVATE _buckets AS Dictionary<USUAL[],SqlCorrelatedInBucket>
    PRIVATE _staticBucket AS SqlCorrelatedInBucket
    PRIVATE _branches AS SqlCorrelatedInEvaluator[]

    INTERNAL CONSTRUCTOR(probe AS SqlCorrelatedKeyProbe, buckets AS Dictionary<USUAL[],SqlCorrelatedInBucket>)
        SELF:_probe := probe
        SELF:_buckets := buckets
        RETURN

    INTERNAL CONSTRUCTOR(staticBucket AS SqlCorrelatedInBucket)
        SELF:_staticBucket := staticBucket
        RETURN

    INTERNAL CONSTRUCTOR(branches AS SqlCorrelatedInEvaluator[])
        SELF:_branches := branches
        RETURN

    INTERNAL METHOD TryGetBucket(bucket OUT SqlCorrelatedInBucket) AS LOGIC
        IF SELF:_staticBucket != NULL
            bucket := SELF:_staticBucket
            RETURN TRUE
        ENDIF
        VAR probeKey := SELF:_probe:EvaluateProbeKey(OUT VAR hasNullKey)
        IF hasNullKey
            bucket := NULL
            RETURN FALSE
        ENDIF
        RETURN SELF:_buckets:TryGetValue(probeKey, OUT bucket)

    INTERNAL METHOD Evaluate(candidate AS USUAL, negated AS LOGIC) AS SqlTriState
        IF SELF:_branches != NULL
            LOCAL candidateUnknown := SqlExpressionPlan.IsUnknown(candidate) AS LOGIC
            LOCAL anyRow := FALSE AS LOGIC
            LOCAL anyNull := FALSE AS LOGIC
            FOR LOCAL i := 1 AS INT TO SELF:_branches:Length
                IF SELF:_branches[i]:TryGetBucket(OUT VAR branchBucket)
                    anyRow := TRUE
                    IF !candidateUnknown .AND. branchBucket:Values:Contains(candidate)
                        RETURN IIF(negated, SqlTriState.False, SqlTriState.True)
                    ENDIF
                    IF branchBucket:HasNull
                        anyNull := TRUE
                    ENDIF
                ENDIF
            NEXT
            IF !anyRow
                RETURN IIF(negated, SqlTriState.True, SqlTriState.False)
            ENDIF
            IF candidateUnknown .OR. anyNull
                RETURN SqlTriState.Unknown
            ENDIF
            RETURN IIF(negated, SqlTriState.True, SqlTriState.False)
        ENDIF

        IF !SELF:TryGetBucket(OUT VAR bucket)
            // A NULL correlation component or missing key means the inner query returned 0 rows.
            RETURN IIF(negated, SqlTriState.True, SqlTriState.False)
        ENDIF
        IF SqlExpressionPlan.IsUnknown(candidate)
            RETURN SqlTriState.Unknown
        ENDIF
        IF bucket:Values:Contains(candidate)
            RETURN IIF(negated, SqlTriState.False, SqlTriState.True)
        ENDIF
        IF bucket:HasNull
            RETURN SqlTriState.Unknown
        ENDIF
        RETURN IIF(negated, SqlTriState.True, SqlTriState.False)
END CLASS

INTERNAL CLASS SqlCorrelatedExistsEvaluator
    PRIVATE _keys AS HashSet<USUAL[]>
    PRIVATE _probe AS SqlCorrelatedKeyProbe
    PRIVATE _alwaysTrue AS LOGIC
    PRIVATE _branches AS SqlCorrelatedExistsEvaluator[]

    INTERNAL CONSTRUCTOR(keys AS HashSet<USUAL[]>, probe AS SqlCorrelatedKeyProbe)
        SELF:_keys := keys
        SELF:_probe := probe
        RETURN

    INTERNAL CONSTRUCTOR(alwaysTrue AS LOGIC)
        SELF:_alwaysTrue := alwaysTrue
        RETURN

    INTERNAL CONSTRUCTOR(branches AS SqlCorrelatedExistsEvaluator[])
        SELF:_branches := branches
        RETURN

    INTERNAL METHOD HasRows() AS LOGIC
        IF SELF:_alwaysTrue
            RETURN TRUE
        ENDIF
        IF SELF:_branches != NULL
            FOR LOCAL i := 1 AS INT TO SELF:_branches:Length
                IF SELF:_branches[i]:HasRows()
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE
        ENDIF
        IF SELF:_probe == NULL
            RETURN FALSE
        ENDIF
        VAR key := SELF:_probe:EvaluateProbeKey(OUT VAR hasNull)
        RETURN !hasNull .AND. SELF:_keys:Contains(key)
END CLASS

INTERNAL CLASS SqlCorrelatedScalarEvaluator
    PRIVATE _probe AS SqlCorrelatedKeyProbe
    PRIVATE _values AS Dictionary<USUAL[], USUAL>
    PRIVATE _multiRowKeys AS HashSet<USUAL[]>
    PRIVATE _defaultValue AS USUAL
    PRIVATE _alwaysProducesRow AS LOGIC
    PRIVATE _isStatic AS LOGIC
    PRIVATE _staticHasRow AS LOGIC
    PRIVATE _staticValue AS USUAL
    PRIVATE _staticMultiRow AS LOGIC
    PRIVATE _branches AS SqlCorrelatedScalarEvaluator[]
    PRIVATE _deduplicateValues AS LOGIC
    PRIVATE _padCharWidth AS INT
    INTERNAL PROPERTY IsCardinalitySafe AS LOGIC AUTO

    INTERNAL CONSTRUCTOR(probe AS SqlCorrelatedKeyProbe, values AS Dictionary<USUAL[], USUAL>, ;
        multiRowKeys AS HashSet<USUAL[]>, defaultValue AS USUAL, isCardinalitySafe AS LOGIC, ;
        alwaysProducesRow := FALSE AS LOGIC)
        SELF:_probe := probe
        SELF:_values := values
        SELF:_multiRowKeys := multiRowKeys
        SELF:_defaultValue := defaultValue
        SELF:_alwaysProducesRow := alwaysProducesRow
        SELF:IsCardinalitySafe := isCardinalitySafe
        RETURN

    INTERNAL CONSTRUCTOR(staticHasRow AS LOGIC, staticValue AS USUAL, staticMultiRow AS LOGIC)
        SELF:_isStatic := TRUE
        SELF:_staticHasRow := staticHasRow
        SELF:_staticValue := staticValue
        SELF:_staticMultiRow := staticMultiRow
        SELF:IsCardinalitySafe := !staticMultiRow
        RETURN

    INTERNAL CONSTRUCTOR(branches AS SqlCorrelatedScalarEvaluator[], deduplicateValues AS LOGIC, padCharWidth AS INT)
        SELF:_branches := branches
        SELF:_deduplicateValues := deduplicateValues
        SELF:_padCharWidth := padCharWidth
        SELF:IsCardinalitySafe := FALSE
        RETURN

    INTERNAL METHOD TryEvaluateBranch(hasRow OUT LOGIC, value OUT USUAL, isMultiRow OUT LOGIC) AS VOID
        IF SELF:_isStatic
            hasRow := SELF:_staticHasRow
            value := SELF:_staticValue
            isMultiRow := SELF:_staticMultiRow
            RETURN
        ENDIF
        VAR key := SELF:_probe:EvaluateProbeKey(OUT VAR hasNull)
        IF hasNull
            isMultiRow := FALSE
            hasRow := SELF:_alwaysProducesRow
            value := SELF:_defaultValue
            RETURN
        ENDIF
        IF SELF:_multiRowKeys != NULL .AND. SELF:_multiRowKeys:Contains(key)
            isMultiRow := TRUE
            hasRow := TRUE
            value := SELF:_defaultValue
            RETURN
        ENDIF
        isMultiRow := FALSE
        IF SELF:_values:TryGetValue(key, OUT value)
            hasRow := TRUE
            RETURN
        ENDIF
        hasRow := SELF:_alwaysProducesRow
        value := SELF:_defaultValue
        RETURN

    INTERNAL METHOD CheckCardinality() AS VOID
        IF SELF:_branches != NULL
            SELF:Evaluate()
            RETURN
        ENDIF
        IF SELF:_isStatic
            IF SELF:_staticMultiRow
                THROW Error{"Scalar subquery returned more than one record"}
            ENDIF
            RETURN
        ENDIF
        IF SELF:_multiRowKeys == NULL
            RETURN
        ENDIF
        VAR key := SELF:_probe:EvaluateProbeKey(OUT VAR hasNull)
        IF !hasNull .AND. SELF:_multiRowKeys:Contains(key)
            THROW Error{"Scalar subquery returned more than one record"}
        ENDIF
        RETURN

    INTERNAL METHOD Evaluate() AS USUAL
        IF SELF:_branches != NULL
            LOCAL hasMatch := FALSE AS LOGIC
            LOCAL matchedValue := SqlValue.NullValue AS USUAL
            FOR LOCAL i := 1 AS INT TO SELF:_branches:Length
                SELF:_branches[i]:TryEvaluateBranch(OUT VAR branchHasRow, OUT VAR branchValue, OUT VAR branchMultiRow)
                IF branchMultiRow
                    THROW Error{"Scalar subquery returned more than one record"}
                ENDIF
                IF branchHasRow
                    IF !hasMatch
                        hasMatch := TRUE
                        matchedValue := branchValue
                    ELSEIF !SELF:_deduplicateValues .OR. !SqlEqualityValueComparer.Instance:Equals(matchedValue, branchValue)
                        THROW Error{"Scalar subquery returned more than one record"}
                    ENDIF
                ENDIF
            NEXT
            IF !hasMatch
                RETURN SqlValue.NullValue
            ENDIF
            IF SELF:_padCharWidth > 0 .AND. !IsNil(matchedValue) .AND. !matchedValue:IsNull
                VAR valType := UsualType(matchedValue)
                IF valType == __UsualType.String .OR. valType == __UsualType.Memo
                    VAR text := matchedValue:ToString()
                    IF text:Length < SELF:_padCharWidth
                        matchedValue := text:PadRight(SELF:_padCharWidth)
                    ENDIF
                ENDIF
            ENDIF
            RETURN matchedValue
        ENDIF

        IF SELF:_isStatic
            IF SELF:_staticMultiRow
                THROW Error{"Scalar subquery returned more than one record"}
            ENDIF
            RETURN IIF(SELF:_staticHasRow, SELF:_staticValue, SqlValue.NullValue)
        ENDIF

        VAR key := SELF:_probe:EvaluateProbeKey(OUT VAR hasNull)
        IF hasNull
            RETURN SELF:_defaultValue
        ENDIF
        IF SELF:_multiRowKeys != NULL .AND. SELF:_multiRowKeys:Contains(key)
            THROW Error{"Scalar subquery returned more than one record"}
        ENDIF
        IF SELF:_values:TryGetValue(key, OUT VAR val)
            RETURN val
        ENDIF
        RETURN SELF:_defaultValue
END CLASS

END NAMESPACE
