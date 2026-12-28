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

INTERNAL STATIC CLASS SqlKeyBinding
    INTERNAL STATIC METHOD IsStableSource(table AS STRING) AS LOGIC
        VAR rdd := SqlWorkarea.TryGetRdd(table)
        RETURN SqlSourceStability.HasStableFields(rdd) .AND. SqlSourceStability.IsStableFieldSource(rdd, FALSE)

    // Only the hash key may omit a comparison. The predicate still checks every candidate.
    INTERNAL STATIC METHOD PrepareHashKeys(keys REF List<SqlEqualityKeyFieldPair>, requireComplete := FALSE AS LOGIC) AS LOGIC
        VAR original := keys
        FOR VAR i := keys:Count - 1 DOWNTO 0
            VAR pair := keys[i]
            IF pair:Compatible
                LOOP
            ENDIF
            IF requireComplete .OR. keys:Count == 1 .OR. !IsStableSource(pair:OuterTable) .OR. !IsStableSource(pair:InnerTable)
                RETURN FALSE
            ENDIF
            VAR left := SqlKeySemantics.FieldType(pair:OuterTable, pair:OuterField:Name)
            VAR right := SqlKeySemantics.FieldType(pair:InnerTable, pair:InnerField:Name)
            VAR textPair := left == right .AND. (left == "C" .OR. left == "V")
            IF !textPair .AND. !(SqlKeySemantics.IsNumeric(left) .AND. SqlKeySemantics.IsNumeric(right) .AND. !SqlKeySemantics.IsCurrencyFloatPair(left, right))
                RETURN FALSE
            ENDIF
            IF keys == original
                // The original list can still be needed for an index fallback.
                keys := List<SqlEqualityKeyFieldPair>{original}
            ENDIF
            keys:RemoveAt(i)
        NEXT
        RETURN keys:Count > 0

    // Collect all usable keys even if a residual prevents first-match compaction.
    INTERNAL STATIC METHOD Collect(expression AS SqlExpressionContext, scope AS SqlAliasScope, ;
        leftTables AS IList<STRING>, rightTables AS IList<STRING>, keys AS IList<SqlEqualityKeyFieldPair>) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLogicExpressionContext VAR logicExpr .AND. logicExpr:Op:Type == XTokenType.AND
            VAR leftOnly := Collect(logicExpr:Left, scope, leftTables, rightTables, keys)
            RETURN Collect(logicExpr:Right, scope, leftTables, rightTables, keys) .AND. leftOnly
        ENDIF
        IF SqlEqualityKeyFieldPair.TryGetFields(expression, OUT VAR leftField, OUT VAR rightField, OUT VAR extended) .AND. ;
           scope:TryResolveField(leftField, OUT VAR leftTable, OUT VAR leftDepth, FALSE) .AND. leftDepth == 0 .AND. ;
           scope:TryResolveField(rightField, OUT VAR rightTable, OUT VAR rightDepth, FALSE) .AND. rightDepth == 0
            // Keep the original qualified path for drivers that can observe extra reads.
            IF (extended .OR. String.IsNullOrEmpty(leftField:Table) .OR. String.IsNullOrEmpty(rightField:Table)) .AND. ;
               (!IsStableSource(leftTable) .OR. !IsStableSource(rightTable))
                RETURN FALSE
            ENDIF
            IF SqlSourceBinding.ContainsName(leftTables, leftTable) .AND. SqlSourceBinding.ContainsName(rightTables, rightTable)
                keys:Add(SqlEqualityKeyFieldPair{leftField, rightField, leftTable, rightTable})
                RETURN TRUE
            ELSEIF SqlSourceBinding.ContainsName(rightTables, leftTable) .AND. SqlSourceBinding.ContainsName(leftTables, rightTable)
                keys:Add(SqlEqualityKeyFieldPair{rightField, leftField, rightTable, leftTable})
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN FALSE
END CLASS

END NAMESPACE
