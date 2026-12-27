//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlKeySemantics
    INTERNAL STATIC METHOD CompareKeyValues(leftVal AS USUAL, rightVal AS USUAL) AS INT
        LOCAL leftNull := IsNil(leftVal) .OR. leftVal:IsNull AS LOGIC
        LOCAL rightNull := IsNil(rightVal) .OR. rightVal:IsNull AS LOGIC
        IF leftNull .OR. rightNull
            IF leftNull == rightNull
                RETURN 0
            ENDIF
            RETURN IIF(leftNull, -1, 1)
        ENDIF
        IF leftVal:IsString .AND. rightVal:IsString
            IF SqlEqualityValueComparer.General
                RETURN StringComparer.InvariantCultureIgnoreCase:Compare((STRING)leftVal, (STRING)rightVal)
            ELSEIF IsMachineCollation()
                RETURN String.CompareOrdinal((STRING)leftVal, (STRING)rightVal)
            ENDIF
        ENDIF
        RETURN leftVal:CompareTo(rightVal)

    INTERNAL STATIC METHOD SameIndexGroup(left AS USUAL, right AS USUAL) AS LOGIC
        RETURN CompareKeyValues(left, right) == 0 .OR. ;
            (IsMinimumDate(left) .AND. IsMinimumDate(right))

    // CDX encodes an empty date and 00010101 alike. SQL orders them separately.
    INTERNAL STATIC METHOD IsMinimumDate(key AS USUAL) AS LOGIC
        RETURN key:IsDate .AND. ((DATE)key):Value == DateTime.MinValue

    // Field representation only. Each caller still checks null handling, visibility and tag coverage.
    INTERNAL STATIC METHOD SupportsOrderedKey(field AS RddFieldInfo) AS LOGIC
        RETURN field != NULL .AND. (field:FieldType == DbFieldType.Date .OR. ;
            (field:FieldType == DbFieldType.Integer .AND. field:Length == 4) .OR. ;
            (field:FieldType == DbFieldType.Number .AND. RuntimeState.FloatDelta == 0))

    INTERNAL STATIC METHOD IsBoundLiteral(field AS RddFieldInfo, expression AS SqlExpressionContext) AS LOGIC
        VAR dateField := field:FieldType == DbFieldType.Date
        VAR literal := SqlExpressionAnalysis.IndexLiteral(expression, !dateField)
        RETURN literal != NULL .AND. literal:Token:Type == IIF(dateField, XTokenType.DATE_CONST, XTokenType.NUMERIC_CONST)

    INTERNAL STATIC METHOD TryGetFieldMetadata(tableName AS STRING, fieldName AS STRING, ;
        fieldType OUT STRING, fieldLength OUT INT) AS LOGIC
        fieldType := NULL
        fieldLength := 0
        VAR rdd := SqlWorkarea.TryGetRdd(tableName)
        IF rdd == NULL .OR. SqlSourceStability.IsMemoryVariableAlias(rdd)
            RETURN FALSE
        ENDIF
        VAR fieldPosition := rdd:FieldIndex(fieldName)
        IF fieldPosition <= 0
            RETURN FALSE
        ENDIF
        VAR fieldInfo := rdd:GetField(fieldPosition)
        IF fieldInfo == NULL .OR. fieldInfo:FieldType == DbFieldType.Unknown
            RETURN FALSE
        ENDIF
        fieldType := ((CHAR)(BYTE)fieldInfo:FieldType):ToString():ToUpperInvariant()
        fieldLength := fieldInfo:Length
        RETURN TRUE

    INTERNAL STATIC METHOD FieldType(tableName AS STRING, fieldName AS STRING) AS STRING
        IF TryGetFieldMetadata(tableName, fieldName, OUT VAR fieldType, OUT VAR _)
            RETURN fieldType
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD IsHashJoinFieldType(fieldType AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(fieldType)
            RETURN FALSE
        ENDIF
        RETURN fieldType:Equals("N", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("I", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("B", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("F", StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD IsFloatBackedSqlFieldType(fieldType AS STRING) AS LOGIC
        RETURN String.Equals(fieldType, "N", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(fieldType, "B", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(fieldType, "F", StringComparison.OrdinalIgnoreCase)

    INTERNAL STATIC METHOD SupportsEquality(fieldType AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(fieldType)
            RETURN FALSE
        ENDIF
        // FLOAT equality can use SET FLOATDELTA, which is approximate and
        // cannot be represented by a stable hash key. Keep those predicates
        // on the baseline path whenever the setting is nonzero.
        IF IsFloatBackedSqlFieldType(fieldType) .AND. RuntimeState.FloatDelta != 0
            RETURN FALSE
        ENDIF
        IF IsHashJoinFieldType(fieldType)
            RETURN TRUE
        ENDIF
        RETURN fieldType:Equals("Y", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("C", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("V", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("D", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("T", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("L", StringComparison.OrdinalIgnoreCase)

    INTERNAL STATIC METHOD IsNumeric(fieldType AS STRING) AS LOGIC
        RETURN IsHashJoinFieldType(fieldType) .OR. ;
            String.Equals(fieldType, "Y", StringComparison.OrdinalIgnoreCase)

    INTERNAL STATIC METHOD IsMachineCollation() AS LOGIC
        LOCAL foxCollation := RuntimeState.GetValue<STRING>(Set.CollateFox) AS STRING
        RETURN String.IsNullOrEmpty(foxCollation) .OR. ;
               String.Equals(foxCollation, "MACHINE", StringComparison.OrdinalIgnoreCase)

    INTERNAL STATIC METHOD IsCurrencyFloatPair(leftType AS STRING, rightType AS STRING) AS LOGIC
        RETURN (leftType == "Y" .AND. IsFloatBackedSqlFieldType(rightType)) .OR. ;
               (rightType == "Y" .AND. IsFloatBackedSqlFieldType(leftType))

    INTERNAL STATIC METHOD FieldsCompatible(leftTable AS STRING, leftField AS STRING, ;
        rightTable AS STRING, rightField AS STRING) AS LOGIC
        IF !TryGetFieldMetadata(leftTable, leftField, OUT VAR leftType, OUT VAR leftLength) .OR. ;
           !TryGetFieldMetadata(rightTable, rightField, OUT VAR rightType, OUT VAR rightLength)
            RETURN FALSE
        ENDIF
        RETURN TypesCompatible(leftType, leftLength, rightType, rightLength)

    INTERNAL STATIC METHOD TypesCompatible(leftType AS STRING, leftLength AS INT, ;
        rightType AS STRING, rightLength AS INT) AS LOGIC
        IF !SupportsEquality(leftType) .OR. !SupportsEquality(rightType)
            RETURN FALSE
        ENDIF
        IF IsNumeric(leftType) .AND. IsNumeric(rightType)
            // Currency-to-float predicate conversion can match distinct exact keys.
            RETURN !IsCurrencyFloatPair(leftType, rightType)
        ENDIF
        IF !String.Equals(leftType, rightType, StringComparison.OrdinalIgnoreCase)
            RETURN FALSE
        ENDIF
        IF leftType == "C" .OR. leftType == "V"
            IF !IsMachineCollation()
                RETURN FALSE
            ENDIF
            IF leftType == "C"
                RETURN leftLength == rightLength
            ENDIF
            // Under SET ANSI OFF, variable-length VARCHAR values use prefix
            // matching ('AB' = 'ABC'), which cannot be hashed safely.
            RETURN RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
        ENDIF
        RETURN TRUE
END CLASS

END NAMESPACE
