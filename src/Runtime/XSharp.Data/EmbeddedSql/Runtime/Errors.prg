//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Query

// VFP error numbers reported through Error:SubCode.
INTERNAL ENUM SqlErrorCode AS DWORD
    MEMBER FileNotFound := 1
    MEMBER DataTypeMismatch := 9
    MEMBER SyntaxError := 10
    MEMBER InvalidFunctionArgument := 11
    MEMBER VariableNotFound := 12
    MEMBER AliasNotFound := 13
    MEMBER InvalidLargeFieldOperation := 34
    MEMBER InvalidPhrase := 36
    MEMBER NumericOverflow := 39
    MEMBER InvalidFieldDefinition := 47
    MEMBER PowerDomain := 78
    MEMBER TooFewInsertValues := 94
    MEMBER OperatorOperandMismatch := 107
    MEMBER TableReadOnly := 111
    MEMBER RecordInUse := 130
    MEMBER TooFewArguments := 1229
    MEMBER TooManyArguments := 1230
    MEMBER MissingClosingParenthesis := 1300
    MEMBER DivisionByZero := 1307
    MEMBER FieldReferencedByIndex := 1531
    MEMBER UnsupportedConversion := 1532
    MEMBER RelationshipDependency := 1577
    MEMBER DatabaseTableRequired := 1580
    MEMBER FieldDoesNotAcceptNull := 1581
    MEMBER FieldRuleViolation := 1582
    MEMBER RecordRuleViolation := 1583
    MEMBER FileAccessDenied := 1705
    MEMBER InvalidFieldWidthOrDecimals := 1713
    MEMBER InvalidCorrelation := 1801
    MEMBER InvalidHavingClause := 1803
    MEMBER ColumnNotFound := 1806
    MEMBER InvalidGroupByClause := 1807
    MEMBER InvalidOrderByClause := 1808
    MEMBER NonNumericAggregate := 1811
    MEMBER InvalidSubquery := 1825
    MEMBER InvalidWhereClause := 1833
    MEMBER GroupByAggregate := 1846
    MEMBER IncompatibleUnion := 1851
    MEMBER MultipleScalarRows := 1860
    MEMBER InvalidReferencedKey := 1882
    MEMBER MultiplePrimaryKeys := 1883
    MEMBER IndexUniquenessViolation := 1884
    MEMBER TagNameTooLong := 1888
    MEMBER CannotDetermineColumnType := 1890
    MEMBER StringTooLong := 1903
    MEMBER InvalidStrFormat := 1908
    MEMBER CurrencyOutOfRange := 1988
    MEMBER FieldReadOnly := 2088
    MEMBER InsertSelectColumnCountMismatch := 2119
    MEMBER CastDoesNotAcceptNull := 2159
END ENUM

// A scalar result that cannot form a column fails before UPDATE starts writing.
INTERNAL SEALED CLASS SqlProjectionError INHERIT Error
    INTERNAL CONSTRUCTOR()
        SUPER("Data type mismatch")
        SELF:SubCode := (DWORD)SqlErrorCode.DataTypeMismatch
        RETURN
END CLASS

INTERNAL STATIC CLASS SqlErrors
    INTERNAL STATIC METHOD Create(code AS SqlErrorCode, message AS STRING) AS Error
        RETURN Error{message} { SubCode := (DWORD)code }

    INTERNAL STATIC METHOD SingleColumnRequired(kind AS STRING) AS Error
        RETURN Create(SqlErrorCode.InvalidSubquery, kind + " subquery must return exactly one column")

    INTERNAL STATIC METHOD MultipleScalarRows() AS Error
        RETURN Create(SqlErrorCode.MultipleScalarRows, "Scalar subquery returned more than one record")

    INTERNAL STATIC METHOD IsFatalOrStorageException(ex AS Exception) AS LOGIC
        IF ex == NULL
            RETURN FALSE
        ENDIF
        IF ex IS AggregateException VAR failures
            FOREACH VAR failure IN failures:InnerExceptions
                IF IsFatalOrStorageException(failure)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN ex IS RddError .OR. ex IS System.IO.IOException .OR. ;
               ex IS UnauthorizedAccessException .OR. ex IS OutOfMemoryException .OR. ;
               ex IS StackOverflowException .OR. ex IS System.Threading.ThreadAbortException
END CLASS

END NAMESPACE
