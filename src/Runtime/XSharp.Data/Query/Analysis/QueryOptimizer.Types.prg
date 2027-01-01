//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Parsers
USING XSharp.Data
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL CLASS SqlOptimizableTarget
    INTERNAL TableName AS STRING
    INTERNAL CanonicalExpression AS STRING
    INTERNAL IsSimpleField AS LOGIC
    INTERNAL IsDeletedExpression AS LOGIC
    INTERNAL FieldName AS STRING
    INTERNAL BaseFieldName AS STRING
    INTERNAL ExpressionOrder AS SqlIndexTagMatch
    INTERNAL Verified AS LOGIC
    INTERNAL ExpectedPrefixWidth AS INT
END CLASS

INTERNAL CLASS SimpleComparisonInfo
    INTERNAL TableName AS STRING
    INTERNAL FieldExpression AS SqlExpressionContext
    INTERNAL FieldName AS STRING
    INTERNAL Target AS SqlOptimizableTarget
    INTERNAL InvariantExpression AS SqlExpressionContext
    INTERNAL NormalizedOperator AS XTokenType
    INTERNAL FieldOnRight AS LOGIC
END CLASS

INTERNAL ENUM SqlSeekValueStatus
    MEMBER Unsupported := 0
    MEMBER Valid := 1
    MEMBER Impossible := 2
END ENUM

END NAMESPACE
