//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

BEGIN NAMESPACE XSharp.RDD

INTERNAL SEALED CLASS DBVMemo INHERIT FlexMemo
    CONSTRUCTOR(oRDD AS DBF)
        SUPER(oRDD)

    PROTECTED OVERRIDE METHOD MemoExtension(fileName AS STRING) AS STRING
        RETURN DBV_MEMOEXT
END CLASS

END NAMESPACE
