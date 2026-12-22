//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL STATIC CLASS SqlErrors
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
