//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

// Extension methods to the FileStream class that capture exceptions and return "smart" values so the calling code
// does not have to set exception handlers and looks cleaner

USING System
USING System.Collections.Generic
USING System.Text
USING System.IO
USING System.Diagnostics
USING System.Runtime.CompilerServices

BEGIN NAMESPACE XSharp
    STATIC CLASS FileStreamExensions

        /// <include file="XSharp.Core.Docs.xml" path="doc/FileStreamExensions.SafeReadAt/*" />
        STATIC METHOD SafeReadAt(SELF oStream AS FileStream, pos AS INT64, buffer AS BYTE[], length AS LONG) AS LOGIC
            Debug.Assert(pos >= 0)
            IF pos < 0
                RETURN FALSE
            ENDIF
            Debug.Assert(length >= 0)
            IF length < 0
                RETURN FALSE
            ENDIF
            oStream:Position := pos
            RETURN oStream:SafeRead(buffer, length)


        /// <include file="XSharp.Core.Docs.xml" path="doc/FileStreamExensions.SafeRead/*" />
        STATIC METHOD SafeRead(SELF oStream AS FileStream, buffer AS BYTE[], length AS LONG) AS LOGIC
            RETURN TryRead(oStream, buffer, length, OUT VAR count) .AND. count == length

        /// <include file="XSharp.Core.Docs.xml" path="doc/FileStreamExensions.SafeRead_2/*" />
        STATIC METHOD SafeRead(SELF oStream AS FileStream, buffer AS BYTE[], length AS LONG, lread OUT LONG) AS LOGIC
            RETURN TryRead(oStream, buffer, length, OUT lread)

        INTERNAL STATIC METHOD TryRead(oStream AS Stream, buffer AS BYTE[], length AS LONG, lread OUT LONG) AS LOGIC
            lread := -1
            IF length < 0
                RETURN FALSE
            ENDIF
            TRY
                lread := oStream:Read(buffer, 0, length)
                RETURN lread >= 0
            CATCH failure AS Exception
                RETURN Failed(oStream, failure)
            END TRY


        /// <include file="XSharp.Core.Docs.xml" path="doc/FileStreamExensions.SafeWriteAt/*" />
        STATIC METHOD SafeWriteAt(SELF oStream AS FileStream, pos AS INT64, buffer AS BYTE[], length AS LONG) AS LOGIC
            Debug.Assert(pos >= 0)
            IF pos < 0
                RETURN FALSE
            ENDIF
            Debug.Assert(length >= 0)
            IF length < 0
                RETURN FALSE
            ENDIF
            oStream:Position := pos
            var ok := oStream:SafeWrite(buffer, length)
            return ok


        /// <include file="XSharp.Core.Docs.xml" path="doc/FileStreamExensions.SafeWrite/*" />
        STATIC METHOD SafeWrite(SELF oStream AS FileStream, buffer AS BYTE[], length AS LONG) AS LOGIC
            RETURN TryWrite(oStream, buffer, length)

        INTERNAL STATIC METHOD TryWrite(oStream AS Stream, buffer AS BYTE[], length AS LONG) AS LOGIC
            TRY
                oStream:Write(buffer, 0, length)
                RETURN TRUE
            CATCH failure AS Exception
                RETURN Failed(oStream, failure)
            END TRY

        /// <include file="XSharp.Core.Docs.xml" path="doc/FileStreamExensions.SafeWriteByte/*" />
        STATIC METHOD SafeWriteByte(SELF oStream AS FileStream, b AS BYTE) AS LOGIC
            RETURN TryWriteByte(oStream, b)

        INTERNAL STATIC METHOD TryWriteByte(oStream AS Stream, b AS BYTE) AS LOGIC
            TRY
                oStream:WriteByte(b)
                RETURN TRUE
            CATCH failure AS Exception
                RETURN Failed(oStream, failure)
            END TRY

         /// <include file="XSharp.Core.Docs.xml" path="doc/FileStreamExensions.SafeSetPos/*" />
        STATIC METHOD SafeSetPos(SELF oStream AS FileStream, offset AS INT64) AS LOGIC
            RETURN TrySetPos(oStream, offset)

        INTERNAL STATIC METHOD TrySetPos(oStream AS Stream, offset AS INT64) AS LOGIC
            IF offset < 0
                RETURN FALSE
            ENDIF
            TRY
                oStream:Position := offset
                RETURN TRUE
            CATCH failure AS Exception
                RETURN Failed(oStream, failure)
            END TRY

        /// <include file="XSharp.Core.Docs.xml" path="doc/FileStreamExensions.SafeLock/*" />
        STATIC METHOD SafeLock(SELF oStream AS FileStream, offset AS INT64, length AS INT64) AS LOGIC
           LOCAL result AS LOGIC
            TRY
                Debug.Assert(offset >= 0)
                IF offset < 0
                    RETURN FALSE
                ENDIF
                Debug.Assert(length > 0)
                IF length <= 0
                    RETURN FALSE
                ENDIF
                oStream:Lock(offset, length)
                result := TRUE
            CATCH
                result := FALSE
            END TRY
            RETURN result

         /// <include file="XSharp.Core.Docs.xml" path="doc/FileStreamExensions.SafeUnlock/*" />
         STATIC METHOD SafeUnlock(SELF oStream AS FileStream, offset AS INT64, length AS INT64) AS LOGIC
           LOCAL result AS LOGIC
            TRY
                Debug.Assert(offset >= 0)
                IF offset < 0
                    RETURN FALSE
                ENDIF
                Debug.Assert(length > 0)
                IF length <= 0
                    RETURN FALSE
                ENDIF
                oStream:Unlock(offset, length)
                result := TRUE
            CATCH
                result := FALSE
            END TRY
            RETURN result

        /// <include file="XSharp.Core.Docs.xml" path="doc/FileStreamExensions.SafeSetLength/*" />
        STATIC METHOD SafeSetLength(SELF oStream AS FileStream, length AS INT64) AS LOGIC
            RETURN TrySetLength(oStream, length)

        INTERNAL STATIC METHOD TrySetLength(oStream AS Stream, length AS INT64) AS LOGIC
            IF length < 0
                RETURN FALSE
            ENDIF
            TRY
                oStream:SetLength(length)
                RETURN TRUE
            CATCH failure AS Exception
                RETURN Failed(oStream, failure)
            END TRY

        PRIVATE STATIC METHOD Failed(stream AS Stream, failure AS Exception) AS LOGIC
            // Persist already recorded the underlying file error before wrapping it.
            IF stream IS XSharp.IO.DbStream .AND. (failure:InnerException == NULL .OR. failure:InnerException != FException())
                XSharp.IO.File.SetErrorState(failure)
            ENDIF
            RETURN FALSE
    END CLASS
END NAMESPACE
