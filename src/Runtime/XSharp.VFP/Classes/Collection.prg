//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//


USING System
USING System.Linq
USING System.Collections
USING System.Collections.Generic
USING System.Text

BEGIN NAMESPACE XSharp.VFP

    CLASS Collection INHERIT VFP.Abstract IMPLEMENTS  IEnumerable
        // The items and their keys, in the order of the collection (the order of Add(), or Before/After).
        // aKeys is NULL for a collection without keys. Like in VFP, the first Add() decides whether the
        // collection uses keys; after Remove(-1) the collection is empty and can be used either way again.
        PRIVATE aItems := List<OBJECT>{} AS List<OBJECT>
        PRIVATE aKeys  AS List<STRING>
        PRIVATE nKeySort := CollectionSort.IndexAscending AS CollectionSort
        PROPERTY KeySort AS LONG
            GET
                RETURN nKeySort
            END GET
            SET
                IF VALUE >= 0 .AND. VALUE <= 3
                    nKeySort := (CollectionSort) VALUE
                ELSE
                    THROW Exception{__VfpStr(VFPErrors.VFP_COLLECTION_INVALIDKEYSORT)}
                ENDIF

            END SET
        END PROPERTY


        CONSTRUCTOR()
            SUPER()

        PROTECTED OVERRIDE METHOD _InitProperties() AS VOID
            SUPER:_InitProperties()
            RETURN

        [Obsolete("Use Add() instead")] ;
        METHOD AddObject(oValue AS OBJECT, cKey := "" AS STRING, oBefore := NIL AS USUAL, oAfter:= NIL AS USUAL) AS LOGIC
            RETURN SELF:Add(oValue, cKey, oBefore, oAfter)

        /// <summary>Add an item, optionally with a key, at the end or before/after an item (an index or a key).</summary>
        METHOD Add(oValue AS OBJECT, cKey := "" AS STRING, oBefore := NIL AS USUAL, oAfter:= NIL AS USUAL) AS LOGIC
            LOCAL nPos AS LONG
            LOCAL lHasKey := ! String.IsNullOrEmpty(cKey) AS LOGIC
            IF aItems:Count == 0
                aKeys := IIF(lHasKey, List<STRING>{}, NULL)
            ELSEIF aKeys != NULL
                IF ! lHasKey
                    THROW Exception{__VfpStr(VFPErrors.VFP_COLLECTION_MISSING_KEY)}
                ENDIF
            ELSEIF lHasKey
                THROW Exception{__VfpStr(VFPErrors.VFP_COLLECTION_NO_KEY_ALLOWED)}
            ENDIF
            IF lHasKey .AND. aKeys:Contains(cKey)
                THROW Exception{__VfpStr(VFPErrors.VFP_COLLECTION_DUPLICATE_KEY, cKey)}
            ENDIF
            DO CASE
            CASE IsNil(oBefore) .AND. IsNil(oAfter)
                nPos := aItems:Count
            CASE IsNil(oAfter)
                nPos := SELF:_FindPosition(oBefore, "Before") - 1
            CASE IsNil(oBefore)
                nPos := SELF:_FindPosition(oAfter, "After")
            OTHERWISE
                THROW Exception{__VfpStr(VFPErrors.VFP_COLLECTION_INVALID_BEFORE_AFTER)}
            END CASE
            aItems:Insert(nPos, oValue)
            IF aKeys != NULL
                aKeys:Insert(nPos, cKey)
            ENDIF
            RETURN TRUE
        END METHOD

        PROPERTY Count AS LONG GET aItems:Count

        /// <summary>The item at a position (1 based, in the order of the collection) or with a key.</summary>
        METHOD Item(oKey AS USUAL) AS OBJECT
            RETURN aItems[SELF:_FindPosition(oKey, "Item") - 1]

        /// <summary>Remove the item at a position or with a key; Remove(-1) removes all items.</summary>
        METHOD Remove(oKey AS USUAL) AS LOGIC
            IF IsNumeric(oKey) .AND. (LONG) oKey == -1
                aItems:Clear()
                aKeys := NULL
                RETURN TRUE
            ENDIF
            VAR nPos := SELF:_FindPosition(oKey, "Remove") - 1
            aItems:RemoveAt(nPos)
            IF aKeys != NULL
                aKeys:RemoveAt(nPos)
            ENDIF
            RETURN TRUE

        /// <summary>GetKey(nIndex) returns the key of the item at that position ("" when there is none);
        /// GetKey(cKey) returns the position of the item with that key (0 when there is none).</summary>
        PUBLIC METHOD GetKey(uKey AS USUAL) AS OBJECT
            IF IsNumeric(uKey)
                VAR nPos := (LONG) uKey
                IF aKeys != NULL .AND. nPos >= 1 .AND. nPos <= aKeys:Count
                    RETURN aKeys[nPos - 1]
                ENDIF
                RETURN ""
            ELSEIF IsString(uKey)
                IF aKeys != NULL
                    RETURN aKeys:IndexOf((STRING) uKey) + 1
                ENDIF
                RETURN 0
            ENDIF
            THROW Exception{__VfpStr(VFPErrors.VFP_COLLECTION_INCORRECT_KEYTYPE)}

        /// The 1 based position of an index or a key, or an error when it does not match an item.
        PRIVATE METHOD _FindPosition(oKey AS USUAL, cWhat AS STRING) AS LONG
            LOCAL nPos AS LONG
            IF IsNumeric(oKey)
                nPos := (LONG) oKey
            ELSEIF IsString(oKey)
                IF aKeys == NULL
                    THROW Exception{__VfpStr(VFPErrors.VFP_COLLECTION_NOT_INDEXED_BY_KEY)}
                ENDIF
                nPos := aKeys:IndexOf((STRING) oKey) + 1     // case sensitive, like VFP
            ELSE
                THROW Exception{__VfpStr(VFPErrors.VFP_COLLECTION_INCORRECT_KEYTYPE)}
            ENDIF
            IF nPos < 1 .OR. nPos > aItems:Count
                THROW Exception{__VfpStr(VFPErrors.VFP_COLLECTION_MEMBER_NOT_FOUND, cWhat, oKey)}
            ENDIF
            RETURN nPos

        /// FOR EACH follows KeySort: 0 the order of the collection, 1 the reverse order,
        /// 2 ascending keys, 3 descending keys (without keys: the order of the collection and its reverse).
        PUBLIC METHOD IEnumerable.GetEnumerator() AS IEnumerator
            LOCAL aOrder AS List<LONG>
            aOrder := Enumerable.Range(0, aItems:Count):ToList()
            IF aKeys != NULL .AND. nKeySort >= CollectionSort.KeyAscending
                aOrder:Sort( { x AS LONG, y AS LONG => String.CompareOrdinal(aKeys[x], aKeys[y]) } )
            ENDIF
            IF nKeySort == CollectionSort.IndexDescending .OR. nKeySort == CollectionSort.KeyDescending
                aOrder:Reverse()
            ENDIF
            VAR aResult := List<OBJECT>{aItems:Count}
            FOREACH VAR nPos IN aOrder
                aResult:Add(aItems[nPos])
            NEXT
            RETURN aResult:GetEnumerator()

    INTERNAL ENUM CollectionSort
        MEMBER IndexAscending := 0
        MEMBER IndexDescending := 1
        MEMBER KeyAscending := 2
        MEMBER KeyDescending := 3
    END ENUM


    END CLASS
END NAMESPACE
