//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections
USING System.Collections.Generic
USING System.Diagnostics
USING System.Globalization
USING System.IO
USING System.Reflection
USING System.Text
USING System.Threading
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING STATIC XSharp.Conversions
BEGIN NAMESPACE XSharp.RDD.CDX

    INTERNAL DELEGATE CompareFunc(aLHS AS BYTE[], aRHS AS BYTE[], nLength AS LONG, recnoLHS AS DWORD, recnoRHS AS DWORD) AS LONG


    [DebuggerDisplay("Tag: {OrderName}, Key: {Expression}, For: {Condition}")];
    INTERNAL SEALED PARTIAL CLASS CdxTag
        #region constants
        PRIVATE CONST MAX_KEY_LEN       := 240  AS WORD
        // A nonblank value survives trimming. The extra byte exposes unbounded results.
        PRIVATE STATIC INITONLY MemoSample := String{c'~', MAX_KEY_LEN + 1} AS STRING
        #endregion
        #region fields
        PRIVATE _Encoding AS Encoding
        PRIVATE _Hot AS LOGIC
        PRIVATE _Conditional  AS LOGIC
        PRIVATE _Descending   AS LOGIC
        INTERNAL PROPERTY Candidate AS LOGIC AUTO
        INTERNAL PROPERTY MemoKey AS LOGIC AUTO
        PRIVATE _Unique       AS LOGIC
        PRIVATE _Custom       AS LOGIC
        /// <include file="XSharp.RDD.Docs.xml" path="doc/CdxTag._SingleField/*" />
        PRIVATE _SingleField  AS LONG
        PRIVATE _typedFieldKey AS DbFieldType
        /// <include file="XSharp.RDD.Docs.xml" path="doc/CdxTag._SourceIndex/*" />
        PRIVATE _SourceIndex  AS LONG
        PRIVATE _KeyCodeBlock AS ICodeblock
        PRIVATE _ForCodeBlock AS ICodeblock
        PRIVATE _KeyExpr      AS STRING
        PRIVATE _ForExpr      AS STRING
        PRIVATE _currentvalue AS RddKeyData
        PRIVATE _newvalue     AS RddKeyData
        /// <include file="XSharp.RDD.Docs.xml" path="doc/CdxTag._NullableKey/*" />
        PRIVATE _NullableKey   AS LOGIC
        /// <include file="XSharp.RDD.Docs.xml" path="doc/CdxTag._indexedFields/*" />
        PRIVATE _indexedFields AS IList<INT>
        PRIVATE _newKeyLen     AS LONG
        PRIVATE _KeyExprType   AS LONG
        PRIVATE _keySize       AS WORD      // Key size. May include an extra byte for nullable keys
        PRIVATE _rootPage      AS DWORD
        PRIVATE _ordCondInfo   AS DbOrderCondInfo
        PRIVATE _keyBuffer     AS BYTE[]
        INTERNAL _orderName    AS STRING
        INTERNAL _Ansi         AS LOGIC
        // Scopes
        PRIVATE DIM _Scopes[2] AS ScopeInfo
        PRIVATE _scopeEmpty    AS LOGIC
        // siblings
        PRIVATE _oRdd   AS DBFCDX
        PRIVATE _Header AS CdxTagHeader

        PRIVATE _stack          AS CdxPageStack
        INTERNAL __Compare       AS CompareFunc

        PRIVATE _bag            AS CdxOrderBag
        PRIVATE getKeyValue     AS ValueBlock       // Delegate to calculate the key
        PRIVATE _Collation      AS VfpCollation
        PRIVATE _Valid          AS LOGIC
        PRIVATE _explicitCustom AS LOGIC
        INTERNAL aClear         AS BYTE[]

#endregion



#region Properties
        INTERNAL PROPERTY Binary            AS LOGIC AUTO
        INTERNAL PROPERTY IsOpen            AS LOGIC AUTO
        INTERNAL PROPERTY Collation         AS VfpCollation GET _Collation
        INTERNAL PROPERTY Expression        AS STRING GET _KeyExpr
        INTERNAL PROPERTY Encoding          AS Encoding GET _Encoding
        INTERNAL PROPERTY RDD               AS DBFCDX GET _oRdd
        INTERNAL PROPERTY Condition         AS STRING GET _ForExpr
        INTERNAL PROPERTY OrderName         AS STRING GET _orderName
        INTERNAL PROPERTY Shared 	        AS LOGIC GET _bag:Shared
        INTERNAL PROPERTY _RecNo 	        AS DWORD GET _oRdd:RecNo
        INTERNAL PROPERTY FileName 	        AS STRING GET _bag:FullPath
        INTERNAL PROPERTY OrderBag          AS CdxOrderBag GET SELF:_bag
        INTERNAL PROPERTY Page              AS DWORD AUTO
        INTERNAL PROPERTY Descending        AS LOGIC GET _Descending SET _Descending := value
        INTERNAL PROPERTY IsConditional     AS LOGIC GET Options:HasFlag(CdxOptions.HasFor)
        INTERNAL PROPERTY IsHot             AS LOGIC GET _Hot
        INTERNAL PROPERTY Header            AS CdxTagHeader GET _Header
        INTERNAL PROPERTY KeyType        	AS INT GET SELF:_KeyExprType
        INTERNAL PROPERTY KeyCodeBlock      AS ICodeblock GET _KeyCodeBlock
        INTERNAL PROPERTY KeyLength         AS WORD GET SELF:_keySize
        INTERNAL PROPERTY Partial        	AS LOGIC GET SELF:Custom
        INTERNAL PROPERTY Conditional       AS LOGIC GET SELF:_Conditional
        INTERNAL PROPERTY Custom         	AS LOGIC GET SELF:_Custom
        INTERNAL PROPERTY Unique         	AS LOGIC GET SELF:_Unique
        INTERNAL PROPERTY Signature      	AS BYTE AUTO
        INTERNAL PROPERTY Options        	AS CdxOptions AUTO
        INTERNAL PROPERTY LockOffSet     	AS LONG AUTO
        INTERNAL PROPERTY CurrentStack      AS CdxStackEntry GET  SELF:_stack:Top
        INTERNAL PROPERTY Stack             AS CdxPageStack GET _stack

        // Scopes
        INTERNAL PROPERTY HasTopScope       AS LOGIC    GET _Scopes[SELF:TopScopeNo]:IsSet
        INTERNAL PROPERTY TopScope          AS OBJECT   GET _Scopes[SELF:TopScopeNo]:Value
        INTERNAL PROPERTY HasBottomScope    AS LOGIC    GET _Scopes[SELF:BottomScopeNo]:IsSet
        INTERNAL PROPERTY BottomScope       AS OBJECT   GET _Scopes[SELF:BottomScopeNo]:Value
        INTERNAL PROPERTY HasScope          AS LOGIC    GET _Scopes[0]:IsSet .OR. _Scopes[1]:IsSet
        PRIVATE  PROPERTY TopScopeNo        AS LONG     GET IIF(SELF:Descending, BOTTOMSCOPE, TOPSCOPE)
        PRIVATE  PROPERTY BottomScopeNo     AS LONG     GET IIF(SELF:Descending, TOPSCOPE, BOTTOMSCOPE)

#endregion


        PRIVATE METHOD _InitFields(oBag AS CdxOrderBag) AS VOID
			SELF:_keyBuffer     := BYTE[]{8}
            SELF:_bag           := oBag
            SELF:_oRdd          := oBag:_oRdd
            SELF:_stack         := CdxPageStack{SELF}
            SELF:_Encoding      := _oRdd:_Encoding

            SELF:_SingleField   := -1
            SELF:_currentvalue := RddKeyData{MAX_KEY_LEN}
            SELF:_newvalue     := RddKeyData{MAX_KEY_LEN}


        // Constructor for Creation of tags
        INTERNAL CONSTRUCTOR (oBag AS CdxOrderBag)
            SUPER()
            SELF:_InitFields(oBag)



        // Constructor for Opening of tags
        INTERNAL CONSTRUCTOR (oBag AS CdxOrderBag, nPage AS DWORD, cName AS STRING, candidate := FALSE AS LOGIC, explicitCustom := FALSE AS LOGIC)
            SUPER()
            SELF:_InitFields(oBag)
            SELF:_orderName := cName
            SELF:Candidate := candidate
            SELF:_explicitCustom := explicitCustom
            SELF:Page := nPage
            SELF:_Header := CdxTagHeader{oBag, nPage,SELF:OrderName, SELF}
            SELF:_bag:SetPage(SELF:_Header)
            SELF:IsOpen := SELF:Open()


         INTERNAL METHOD ReadHeader AS VOID
            SELF:_Header:Read()
            SELF:_keySize       := SELF:_Header:KeySize
            SELF:Options        := SELF:_Header:Options
            SELF:Signature      := SELF:_Header:Signature
            SELF:_Descending    := SELF:_Header:Descending
            SELF:_rootPage      := SELF:_Header:RootPage
            SELF:_KeyExpr       := SELF:_Header:KeyExpression
            SELF:_ForExpr       := SELF:_Header:ForExpression
            SELF:_Unique        := SELF:Options:HasFlag(CdxOptions.Unique)
            // Both legacy custom tags and VFP candidate tags use this bit (0x04).
            // DBFVFP treats structural 0x04 tags as Candidate; non-VFP drivers keep Custom semantics.
            SELF:Candidate      := SELF:Options:HasFlag(CdxOptions.Custom) .AND. !SELF:_explicitCustom .AND. ;
                (SELF:Candidate .OR. SELF:_oRdd:TreatsCustomTagFlagAsCandidate(SELF:_orderName, SELF:OrderBag:Structural))
            SELF:_Custom        := SELF:Options:HasFlag(CdxOptions.Custom) .AND. !SELF:Candidate
            SELF:_Conditional   := SELF:Options:HasFlag(CdxOptions.HasFor)
            SELF:_NullableKey   := SELF:Options:HasFlag(CdxOptions.VFP_Nullable)
            RETURN


        INTERNAL METHOD Open() AS LOGIC
            SELF:_oRdd:GoTo(1)
            SELF:_Hot := FALSE
            SELF:ClearStack()
            SELF:ReadHeader()
            IF !String.IsNullOrEmpty(SELF:_Header:VFPCollation)
                IF SELF:_oRdd:SupportsOrderCollation()
                    SELF:_Collation := VfpCollation{SELF:_Header:VFPCollation,SELF:_oRdd:Header:CodePage:ToCodePage()}
                ELSEIF !RuntimeState.Dialect:SupportsAnsi()
                    SELF:ThrowException( Subcodes.ERDD_CORRUPT, Gencode.EG_CORRUPTION, "CdxTag.Open","Indexes with collation must be opened with the DBFVFP driver")
                ENDIF
            ENDIF
            SELF:_oRdd:__Goto(0)
            IF ! SELF:EvaluateExpressions(FALSE)
                RETURN FALSE
            ENDIF
            SELF:AllocateBuffers()
            SELF:GoTop()
            RETURN TRUE

        INTERNAL METHOD IsCanonicalNotDeletedCondition() AS LOGIC
            IF !SELF:_Conditional .OR. String.IsNullOrWhiteSpace(SELF:_ForExpr)
                RETURN FALSE
            ENDIF
            LOCAL normalized := SELF:_ForExpr:Trim() AS STRING
            DO WHILE normalized:Length >= 2 .AND. normalized[0] == c'(' .AND. normalized[normalized:Length - 1] == c')'
                LOCAL depth := 0 AS INT
                LOCAL wrapsAll := TRUE AS LOGIC
                FOR LOCAL i := 0 AS INT TO normalized:Length - 2
                    IF normalized[i] == c'('
                        depth++
                    ELSEIF normalized[i] == c')'
                        depth--
                        IF depth == 0
                            wrapsAll := FALSE
                            EXIT
                        ENDIF
                    ENDIF
                NEXT
                IF !wrapsAll
                    EXIT
                ENDIF
                normalized := normalized:Substring(1, normalized:Length - 2):Trim()
            ENDDO
            VAR compact := System.Text.StringBuilder{normalized:Length}
            FOREACH VAR ch IN normalized
                IF !Char.IsWhiteSpace(ch)
                    compact:Append(Char.ToUpperInvariant(ch))
                ENDIF
            NEXT
            VAR expr := compact:ToString()
            RETURN expr == "!DELETED()" .OR. expr == ".NOT.DELETED()" .OR. expr == "NOTDELETED()" .OR. expr == "NOT(DELETED())"

        INTERNAL METHOD RefreshFromHeader(requireValid := FALSE AS LOGIC) AS VOID
            IF !SELF:_Header:Read() .AND. requireValid
                THROW Error{"Could not read index tag header: " + SELF:OrderName}
            ENDIF
            SELF:_rootPage := SELF:_Header:RootPage
            SELF:ClearStack()
            IF SELF:_bag:IsAttachedReader
                SELF:_currentvalue:Recno := 0
                SELF:_scopeEmpty := FALSE
                SELF:ResetFilter()
            ENDIF
            RETURN

        INTERNAL METHOD ValidateCandidate(recordNumber AS DWORD, pending AS Predicate<DWORD>) AS RddKeyData
            VAR key := SELF:BufferedKey(recordNumber, TRUE)
            IF !key:ForCond
                RETURN NULL
            ENDIF
            VAR previous := RddKeyData{SELF:_keySize}
            SELF:_currentvalue:CopyTo(previous)
            SELF:ClearStack()
            TRY
                VAR found := SELF:_locate(key:Key, SELF:_keySize, SearchMode.Left, SELF:_rootPage, 0)
                IF found != 0 .AND. found != recordNumber .AND. (pending == NULL .OR. !pending:Invoke(found))
                    SELF:RejectDuplicate()
                ENDIF
            FINALLY
                previous:CopyTo(SELF:_currentvalue)
                SELF:ClearStack()
            END TRY
            RETURN key

        // Use the active tag's encoder and tie breaker. Include the starting
        // record so REST can begin inside a run of duplicate keys.
        INTERNAL METHOD OrderCandidates(following AS Func<INT, INT>) AS Func<INT, INT>
            VAR first := SELF:_oRdd:RecNo
            VAR keys := List<RddKeyData>{}
            VAR rec := first
            REPEAT
                IF !SELF:_oRdd:GoTo(rec)
                    RETURN NULL
                ENDIF
                VAR key := RddKeyData{SELF:_keySize}{Recno := rec}
                IF !SELF:getKeyValue(SELF:_SourceIndex, key:Key)
                    RETURN NULL
                ENDIF
                keys:Add(key)
                rec := (DWORD)following(IIF(rec == first, 0, (INT)rec))
                IF rec == first
                    rec := (DWORD)following((INT)rec)
                ENDIF
            UNTIL rec == 0
            keys:Sort({a, b => SELF:__Compare(a:Key, b:Key, SELF:_keySize, a:Recno, b:Recno)})
            VAR position := keys:FindIndex({key => key:Recno == first})
            VAR stepSize := IIF(SELF:Descending, -1, 1)
            RETURN { current =>
                position += stepSize
                RETURN IIF(position < 0 .OR. position >= keys:Count, 0, (INT)keys[position]:Recno)
            }

        INTERNAL METHOD ValidateRebuild() AS VOID
            LOCAL keys := NULL AS SortedSet<BYTE[]>
            IF SELF:Candidate
                VAR comparer := Comparer<BYTE[]>.Create({left, right => SELF:__Compare(left, right, SELF:_keySize, 0, 0)})
                keys := SortedSet<BYTE[]>{comparer}
            ENDIF
            FOR LOCAL recordNumber := 1u AS DWORD TO SELF:_oRdd:RecCount
                IF !SELF:_oRdd:GoTo(recordNumber) .OR. ;
                        (SELF:MemoKey .AND. SELF:_NullableKey .AND. !SELF:_oRdd:ReadRecord())
                    THROW Error{"Could not read record for tag " + SELF:OrderName}
                ENDIF
                IF SELF:Candidate
                    VAR key := SELF:BufferedKey(recordNumber, TRUE)
                    IF key:ForCond .AND. !keys:Add(key:Key)
                        SELF:RejectDuplicate()
                    ENDIF
                ELSE
                    SELF:ValidateMemoWidth()
                ENDIF
            NEXT
            RETURN

        INTERNAL METHOD HasLiveRiKey(value AS OBJECT, locked AS LOGIC, parentKey AS LOGIC, matches := NULL AS System.Collections.Generic.List<DWORD>) AS LOGIC
            VAR key := BYTE[]{SELF:_keySize}
            IF SELF:Candidate
                SELF:EncodeCandidateValue(value, key)
            ELSE
                IF value IS STRING VAR textKey
                    value := textKey:TrimEnd(c' '):PadRight(SELF:_keySize - IIF(SELF:_NullableKey, 1, 0))
                ENDIF
                IF !SELF:_ToString(value, SELF:_keySize, key)
                    THROW Error{"Invalid referential integrity key for tag " + SELF:OrderName}
                ENDIF
            ENDIF
            VAR previous := RddKeyData{SELF:_keySize}
            SELF:_currentvalue:CopyTo(previous)
            IF !locked .AND. !SELF:_bag:TryReadLock()
                THROW Error{"Referential integrity index is busy: " + SELF:OrderName}
            ENDIF
            TRY
                IF locked
                    SELF:_bag:RefreshOverlay()
                ENDIF
                SELF:Header:UpdateWhenNeeded()
                SELF:ClearStack()
                VAR record := SELF:_locate(key, SELF:_keySize, SearchMode.Left, SELF:_rootPage, 0, FALSE)
                DO WHILE record != 0
                    // The workarea can still be at EOF, where navigation does not update _currentvalue.
                    VAR position := SELF:CurrentStack
                    IF SELF:__Compare(key, position:Page[position:Pos]:KeyBytes, SELF:_keySize, 0, 0) != 0
                        EXIT
                    ENDIF
                    LOCAL live AS LOGIC
                    IF locked
                        live := SELF:_oRdd:IsPublishedOrderRecord(record, parentKey)
                    ELSE
                        live := SELF:_oRdd:IsLiveRecord(record)
                    ENDIF
                    IF live
                        IF matches == NULL
                            RETURN TRUE
                        ENDIF
                        matches:Add(record)
                    ENDIF
                    IF SELF:Candidate
                        EXIT
                    ENDIF
                    record := SELF:_getNextKey(SkipDirection.Forward, FALSE)
                ENDDO
                RETURN matches != NULL .AND. matches:Count != 0
            FINALLY
                previous:CopyTo(SELF:_currentvalue)
                SELF:ClearStack()
                IF !locked
                    SELF:UnLock()
                ENDIF
            END TRY

        INTERNAL METHOD RiValue() AS OBJECT
            IF SELF:_SingleField >= 0
                RETURN SELF:_oRdd:GetValue(SELF:_SingleField + 1)
            ENDIF
            RETURN SELF:_oRdd:EvalBlock(SELF:_KeyCodeBlock)

        INTERNAL PROPERTY RiField AS INT GET SELF:_SingleField + 1
        INTERNAL PROPERTY RiWidth AS INT GET (SELF:_keySize - IIF(SELF:_NullableKey, 1, 0)) / IIF(SELF:Candidate .AND. SELF:_Collation != NULL, 2, 1)

        INTERNAL METHOD CheckPendingCandidate(key AS RddKeyData, record AS DWORD, other AS RddKeyData) AS VOID
            SELF:EvaluateKey(record, other)
            IF other:ForCond .AND. SELF:SameBufferedKey(key, other)
                SELF:RejectDuplicate()
            ENDIF
            RETURN

        // VFP rejects values wider than the stored key, even if the excess is padding.
        // Check before truncating or comparing a candidate against existing keys.
        PRIVATE METHOD CheckedMemoValue() AS OBJECT
            VAR value := SELF:RiValue()
            IF value IS STRING VAR text
                VAR length := IIF(SELF:_Encoding:IsSingleByte, text:Length, SELF:_Encoding:GetByteCount(text))
                IF length > SELF:RiWidth
                    SELF:_oRdd:_dbfError(2199u, Gencode.EG_WRITE, "DBFVFP.Index", "Error building key for tag " + SELF:OrderName)
                ENDIF
            ENDIF
            RETURN value

        INTERNAL METHOD ValidateMemoWidth() AS VOID
            IF (!SELF:_Conditional .OR. SELF:_EvalBlock(SELF:_ForCodeBlock, TRUE)) .AND. ;
                    (!SELF:_NullableKey .OR. !SELF:_getNullKey(SELF:_keyBuffer))
                SELF:CheckedMemoValue()
            ENDIF
            RETURN

        PRIVATE METHOD EncodeMemoKey(buffer AS BYTE[]) AS LOGIC
            IF SELF:_NullableKey .AND. SELF:_getNullKey(buffer)
                RETURN TRUE
            ENDIF
            VAR value := SELF:CheckedMemoValue()
            RETURN IIF(SELF:Candidate, SELF:EncodeCandidateValue(value, buffer), SELF:_ToString(value, SELF:_keySize, buffer))

        PRIVATE METHOD EncodeCandidate(buffer AS BYTE[]) AS LOGIC
            RETURN SELF:EncodeCandidateValue(SELF:RiValue(), buffer)

        PRIVATE METHOD EncodeCandidateValue(value AS OBJECT, buffer AS BYTE[]) AS LOGIC
            IF value == NULL .OR. value == DBNull.Value
                SELF:RejectCandidate(1886u, "Index does not accept NULL.")
            ENDIF
            IF SELF:_Collation != NULL .AND. value IS STRING VAR textKey
                Array.Copy(SELF:aClear, buffer, buffer:Length)
                VAR text := textKey:TrimEnd(c' ')
                VAR textLength := Math.Min(text:Length, buffer:Length / 2)
                SELF:_oRdd:_GetBytes(text, buffer, 0, textLength)
                SELF:_Collation:TranslateCandidate(buffer)
                RETURN TRUE
            ENDIF
            IF !SELF:_ToString(value, SELF:_keySize, buffer)
                THROW Error{"Invalid candidate key for tag " + SELF:OrderName}
            ENDIF
            RETURN TRUE

        PRIVATE METHOD RejectDuplicate() AS VOID
            SELF:RejectCandidate(1884u, "Uniqueness of index " + SELF:OrderName + " is violated.")

        INTERNAL METHOD RejectCandidate(code AS DWORD, message AS STRING) AS VOID
            VAR failure := Error{message}
            failure:SubCode := code
            IF code == 1884u
                failure:Data["DBFVFP.CandidateTag"] := SELF:OrderName:ToUpperInvariant()
            ENDIF
            THROW failure

        INTERNAL METHOD AllocateBuffers() AS VOID
            SELF:_keyBuffer         := BYTE[]{_keySize}
            SELF:_newvalue          := RddKeyData{_keySize}
            SELF:_currentvalue      := RddKeyData{_keySize}
            SELF:_Scopes[0]:SetBuffer(_keySize)
            SELF:_Scopes[1]:SetBuffer(_keySize)
            SELF:aClear := BYTE[]{_keySize}
            var trailchar :=  (BYTE) IIF (KeyType == __UsualType.String .AND. (!SELF:Candidate .OR. SELF:_Collation == NULL), 32, 0)
            IF trailchar != 0
                FOR VAR i := 0 to SELF:KeyLength -1
                    aClear[i] := trailchar
                NEXT
            ENDIF
            RETURN


        INTERNAL METHOD SetLeafProperties(page AS CdxLeafPage) AS VOID
            VAR numRecs     := SELF:RDD:RecCount
            page:ClearRecordsAndKeys()
            page:KeyLength      := SELF:KeyLength
            page:SetRecordBits(numRecs)
            RETURN

        INTERNAL METHOD SetSyntaxError(ex AS Exception) AS VOID
            SELF:_oRdd:_dbfError(ex, Subcodes.EDB_EXPRESSION,Gencode.EG_SYNTAX,  "DBFCDX.EvaluateExpressions", FALSE)
            RETURN

        INTERNAL METHOD EvaluateExpressions(lCalculateKeySize as LOGIC) AS LOGIC
            LOCAL evalOk AS LOGIC
            LOCAL oKey := NULL AS OBJECT
            LOCAL nKeySize    as LONG       // calculated key size
            evalOk := TRUE
            SELF:_Valid := TRUE
            TRY
                SELF:_KeyCodeBlock := SELF:_oRdd:Compile(SELF:_KeyExpr)
            CATCH AS Exception
                SELF:_Valid := FALSE
                evalOk := FALSE
            END TRY
            IF ! evalOk
                RETURN FALSE
            ENDIF
            VAR fields := CdxKeyFields{}
            IF lCalculateKeySize
                fields:MemoSample := MemoSample
            ENDIF
            VAR previous := SELF:_oRdd:_fieldList
            TRY
                IF !SELF:_oRdd:GoTo(0)
                    RETURN FALSE
                ENDIF
                SELF:_oRdd:_fieldList := fields
                oKey := SELF:_oRdd:EvalBlock(SELF:_KeyCodeBlock)
                SELF:_indexedFields := fields:ToArray()
            CATCH AS Exception
                evalOk := FALSE
            FINALLY
                SELF:_oRdd:_fieldList := previous
            END TRY
            IF !evalOk
                SELF:_Valid := FALSE
                RETURN FALSE
            ENDIF
            SELF:MemoKey := fields:HasTextMemo .AND. oKey IS STRING
            IF SELF:MemoKey
                IF lCalculateKeySize .AND. SELF:_oRdd:FieldIndex(SELF:_KeyExpr:Trim(c' ', c'(', c')')) > 0
                    SELF:_oRdd:_dbfError(34u, Gencode.EG_DATATYPE, "DBFVFP.OrderCreate", "Cannot index a memo field directly.", FALSE)
                    RETURN FALSE
                ENDIF
            ELSEIF oKey IS STRING VAR strKey
                IF strKey:Length > MAX_KEY_LEN
                    SELF:_oRdd:_dbfError(Subcodes.EDB_EXPR_WIDTH,Gencode.EG_SYNTAX,  "DBFCDX.EvaluateExpressions", FALSE)
                    return FALSE
                elseif strKey:Length == 0
                    if SELF:RDD:PadsZeroLengthIndexKeys()
                        foreach var fld in fields
                            var fldInfo := SELF:_oRdd:_Fields[fld-1]
                            strKey += String{' ', fldInfo:Length}
                        next
                        oKey := strKey
                    else
                        var sMessage := __ErrString(VOErrors.INDEX_EXPRESSION_ZEROLENGTH,SELF:_KeyExpr)
                        SELF:_oRdd:_dbfError(Subcodes.EDB_EXPRESSION,Gencode.EG_SYNTAX, "DBFCDX.EvaluateExpressions",sMessage ,FALSE)
                        return FALSE
                    endif
                endif
            ENDIF
            SELF:_KeyExprType := SELF:_oRdd:_getUsualType(oKey)
            // Is this a real DBF (the SQL subclasses are not)
            var oIsDbf := SELF:_oRdd:Info(DbInfo.DBI_ISDBF, NULL)
            local lRddIsDbf as LOGIC
            IF oIsDbf is LOGIC var lIsDbf
                lRddIsDbf := lIsDbf
            ELSE
                lRddIsDbf := FALSE
            ENDIF
            IF ! lRddIsDbf
                SELF:_SingleField := -1
            ELSE
                SELF:_SingleField := SELF:_oRdd:FieldIndex(SELF:_KeyExpr) -1
            ENDIF
            IF SELF:_SingleField >= 0
                VAR fieldType := SELF:_oRdd:_Fields[SELF:_SingleField]:FieldType
                // A nullable character field can evaluate as Logic at EOF.
                IF fieldType == DbFieldType.Character .OR. fieldType == DbFieldType.VarChar
                    SELF:_KeyExprType := __UsualType.String
                ENDIF
            ENDIF
            IF SELF:Candidate .AND. SELF:_KeyExprType != __UsualType.String
                SELF:_Collation := NULL
            ENDIF
            SELF:_SourceIndex := 0
            SELF:_typedFieldKey := DbFieldType.Unknown
            LOCAL isOk AS LOGIC
            IF SELF:_SingleField >= 0
                VAR fld := SELF:_oRdd:_Fields[_SingleField]
                SELF:_SourceIndex   := fld:Offset
                VAR fType           := fld:FieldType
                SWITCH fType
                CASE DbFieldType.Currency
                CASE DbFieldType.DateTime
                    nKeySize := 8
                    SELF:_typedFieldKey := fType
                    SELF:getKeyValue := _getTypedFieldValue
                    SELF:Binary := TRUE
                CASE DbFieldType.Number
                CASE DbFieldType.Float
                CASE DbFieldType.Double
                    nKeySize := 8
                    SELF:getKeyValue := _getNumFieldValue
                    SELF:Binary      := TRUE
                CASE DbFieldType.Date
                    // CDX converts the Date to a Julian Number and stores that as a Real8 in the index
                    nKeySize  := 8
                    SELF:getKeyValue := _getDateFieldValue
                    SELF:Binary      := TRUE
                CASE DbFieldType.Integer
                    nKeySize  := 4
                    SELF:getKeyValue := _getIntFieldValue
                    SELF:Binary      := TRUE
                OTHERWISE
                    nKeySize         := fld:Length
                    SELF:getKeyValue := _getFieldValue
                    SELF:Binary      := FALSE
                    IF SELF:_Collation != NULL
                        IF SELF:Header != NULL
                            SELF:_keySize := SELF:Header:KeySize
                        ENDIF
                        SELF:getKeyValue := _getFieldValueWithCollation
                    ENDIF
                END SWITCH
                IF lCalculateKeySize
                    SELF:_NullableKey := !SELF:Candidate .AND. fld:Flags:HasFlag(DBFFieldFlags.Nullable)
                ENDIF
                IF SELF:_NullableKey
                    nKeySize += 1
                ENDIF
                // Older X# versions used the DBF field width for these tags.
                IF !lCalculateKeySize .AND. SELF:_keySize != nKeySize .AND. ;
                    (fType == DbFieldType.Float .OR. fType == DbFieldType.Double)
                    SELF:_oRdd:_dbfError(ERDD.CORRUPT_HEADER, Gencode.EG_CORRUPTION, "CdxTag.Open", ;
                        "Invalid key width for tag " + SELF:OrderName + ". Recreate " + SELF:FileName, FALSE)
                    RETURN FALSE
                ENDIF
                isOk := TRUE
            ELSE
                FOREACH var nFld in fields
                    var fld := SELF:_oRdd:_Fields[nFld-1]
                    IF lCalculateKeySize .AND. !SELF:Candidate .AND. fld:Flags:HasFlag(DBFFieldFlags.Nullable)
                        SELF:_NullableKey := TRUE
                        EXIT
                    ENDIF
                NEXT
                nKeySize := 0
                SELF:getKeyValue := _getExpressionValue
                nKeySize         := SELF:_determineSize(oKey)
                isOk := nKeySize > 0
                IF SELF:_NullableKey
                    nKeySize += 1
                ENDIF
                // A stored memo key may have a native VFP width or a legacy X# width.
                // Transaction copies have the same physical size without a header.
                IF SELF:MemoKey .AND. !lCalculateKeySize
                    nKeySize := SELF:_keySize
                    isOk := SELF:RiWidth > 0
                ELSEIF SELF:Header != NULL .AND. SELF:Header:KeySize != nKeySize
                    IF SELF:_Collation != NULL
                        nKeySize := SELF:Header:KeySize
                    ELSE
                        VAR ex := Exception{"Expression length in index does not match calculated expression length"}
                        SELF:SetSyntaxError(ex)
                    ENDIF
                ENDIF
             ENDIF
            IF SELF:Candidate .AND. SELF:_Collation != NULL .AND. lCalculateKeySize
                nKeySize *= 2
            ENDIF
            IF SELF:MemoKey .AND. (!isOk .OR. nKeySize > MAX_KEY_LEN)
                SELF:_oRdd:_dbfError(112u, Gencode.EG_LIMIT, "DBFVFP.EvaluateExpressions", "Invalid key length.", FALSE)
                RETURN FALSE
            ENDIF
            IF lCalculateKeySize
                SELF:_keySize := (WORD) nKeySize
            ENDIF
            IF SELF:_KeyExprType == __UsualType.String
                IF SELF:Candidate
                    SELF:__Compare := _compareBin
                ELSEIF SELF:_Collation != NULL
                    IF SELF:_NullableKey
                        SELF:__Compare := _compareCollationNull
                    ELSE
                        SELF:__Compare := _compareCollation
                    ENDIF
                ELSE
                    IF SELF:_NullableKey
                        SELF:__Compare := _compareTextNull
                    ELSE
                        SELF:__Compare := _compareText
                    ENDIF
                ENDIF
            ELSE
                IF SELF:_NullableKey
                    SELF:__Compare := _compareBinNull
                ELSE
                    SELF:__Compare := _compareBin
                ENDIF
            ENDIF
            IF ! isOk
                RETURN FALSE
            ENDIF
            SELF:AllocateBuffers()
            SELF:_Conditional       := FALSE
            IF SELF:_ForExpr:Length > 0
                TRY
                    SELF:_ForCodeBlock := SELF:_oRdd:Compile(SELF:_ForExpr)
                CATCH ex AS Exception
                    IF RuntimeState.LastRddError == NULL
                        SELF:SetSyntaxError(ex)
                    ENDIF
                    SELF:_Valid := FALSE
                    RETURN FALSE
                END TRY
                SELF:_oRdd:GoTo(1)
                evalOk := TRUE
                TRY
                    VAR oValue := SELF:_oRdd:EvalBlock(SELF:_ForCodeBlock)
                    evalOk     := SELF:_oRdd:_getUsualType(oValue) == __UsualType.Logic
                CATCH ex AS Exception
                    IF RuntimeState.LastRddError == NULL
                        SELF:SetSyntaxError(ex)
                    ENDIF
                    SELF:_Valid := FALSE
                    evalOk := FALSE
                END TRY
                IF !evalOk
                    RETURN FALSE
                ENDIF
                SELF:_Conditional := TRUE
            ENDIF


            RETURN isOk

        INTERNAL METHOD Flush() AS LOGIC
            // do NOT Call bag:flush to avoid recursion
            //SELF:_bag:Flush()
            RETURN TRUE

        INTERNAL METHOD Commit() AS LOGIC
            SELF:GoCold()
            SELF:_bag:Flush()
            RETURN TRUE

        INTERNAL METHOD Close() AS LOGIC
            RETURN SELF:Commit()

        INTERNAL METHOD GoCold() AS LOGIC
            IF SELF:_oRdd:IsHot
                RETURN SELF:_keyUpdate( SELF:_RecNo, SELF:_oRdd:IsNewRecord )
            ENDIF
            RETURN TRUE

        INTERNAL METHOD GoHot() AS LOGIC
            // Is called to save the current for value and key value
            RETURN SELF:_saveCurrentKey(SELF:_oRdd:RecNo, SELF:_currentvalue)

        INTERNAL METHOD GetPage(nPage AS DWORD) AS CdxTreePage
            IF nPage == MISSING_PAGE
                RETURN NULL
            ENDIF
            VAR page := SELF:_bag:GetPage(nPage, SELF:_keySize, SELF)
            RETURN page ASTYPE CdxTreePage


        INTERNAL STATIC METHOD _compareNullKeys(aLHS AS BYTE[], aRHS AS BYTE[], res OUT LONG) AS LOGIC
            IF aLHS[0] != aRHS[0]
                IF aLHS[0] == 0 // LHS is NULL .and. RHS NOT NULL
                    res := -1
                    RETURN TRUE
                ELSE // RHS is NULL and LHS not NULL
                    res := 1
                    RETURN TRUE
                ENDIF
            ELSEIF aLHS[0] == 0 // Both keys are NULL
                res := 0
                RETURN TRUE
            ENDIF
            res := 0
            RETURN FALSE

        INTERNAL STATIC METHOD _compareTextNull(aLHS AS BYTE[], aRHS AS BYTE[], nLength AS LONG, recnoLHS AS DWORD, recnoRHS AS DWORD) AS LONG
            IF aRHS == NULL
                RETURN 0
            ENDIF
            IF _compareNullKeys(aLHS, aRHS, OUT VAR result)
                RETURN result
            ENDIF
            RETURN _compareText(aLHS, aRHS, nLength, recnoLHS, recnoRHS)

        INTERNAL STATIC METHOD _compareText(aLHS AS BYTE[], aRHS AS BYTE[], nLength AS LONG, recnoLHS AS DWORD, recnoRHS AS DWORD) AS LONG
            IF aRHS == NULL
                RETURN 0
            ENDIF
            VAR result := RuntimeState.StringCompare(aLHS, aRHS, nLength)
            IF result == 0
                result := _compareRecno(recnoLHS, recnoRHS)
            ENDIF
            RETURN result

        INTERNAL STATIC METHOD _compareCollationNull(aLHS AS BYTE[], aRHS AS BYTE[], nLength AS LONG, recnoLHS AS DWORD, recnoRHS AS DWORD) AS LONG
            IF aRHS == NULL
                RETURN 0
            ENDIF
            IF _compareNullKeys(aLHS, aRHS, OUT VAR result)
                RETURN result
            ENDIF
            RETURN _compareCollation(aLHS, aRHS, nLength, recnoLHS, recnoRHS)

        INTERNAL STATIC METHOD _compareCollation(aLHS AS BYTE[], aRHS AS BYTE[], nLength AS LONG, recnoLHS AS DWORD, recnoRHS AS DWORD) AS LONG
            RETURN _compareBin(aLHS, aRHS, nLength, recnoLHS, recnoRHS)

        INTERNAL STATIC METHOD _compareRecno(recnoLHS AS DWORD, recnoRHS AS DWORD) AS LONG
            IF recnoLHS == 0 .OR. recnoRHS == 0
                // no record to compare against
                RETURN 0
            ENDIF
            IF recnoLHS < recnoRHS
                RETURN -1
            ELSEIF recnoLHS > recnoRHS
                RETURN 1
            ENDIF
            RETURN 0

        INTERNAL STATIC METHOD _compareBinNull(aLHS AS BYTE[], aRHS AS BYTE[], nLength AS LONG, recnoLHS AS DWORD, recnoRHS AS DWORD) AS LONG
            IF aRHS == NULL
                RETURN 0
            ENDIF
            IF _compareNullKeys(aLHS, aRHS, OUT VAR result)
                RETURN result
            ENDIF
            RETURN _compareBin(aLHS, aRHS, nLength, recnoLHS, recnoRHS)

        INTERNAL STATIC METHOD _compareBin(aLHS AS BYTE[], aRHS AS BYTE[], nLength AS LONG, recnoLHS AS DWORD, recnoRHS AS DWORD) AS LONG
            IF aRHS == NULL
                RETURN 0
            ENDIF
            FOR VAR nI := 0 TO nLength -1
                VAR bL := aLHS[nI]
                VAR bR := aRHS[nI]
                IF bL < bR
                    RETURN -1
                ELSEIF bL > bR
                    RETURN 1
                ENDIF
            NEXT
            RETURN _compareRecno(recnoLHS, recnoRHS)

        INTERNAL METHOD SetOffLine() AS VOID
            SELF:ClearStack()

        PRIVATE METHOD _saveCurrentRecord( node AS CdxNode) AS VOID
            IF SELF:_currentvalue:Recno != node:Recno .AND. ! SELF:RDD:EoF .AND. node:Recno > 0
                SELF:_currentvalue:Recno := node:Recno
                Array.Copy(node:KeyBytes, SELF:_currentvalue:Key, _keySize)
            ENDIF
        STATIC PRIVATE Jan_1_1901 := DateTime{1901, 1, 1 } AS DateTime

        PRIVATE STATIC METHOD _toJulian(dt AS @@DateTime) AS LONG
            VAR days      := dt:Subtract( Jan_1_1901 )
            RETURN Convert.ToInt32( days:TotalDays ) + 2415386   // Julian date number of 1901-01-01

        PRIVATE METHOD _ToString( toConvert AS OBJECT , sLen AS LONG ,  buffer AS BYTE[] ) AS LOGIC
            LOCAL resultLength AS LONG
            resultLength := 0
            RETURN SELF:_ToString( toConvert, sLen, buffer,  REF resultLength)

        PRIVATE METHOD _ToString( toConvert AS OBJECT , sLen AS LONG ,  buffer AS BYTE[] ,  resultLength REF LONG ) AS LOGIC
            LOCAL text AS STRING
            local typeCde as TypeCode
            IF SELF:_typedFieldKey != DbFieldType.Unknown
                resultLength := SELF:_keySize
                RETURN SELF:_encodeTypedFieldKey(toConvert, buffer)
            ENDIF
            text := null
            IF toConvert IS IFloat // Float Value ?
                typeCde   := TypeCode.Double
            ELSEIF toConvert is IDate var valueDate // Date Value
                typeCde   := TypeCode.DateTime
                IF valueDate.IsEmpty
                    toConvert := DateTime.MinValue
                ELSE
                    toConvert := @@DateTime{valueDate:Year, valueDate:Month, valueDate:Day}
                ENDIF
            ELSE
                typeCde := Type.GetTypeCode(toConvert:GetType())
            ENDIF
            IF typeCde == TypeCode.DateTime
                // Convert to Julian number and then process as normal numeric value
                VAR d := (@@DateTime) toConvert
                IF d == DateTime.MinValue
                    toConvert := 0
                ELSE
                    toConvert     := _toJulian((@@DateTime) toConvert)
                ENDIF
                typeCde       := TypeCode.Int32
            ENDIF
            SWITCH typeCde
            CASE TypeCode.Int16
            CASE TypeCode.Int32
            CASE TypeCode.Int64
            CASE TypeCode.Single
            CASE TypeCode.Double
            CASE TypeCode.Decimal
                IF SELF:_NullableKey .AND. sLen == 5
                    // Match the marker and four-byte payload emitted by _getIntFieldValue.
                    // A fractional seek value cannot be encoded as an integer boundary.
                    IF !(toConvert IS LONG VAR integerKey)
                        RETURN FALSE
                    ENDIF
                    LongToFoxOrder(integerKey, SELF:_keyBuffer)
                    buffer[0] := 128
                    System.Array.Copy(SELF:_keyBuffer, 0, buffer, 1, 4)
                    resultLength := 5
                ELSEIF SELF:_NullableKey .AND. sLen == 9
                    // Nullable Number and Date keys store a marker followed by
                    // the eight-byte Fox-order numeric payload.
                    DoubleToFoxOrder(Convert.ToDouble(toConvert), SELF:_keyBuffer)
                    buffer[0] := 128
                    System.Array.Copy(SELF:_keyBuffer, 0, buffer, 1, 8)
                    resultLength := 9
                ELSEIF sLen == 4
                    LongToFoxOrder(Convert.ToInt32(toConvert), buffer)
                    resultLength := 4
                ELSE
                    DoubleToFoxOrder(Convert.ToDouble(toConvert), buffer)
                    resultLength := 8
                ENDIF
                RETURN TRUE
            CASE TypeCode.String
                text := (STRING)toConvert
                if (text:Length < buffer:Length)
                    // pad the buffer
                    System.Array.Copy(aClear, buffer,buffer:Length)
                endif
            CASE TypeCode.Boolean
                text := IIF ((LOGIC) toConvert, "T", "F")
            END SWITCH
            IF SELF:_NullableKey
                sLen := Math.Min(sLen, buffer:Length - 1)
            ENDIF
            IF sLen > text:Length
                sLen := text:Length
            ENDIF
            resultLength := sLen
            IF SELF:_NullableKey
                buffer[0] := 128
                SELF:_oRdd:_GetBytes(text, buffer, 1, sLen)
            ELSE
                SELF:_oRdd:_GetBytes(text, buffer, 0, sLen)
            ENDIF
            IF SELF:_Collation != NULL
                SELF:_Collation:Translate(buffer)
            ENDIF
            RETURN TRUE


        INTERNAL METHOD SetOrderScope(itmScope AS OBJECT , uiScope AS DbOrder_Info ) AS LOGIC
            LOCAL uiRealLen AS LONG
            LOCAL result AS LOGIC
            uiRealLen := 0
            result := TRUE
            SWITCH uiScope
            CASE DbOrder_Info.DBOI_SCOPETOPCLEAR
                SELF:_Scopes[TOPSCOPE]:Clear()
                SELF:_scopeEmpty := FALSE
                SELF:_mustCheckEof := TRUE
            CASE DbOrder_Info.DBOI_SCOPEBOTTOMCLEAR
                SELF:_Scopes[BOTTOMSCOPE]:Clear()
                SELF:_scopeEmpty := FALSE
                SELF:_mustCheckEof := TRUE
            CASE DbOrder_Info.DBOI_SCOPETOP
            CASE DbOrder_Info.DBOI_SCOPEBOTTOM
                VAR nItem := IIF( uiScope == DbOrder_Info.DBOI_SCOPETOP, SELF:TopScopeNo, SELF:BottomScopeNo)
                IF (itmScope != SELF:_Scopes[nItem]:Value)
                    SELF:_scopeEmpty := FALSE
                    SELF:_Scopes[nItem]:Value := itmScope
                    IF itmScope != NULL
                        SELF:_ToString(itmScope, SELF:_keySize,  SELF:_Scopes[nItem]:Buffer, REF uiRealLen)
                        SELF:_Scopes[nItem]:Size := uiRealLen
                    ENDIF
                    SELF:_mustCheckEof := TRUE
                ENDIF
            OTHERWISE
                result := FALSE
            END SWITCH
            RETURN result

        INTERNAL METHOD _CountRecords(records REF DWORD ) AS LOGIC
            LOCAL isOk AS LOGIC
            LOCAL oldRec AS DWORD
            LOCAL recno AS DWORD
            LOCAL last AS DWORD
            LOCAL count AS DWORD
            LOCAL isLocked := FALSE AS LOGIC
            LOCAL oldDescend := FALSE AS LOGIC
            LOCAL saveEmpty := SELF:_scopeEmpty AS LOGIC
            isOk := TRUE
            SELF:_bag:Flush()
            SELF:_oRdd:GoCold()
            oldRec := SELF:_RecNo
            oldDescend := SELF:_Descending
            SELF:_Descending := FALSE
            TRY
                SELF:_scopeEmpty := FALSE
                IF SELF:Shared
                    isLocked := SELF:Slock()
                    IF !isLocked
                        RETURN FALSE
                    ENDIF
                ENDIF
                IF SELF:HasScope .AND. ! SELF:_oRdd:FilterInfo:Active
                    SELF:_ScopeSeek(DbOrder_Info.DBOI_SCOPEBOTTOM)
                    records := SELF:_getScopePos()
                ELSE
                    IF XSharp.RuntimeState.Deleted .or. SELF:_oRdd:FilterInfo:Active
                        SELF:_oRdd:SkipFilter(1)
                        oldRec := SELF:_RecNo
                        records := 0
                        LOCAL lWasDescending AS LOGIC
                        lWasDescending := SELF:Descending
                        IF lWasDescending
                            SELF:Descending := FALSE
                        ENDIF

                        SELF:_oRdd:_SetEOF(FALSE)
                        SELF:_oRdd:_SetBOF(FALSE)
                        isOk := SELF:GoTop()
                        IF !SELF:_isInScope()
                           records := 0
                        ELSE
                            recno := SELF:_RecNo
                            last := SELF:_oRdd:RecCount + 1
                            count := 0
                            LOCAL previous AS INT64
                            previous := recno
                            DO WHILE recno != 0 .AND. recno < last
                                count++
                                recno := SELF:_ScopeSkip(1)
                                IF recno == previous
                                    EXIT
                                ENDIF
                                previous := recno
                            ENDDO
                            records := count
                        ENDIF
                        SELF:Descending := lWasDescending
                    ELSE
                         records := 0
                        IF SELF:GoTop() .AND. ! SELF:Stack:Empty
                            VAR page     := SELF:CurrentStack:Page
                            DO WHILE TRUE
                                IF page == NULL
                                    EXIT
                                ENDIF
                                records += page:NumKeys
                                IF SELF:_Descending
                                    IF page:HasLeft
                                        VAR pageNo := page:LeftPtr
                                        page := SELF:GetPage(pageNo)
                                    ELSE
                                        EXIT
                                    ENDIF
                                ELSE
                                    IF page:HasRight
                                        VAR pageNo := page:RightPtr
                                        page := SELF:GetPage(pageNo)
                                    ELSE
                                        EXIT
                                    ENDIF
                                ENDIF
                            ENDDO
                        ENDIF
                    ENDIF
                ENDIF
                SELF:_GoToRecno(oldRec)
            CATCH
                isOk := FALSE
            FINALLY
                IF SELF:Shared .AND. isLocked
                    isOk := SELF:UnLock()
                ENDIF
                SELF:_scopeEmpty := saveEmpty
                SELF:_Descending := oldDescend
            END TRY
            RETURN isOk


        INTERNAL METHOD _getRecPos(record REF DWORD ) AS LOGIC
            LOCAL oldRec AS DWORD
            LOCAL recno AS DWORD
            LOCAL count AS DWORD
            LOCAL isLocked := FALSE AS LOGIC
            IF SELF:RDD:EoF
               record := 0
               RETURN TRUE
            ENDIF
            SELF:_oRdd:GoCold()
            oldRec := SELF:_RecNo
            TRY
                IF SELF:Shared
                    isLocked := SELF:Slock()
                    IF !isLocked
                        RETURN FALSE
                    ENDIF
                ENDIF
                recno := record
                IF recno == 0
                    recno := SELF:_RecNo
                ENDIF
                IF SELF:Stack:Empty
                    SELF:_GoToRecno(recno)
                ENDIF
                IF SELF:HasScope
                    record := SELF:_getScopePos()
                ELSE
                    IF XSharp.RuntimeState.Deleted .OR. SELF:_oRdd:FilterInfo:Active
                        SELF:_oRdd:SkipFilter(1)
                        oldRec := SELF:_RecNo
                        record := 0
                        IF !SELF:_oRdd:EoF
                            SELF:GoTop()
                            recno := SELF:_RecNo
                            count := 1
                            VAR dir := IIF(SELF:Descending, -1, 1)
                            DO WHILE recno != 0 .AND. recno != oldRec
                                count++
                                recno := SELF:_ScopeSkip(dir)
                            ENDDO
                            record := count
                        ENDIF
                    ELSE
                        record := SELF:_findItemPos()
                    ENDIF
                ENDIF
                SELF:_oRdd:__Goto(oldRec)
            FINALLY
                IF SELF:Shared .AND. isLocked
                    SELF:UnLock()
                ENDIF
            END TRY
            RETURN TRUE

        PRIVATE METHOD _nextKey( keyMove AS LONG ) AS DWORD
            LOCAL recno			AS DWORD
            LOCAL moveDirection	AS SkipDirection
            IF keyMove == 1
                recno := SELF:_getNextKey(SkipDirection.Forward)
            ELSE
                IF keyMove < 0
                    keyMove := -keyMove
                    moveDirection := SkipDirection.Backward
                ELSE
                    moveDirection := SkipDirection.Forward
                ENDIF
                IF keyMove != 0
                    REPEAT
                        recno := SELF:_getNextKey( moveDirection)
                        keyMove--
                    UNTIL !(recno != 0 .AND. keyMove != 0)
                ELSE
                    recno := 0
                ENDIF
                if (recno == 0 )
                    if moveDirection == SkipDirection.Backward
                        IF !SELF:Descending
                            recno := MISSING_RECNO
                        ENDIF
                    else
                        // Goto 0 moves the record pointer to EOF which is correct
                    NOP
                    endif
                endif
            ENDIF
            RETURN recno

        INTERNAL METHOD PopPage() AS CdxStackEntry
            SELF:_stack:Pop()
            RETURN SELF:_stack:Top

        INTERNAL METHOD PushPage(oPage AS CdxTreePage) AS VOID
            SELF:_stack:Push(oPage, 0)
            RETURN

        INTERNAL PROPERTY CurrentLeaf AS CdxLeafPage GET SELF:_stack:Top:Page ASTYPE  CdxLeafPage

        INTERNAL PROPERTY CurrentTop  AS CdxTreePage GET SELF:_stack:Top:Page

        INTERNAL METHOD InsertOnTop(oPage AS CdxTreePage) AS LOGIC
            SELF:_stack:InsertOnTop(oPage)
            RETURN TRUE

        INTERNAL METHOD AdjustStack(originalPage AS CdxTreePage, oPage AS CdxTreePage, nPos AS WORD) AS VOID
            SELF:_stack:Replace(originalPage, oPage, nPos)
            RETURN


        INTERNAL METHOD PushPage(oPage AS CdxTreePage , nPos AS WORD) AS VOID
            SELF:_stack:Push(oPage, nPos)
            RETURN

        INTERNAL METHOD ClearStack() AS VOID
            SELF:_stack:Clear()
            RETURN

        INTERNAL METHOD _dump() AS VOID

            LOCAL hDump     AS IntPtr
            LOCAL cFile     AS STRING
            LOCAL sBlock    AS STRING
            LOCAL sName AS STRING
            sName := SELF:_bag:FullPath+"_"+SELF:OrderName
            VAR sRecords := System.Text.StringBuilder{}
            cFile := sName+".DMP"
            hDump := FCreate(cFile)
            IF hDump != F_ERROR
                SELF:_bag:_PageList:DumpHandle := hDump
                SELF:_bag:_PageList:Flush(FALSE)
                SELF:_bag:_PageList:Clear()
                sBlock := SELF:_bag:Root:Dump()
                FWrite(hDump, sBlock)
                sBlock := SELF:_bag:TagList:Dump()
                FWrite(hDump, sBlock)
                sBlock := SELF:_Header:Dump("-----------")
                FWrite(hDump, sBlock)
                // Collect all pages
                LOCAL aPages AS List<DWORD>
                LOCAL oPage AS CdxTreePage
                LOCAL nLevel AS LONG
                oPage  := SELF:GetPage(SELF:_rootPage)
                aPages := (List<DWORD>) oPage:GetChildren()
                nLevel := 1
                LOCAL sbLevels AS StringBuilder
                sbLevels := StringBuilder{}
                sbLevels:AppendLine("------------------------------")
                sbLevels:AppendLine("CDX Levels:")
                sbLevels:AppendLine("Level 1 : 1 page")
                DO WHILE aPages:Count > 0
                    LOCAL aChildren AS List<DWORD>
                    nLevel += 1
                    sbLevels:AppendLine("Level "+nLevel:ToString()+" : "+aPages:Count:ToString()+" pages")
                    aChildren := List<DWORD>{}
                    FOREACH pageNo AS DWORD IN aPages
                        oPage := SELF:GetPage(pageNo)
                        aChildren:AddRange(oPage:GetChildren())
                    NEXT
                    aPages := aChildren
                ENDDO
                sbLevels:AppendLine("------------------------------")


                _oRdd:GoTop()
                sRecords:AppendLine("------------------------------")
                sRecords:AppendLine("List of Records in Index order")
                sRecords:AppendLine("------------------------------")
                sRecords:AppendLine("Recno      KeyValue")
                sRecords:AppendLine("------------------------------")
                DO WHILE ! _oRdd:EoF
                    VAR key := _oRdd:EvalBlock(SELF:_KeyCodeBlock)
                    IF key is IDate var d
                        IF d:IsEmpty
                            key := "00000000"
                        ELSE
                            key := @@DateTime{d:Year, d:Month, d:Day}:ToString("yyyyMMdd")
                        ENDIF

                    ELSEIF key IS IFloat VAR f
                        key   :=  f:Value:ToString("F"+f:Decimals:ToString())
                    ENDIF
                    sRecords:AppendLine(String.Format("{0,10} {1}", _oRdd:RecNo, key))
                    _oRdd:Skip(1)
                ENDDO
                // Collect Recycled pages
                LOCAL sbFree AS StringBuilder
                sbFree := StringBuilder{}
                LOCAL nPage := SELF:OrderBag:Root:FreeList AS DWORD
                sbFree:AppendLine("-------------------------------")
                sbFree:AppendLine("List of Free pages (Bag Level) ")
                sbFree:AppendLine("-------------------------------")
                sbFree:AppendLine("First free: "+ nPage:ToString("X8"))
                // stop dumping pages because from now on we only dump the page numbers
                SELF:_bag:_PageList:DumpHandle := IntPtr.Zero
                DO WHILE nPage != 0 .AND. nPage != MISSING_PAGE
                    VAR oFree := SELF:GetPage(nPage) ASTYPE CdxTreePage
                    IF oFree != NULL
                        nPage := oFree:LeftPtr
                        sbFree:AppendLine("Next free : "+ nPage:ToString("X8"))
                    ELSE
                        EXIT
                    ENDIF
                ENDDO
                FWrite(hDump, sbFree:ToString())
                FWrite(hDump, sRecords:ToString())
                FWrite(hDump, sbLevels:ToString())
                FClose(hDump)

            ENDIF
            RETURN

        // Methods to calculate keys. We have split these to optimize index creating

        PRIVATE METHOD _getNullKey(byteArray AS BYTE[] ) AS LOGIC
            LOCAL isNull := FALSE AS LOGIC
            byteArray[0] := 128
            FOREACH var nFld in SELF:_indexedFields
                LOCAL oCol   := (DbfColumn) SELF:_oRdd:_Fields[nFld-1] AS DbfColumn
                isNull := oCol:IsNull()
                IF isNull
                    FOR VAR i := 0 TO byteArray:Length-1
                        byteArray[i] := 0
                    NEXT
                    EXIT
                ENDIF
            NEXT
            RETURN isNull
        PRIVATE METHOD _getTypedFieldValue(sourceIndex AS LONG, byteArray AS BYTE[]) AS LOGIC
            IF SELF:_NullableKey .AND. SELF:_getNullKey(byteArray)
                RETURN TRUE
            ENDIF
            RETURN SELF:_encodeTypedFieldKey(SELF:_oRdd:GetValue(SELF:_SingleField + 1), byteArray)

        PRIVATE METHOD _encodeTypedFieldKey(value AS OBJECT, buffer AS BYTE[]) AS LOGIC
            IF value == NULL .OR. value == DBNull.Value
                IF !SELF:_NullableKey
                    RETURN FALSE
                ENDIF
                Array.Clear(buffer, 0, buffer:Length)
                RETURN TRUE
            ENDIF
            LOCAL offset := 0 AS INT
            IF SELF:_NullableKey
                buffer[0] := 128
                offset := 1
            ENDIF
            IF SELF:_typedFieldKey == DbFieldType.DateTime
                IF !(value IS DateTime VAR timestamp)
                    RETURN FALSE
                ENDIF
                LOCAL julian := 0.0 AS REAL8
                IF timestamp != DateTime.MinValue
                    julian := (REAL8)_toJulian(timestamp:Date) + timestamp:TimeOfDay:TotalDays
                ENDIF
                DoubleToFoxOrder(julian, SELF:_keyBuffer)
            ELSE
                LOCAL amount AS System.Decimal
                IF value IS ICurrency VAR currencyValue
                    amount := currencyValue:Value
                ELSEIF value IS IFloat .OR. value IS System.Decimal .OR. value IS INT .OR. ;
                       value IS INT64 .OR. value IS REAL8 .OR. value IS REAL4
                    TRY
                        amount := Convert.ToDecimal(value)
                    CATCH AS OverflowException
                        RETURN FALSE
                    END TRY
                ELSE
                    RETURN FALSE
                ENDIF
                IF amount < -922337203685477.5808m .OR. amount > 922337203685477.5807m
                    RETURN FALSE
                ENDIF
                LOCAL scaled := Convert.ToInt64(amount * 10000) AS INT64
                // Currency keys store the signed scaled integer in big-endian order.
                BEGIN UNCHECKED
                    FOR LOCAL i := 0 AS INT TO 7
                        SELF:_keyBuffer[i] := (BYTE)(scaled >> ((7 - i) * 8))
                    NEXT
                END UNCHECKED
                IF scaled >= 0
                    SELF:_keyBuffer[0] |= 0x80
                ELSE
                    SELF:_keyBuffer[0] := (BYTE)_AND(SELF:_keyBuffer[0], 0x7f)
                ENDIF
            ENDIF
            Array.Copy(SELF:_keyBuffer, 0, buffer, offset, 8)
            RETURN TRUE

        PRIVATE METHOD _getNumFieldValue(sourceIndex AS LONG, byteArray AS BYTE[]) AS LOGIC
            LOCAL oValue := SELF:_oRdd:GetValue(_SingleField+1) AS OBJECT
            LOCAL offSet := 0 AS LONG
            IF SELF:_NullableKey
                IF SELF:_getNullKey(byteArray)
                    RETURN TRUE
                ENDIF
                offSet := 1
            ENDIF
            DoubleToFoxOrder(Convert.ToDouble(oValue), _keyBuffer)
            System.Array.Copy(_keyBuffer, 0, byteArray, offSet, 8)
            RETURN TRUE

       PRIVATE METHOD _getIntFieldValue(sourceIndex AS LONG, byteArray AS BYTE[]) AS LOGIC
            LOCAL oValue := SELF:_oRdd:GetValue(_SingleField+1) AS OBJECT
            LOCAL offSet := 0 AS LONG
            IF SELF:_NullableKey
                IF SELF:_getNullKey(byteArray)
                    RETURN TRUE
                ENDIF
                offSet := 1
            ENDIF
            LongToFoxOrder(Convert.ToInt32(oValue),_keyBuffer)
            System.Array.Copy(_keyBuffer, 0, byteArray, offSet, 4)
            RETURN TRUE

        PRIVATE METHOD _getDateFieldValue(sourceIndex AS LONG, byteArray AS BYTE[]) AS LOGIC
            LOCAL oValue := SELF:_oRdd:GetValue(_SingleField+1) AS OBJECT
            LOCAL offSet := 0 AS LONG
            IF SELF:_NullableKey
                IF SELF:_getNullKey(byteArray)
                    RETURN TRUE
                ENDIF
                offSet := 1
            ENDIF
            IF oValue IS IDate VAR valueDate
                IF !valueDate:IsEmpty
                    oValue := DateTime{valueDate:Year, valueDate:Month, valueDate:Day}
                ELSE
                    oValue := DateTime.MinValue
                ENDIF
            ENDIF
            IF oValue IS DateTime VAR dt
                VAR longValue  := _toJulian(dt)
                DoubleToFoxOrder(Convert.ToDouble(longValue), _keyBuffer)
                System.Array.Copy(_keyBuffer, 0, byteArray, offSet, 8)
                RETURN TRUE
            ENDIF
            RETURN FALSE

        PRIVATE METHOD _getFieldValue(sourceIndex AS LONG, byteArray AS BYTE[]) AS LOGIC
            SELF:_oRdd:Validate()
            LOCAL offSet := 0 AS LONG
            LOCAL toCopy := SELF:_keySize AS LONG
            IF SELF:_NullableKey
                IF SELF:_getNullKey(byteArray)
                    RETURN TRUE
                ENDIF
                offSet := 1
                toCopy -= 1
            ENDIF
            System.Array.Copy(SELF:_oRdd:RecordBuffer, sourceIndex, byteArray, offSet, toCopy)
            RETURN TRUE

        PRIVATE METHOD _getFieldValueWithCollation(sourceIndex AS LONG, byteArray AS BYTE[]) AS LOGIC
            SELF:_getFieldValue(sourceIndex, byteArray)
            SELF:_Collation:Translate(byteArray)
            RETURN TRUE


        PRIVATE METHOD _getExpressionValue(sourceIndex AS LONG, byteArray AS BYTE[]) AS LOGIC
            LOCAL result := TRUE AS LOGIC
            TRY
                SELF:_oRdd:Validate()
                IF SELF:_NullableKey
                    IF SELF:_getNullKey(byteArray)
                        RETURN TRUE
                    ENDIF
                ENDIF
                VAR oKeyValue := SELF:_oRdd:EvalBlock(SELF:_KeyCodeBlock)
                LOCAL uiRealLen := 0 AS LONG
                // _toString handles the prefix
                result := SELF:_ToString(oKeyValue, SELF:_keySize,  byteArray,  REF uiRealLen)
            CATCH ex AS Exception
                SELF:SetSyntaxError(ex)
                result := FALSE
            END TRY
            RETURN result

       INTERNAL METHOD ResetFilter() AS VOID
            SELF:_mustCheckEof := TRUE


    END CLASS
END NAMESPACE
