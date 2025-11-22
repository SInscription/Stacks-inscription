;; By https://stacksinscription.com

(impl-trait 'SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.nft-trait.nft-trait)
(use-trait inscription-token-trait .inscription-token-trait.inscription-token-trait)
(use-trait commission-trait 'SP3D6PV2ACBPEKYJTCMH7HEN02KP87QSP8KTEH335.commission-trait.commission)

(define-constant ERR_NO_AUTHORITY (err u101))
(define-constant ERR_INVALID_DATA_TYPE (err u102))
(define-constant ERR_INVALID_INSC_ID (err u103))
(define-constant ERR_CHUNK_COUNT (err u104))
(define-constant ERR_DATA (err u105))
(define-constant ERR_PRINCIPAL (err u106))
(define-constant ERR_LISTING (err u107))
(define-constant ERR_WRONG_COMMISSION (err u108))
(define-constant ERR_TOKEN_SYMBOL_INVALID (err u201))
(define-constant ERR_TOKEN_SYMBOL_EXISTS (err u202))
(define-constant ERR_TOKEN_NAME_INVALID (err u203))
(define-constant ERR_TOKEN_MINT_TIMES (err u204))
(define-constant ERR_TOKEN_AMOUNT_PER_MINT (err u205))
(define-constant ERR_TOKEN_DECIMALS (err u206))
(define-constant ERR_TOKEN_CONTRACT (err u207))
(define-constant ERR_TOKEN_FREEZED (err u208))
(define-constant ERR_TOKEN_VERIFY_CONTRACT (err u209))
(define-constant ERR_APPROVE_EXPIRED (err u301))
(define-constant ERR_APPROVE_ADDRESS_INSAME (err u302))
(define-constant ERR_APPROVE_INVALID_SIG (err u303))
(define-constant ERR_APPROVE_INVALID_SIG_RECOVER (err u304))
(define-constant ERR_APPROVE_NONCE (err u305))
(define-constant ERR_APPROVE_SIGNATURE_USED (err u306))

(define-constant MIN_TOKEN_MINT_TIMES u20000)
(define-constant MAX_TOKEN_MINT_TIMES u1000000000)
(define-constant MAX_TOKEN_AMOUNT_PER_MINT u1000000000)
(define-constant MAX_TOKEN_DECIMALS u16)
(define-constant MAX_CHUNK_COUNT u200)
(define-constant MAX_INSCRIBE_BURN_FEE u50000)
(define-constant MAX_DEPLOY_SYMBOl_BURN_FEE u15000000)
(define-constant MAX_MINT_SYMBOL_FEE u50000)
(define-constant DATA_TYPE_INLINE "inline")
(define-constant DATA_TYPE_TOKEN "token")

(define-non-fungible-token inscription uint)

(define-data-var mFeeManager (optional principal) (some tx-sender))
(define-data-var mInscribeFee uint MAX_INSCRIBE_BURN_FEE)
(define-data-var mDeploySymbolFee uint MAX_DEPLOY_SYMBOl_BURN_FEE)
(define-data-var mMintSymbolFee uint MAX_MINT_SYMBOL_FEE)

(define-data-var mInscCounter uint u0)
(define-map mapInscription
  uint
  {
    dataType: (string-ascii 32),
    inlineData: (optional (string-utf8 128)),
    chunkIds: (optional (list 200 uint)),
    userData: (optional (string-utf8 32))
  }
)
(define-data-var mChunkCounter uint u0)
(define-map mapChunk uint (buff 1022976))
(define-map mapChunkCount uint uint)

(define-map market uint {price: uint, commission: principal, royalty: uint})

(define-read-only (get-last-token-id)
  (ok (var-get mInscCounter))
)

;; todo
(define-read-only (get-token-uri (tokenId uint))
  (ok (if (and (> tokenId u0) (>= (var-get mInscCounter) tokenId)) (some "ipfs://QmdXxMw2b7aqf38XfKhRjjiPzsMXxqu5job4atrDvzVT4s") none))
)

(define-read-only (get-owner (id uint))
  (ok (nft-get-owner? inscription id))
)

(define-public (transfer (id uint) (sender principal) (receiver principal))
  (begin
    (asserts! (isAuthorized sender tx-sender id) ERR_NO_AUTHORITY)
    (asserts! (is-none (map-get? market id)) ERR_LISTING)
    (trnsfr id sender receiver)
  )
)

(define-read-only (getInscription (id uint))
  (map-get? mapInscription id)
)

(define-read-only (getChunkData (chunkId uint))
  (map-get? mapChunk chunkId)
)

(define-public (inscribeInline (data (string-utf8 128)))
  (let
    (
      (inscId (+ (var-get mInscCounter) u1))
    )
    (try! (stx-burn? (var-get mInscribeFee) contract-caller))
    (map-set mapInscription inscId {
      dataType: DATA_TYPE_INLINE,
      inlineData: (some data),
      chunkIds: none,
      userData: none,
    })
    (try! (nft-mint? inscription inscId contract-caller))
    (var-set mInscCounter inscId)
    (print {
      type: "inscribeInline",
      caller: contract-caller,
      inscId: inscId,
    })
    (ok inscId)
  )
)

(define-public (inscribeData (dataType (string-ascii 32)) (data (buff 1022976)) (userData (optional (string-utf8 32))) (chunkCount uint))
  (let
    (
      (inscId (+ (var-get mInscCounter) u1))
      (chunkId (+ (var-get mChunkCounter) u1))
    )
    (asserts! (not (or (is-eq (len dataType) u0) (is-eq dataType DATA_TYPE_INLINE) (is-eq dataType DATA_TYPE_TOKEN))) ERR_INVALID_DATA_TYPE)
    (asserts! (> (len data) u0) ERR_DATA)
    (asserts! (and (> chunkCount u0) (<= chunkCount MAX_CHUNK_COUNT)) ERR_CHUNK_COUNT)
    (try! (stx-burn? (var-get mInscribeFee) contract-caller))

    (map-set mapChunkCount inscId chunkCount)
    (map-set mapChunk chunkId data)
    (map-set mapInscription inscId {
      dataType: DATA_TYPE_INLINE,
      inlineData: none,
      chunkIds: (some (list chunkId)),
      userData: userData,
    })
    (try! (nft-mint? inscription inscId contract-caller))
    (var-set mInscCounter inscId)
    (var-set mChunkCounter chunkId)
    (print {
      type: "inscribeData",
      caller: contract-caller,
      inscId: inscId,
      chunkCount: chunkCount
    })
    (ok inscId)
  )
)

(define-public (appendChunk (inscId uint) (data (buff 1022976)))
  (let
    (
      (inscInfo (unwrap! (map-get? mapInscription inscId) ERR_INVALID_INSC_ID))
      (chunkIds (unwrap! (get chunkIds inscInfo) ERR_CHUNK_COUNT))
      (chunkId (+ (var-get mChunkCounter) u1))
    )
    (asserts! (is-eq (nft-get-owner? inscription inscId) (some contract-caller)) ERR_NO_AUTHORITY)
    (asserts! (< (len chunkIds) (default-to u0 (map-get? mapChunkCount inscId))) ERR_CHUNK_COUNT)
    (map-set mapChunk chunkId data)
    (map-set mapInscription inscId (merge inscInfo {
      chunkIds: (some (unwrap! (as-max-len? (append chunkIds chunkId) u200) ERR_CHUNK_COUNT))
    }))
    (var-set mChunkCounter chunkId)
    (print {
      type: "appendChunk",
      caller: contract-caller,
      inscId: inscId,
    })
    (ok true)
  )
)

;;; Symbol
(define-data-var mSymbolCounter uint u0)
(define-map mapIndex2Symbol uint (string-ascii 32))
(define-map mapSymbolMintedTimes (string-ascii 32) uint)
(define-map mapSymbolChar2Utf8 (string-ascii 1) (string-utf8 1))
(define-map mapSymbolInfo
  (string-ascii 32)
  {
    contract: principal,
    maxMintTimes: uint,
    amountPerMint: uint,
    decimals: uint,
    inscId: uint,
    bFreezeURI: bool,
  }
)

(define-private (setSymbolValidChar (char (string-ascii 1)) (b (string-utf8 1)))
  (map-set mapSymbolChar2Utf8 char b)
)
(map setSymbolValidChar "ABCDEFGHIJKLMNOPQRSTUVWXYZ" u"ABCDEFGHIJKLMNOPQRSTUVWXYZ")

(define-private (isSymbolCharValid (char (string-ascii 1)))
  (is-some (map-get? mapSymbolChar2Utf8 char))
)
(define-read-only (isSymbolValid (symbol (string-ascii 32)))
  (and (> (len symbol) u0) (is-eq (len (filter isSymbolCharValid symbol)) (len symbol)))
)
(define-read-only (a2b (s (string-ascii 1)) (r (string-utf8 32)))
  (unwrap-panic (as-max-len? (concat r (default-to u"" (map-get? mapSymbolChar2Utf8 s))) u32))
)
(define-read-only (symbolAscii2Buff (symbol (string-ascii 32)))
  (fold a2b symbol u"")
)

(define-public (deploySymbol (tokenContract <inscription-token-trait>) (symbol (string-ascii 32)) (name (string-ascii 32)) (readableName (string-ascii 32)) (decimals uint) (mintTimes uint) (amountPerMint uint))
  (let
    (
      (symbolIndex (+ (var-get mSymbolCounter) u1))
      (inscId (+ (var-get mInscCounter) u1))
    )
    (asserts! (is-none (map-get? mapSymbolInfo symbol)) ERR_TOKEN_SYMBOL_EXISTS)
    (asserts! (isSymbolValid symbol) ERR_TOKEN_SYMBOL_INVALID)
    (asserts! (> (len name) u0) ERR_TOKEN_NAME_INVALID)
    (asserts! (<= decimals MAX_TOKEN_DECIMALS) ERR_TOKEN_DECIMALS)
    (asserts! (and (>= mintTimes MIN_TOKEN_MINT_TIMES) (<= mintTimes MAX_TOKEN_MINT_TIMES)) ERR_TOKEN_MINT_TIMES)
    (asserts! (and (> amountPerMint u0) (<= amountPerMint MAX_TOKEN_AMOUNT_PER_MINT)) ERR_TOKEN_AMOUNT_PER_MINT)
    (asserts! (contract-call? .inscription-token-verify verifyTokenContract tokenContract symbol name readableName decimals) ERR_TOKEN_VERIFY_CONTRACT)
    ;;
    (try! (stx-burn? (var-get mDeploySymbolFee) contract-caller))
    (try! (contract-call? tokenContract setManager))
    (var-set mSymbolCounter symbolIndex)
    (map-set mapIndex2Symbol symbolIndex symbol)
    (map-set mapSymbolInfo symbol {
      contract: (contract-of tokenContract),
      maxMintTimes: mintTimes,
      amountPerMint: amountPerMint,
      decimals: decimals,
      inscId: inscId,
      bFreezeURI: false,
    })
    (var-set mInscCounter inscId)
    (map-set mapInscription inscId {
      dataType: DATA_TYPE_TOKEN,
      inlineData: none,
      chunkIds: none,
      userData: (some (symbolAscii2Buff symbol))
    })
    (print {
      type: "deploySymbol",
      caller: contract-caller,
      inscId: inscId,
      symbol: symbol,
    })
    (ok true)
  )
)

(define-public (setTokenUri (symbol (string-ascii 32)) (tokenContract <inscription-token-trait>) (tokenUri (optional (string-utf8 256))))
  (let
    (
      (symbolInfo (unwrap! (map-get? mapSymbolInfo symbol) ERR_TOKEN_SYMBOL_INVALID))
      (inscId (get inscId symbolInfo))
    )
    (asserts! (is-eq (nft-get-owner? inscription inscId) (some contract-caller)) ERR_NO_AUTHORITY)
    (asserts! (is-eq (contract-of tokenContract) (get contract symbolInfo)) ERR_TOKEN_CONTRACT)
    (asserts! (not (get bFreezeURI symbolInfo)) ERR_TOKEN_FREEZED)
    (try! (contract-call? tokenContract setTokenUri tokenUri))
    (print {
      type: "setTokenUri",
      symbol: symbol,
      tokenUri: tokenUri
    })
    (ok true)
  )
)

(define-public (freezeSymbolUri (symbol (string-ascii 32)))
  (let
    (
      (symbolInfo (unwrap! (map-get? mapSymbolInfo symbol) ERR_TOKEN_SYMBOL_INVALID))
      (inscId (get inscId symbolInfo))
    )
    (asserts! (is-eq (nft-get-owner? inscription inscId) (some contract-caller)) ERR_NO_AUTHORITY)
    (asserts! (not (get bFreezeURI symbolInfo)) ERR_TOKEN_FREEZED)
    (map-set mapSymbolInfo symbol (merge symbolInfo {
      bFreezeURI: true
    }))
    (print {
      type: "freezeSymbolUri",
      symbol: symbol
    })
    (ok true)
  )
)

(define-public (mintSymbol (symbol (string-ascii 32)) (tokenContract <inscription-token-trait>))
  (let
    (
      (principalDestructInfo (unwrap! (principal-destruct? contract-caller) ERR_PRINCIPAL))
      (symbolInfo (unwrap! (map-get? mapSymbolInfo symbol) ERR_TOKEN_SYMBOL_INVALID))
      (mintedTimes (default-to u0 (map-get? mapSymbolMintedTimes symbol)))
    )
    (asserts! (is-none (get name principalDestructInfo)) ERR_PRINCIPAL)
    (try! (stx-burn? (var-get mMintSymbolFee) contract-caller))
    (asserts! (< mintedTimes (get maxMintTimes symbolInfo)) ERR_TOKEN_MINT_TIMES)
    (map-set mapSymbolMintedTimes symbol (+ mintedTimes u1))
    (try! (contract-call? tokenContract mint contract-caller (* (get amountPerMint symbolInfo) (pow u10 (get decimals symbolInfo)))))
    (ok true)
  )
)

(define-read-only (getSymbol (symbolIndex uint))
  (map-get? mapIndex2Symbol symbolIndex)
)

(define-read-only (getSymbols (symbolIndexList (list 25 uint)))
  (map getSymbol symbolIndexList)
)

(define-read-only (getSymbolData (symbol (string-ascii 32)))
  (match (map-get? mapSymbolInfo symbol) symbolInfo
    (some (merge symbolInfo {
      mintedTimes: (default-to u0 (map-get? mapSymbolMintedTimes symbol)),
    }))
    none
  )
)

(define-read-only (getSymbolDatas (symbolList (list 25 (string-ascii 32))))
  (map getSymbolData symbolList)
)

;; Approve
(define-map mapTokenApprovals uint principal)
(define-map mapOperatorApprovals {holder: principal, operator: principal} bool)

(define-read-only (isApprovedForAll (holder principal) (operator principal))
  (default-to false (map-get? mapOperatorApprovals {holder: holder, operator: operator}))
)

(define-read-only (getApproved (tokenId uint))
  (map-get? mapTokenApprovals tokenId)
)

(define-read-only (isAuthorized (holder principal) (spender principal) (tokenId uint))
  (or (is-eq holder spender) (isApprovedForAll holder spender) (is-eq (getApproved tokenId) (some spender)))
)

(define-public (approve (to principal) (tokenId uint))
  (let
    (
      (holder (unwrap! (nft-get-owner? inscription tokenId) ERR_INVALID_INSC_ID))
    )
    (asserts! (isAuthorized holder contract-caller tokenId) ERR_NO_AUTHORITY)
    (map-set mapTokenApprovals tokenId to)
    (print {
      type: "approve",
      tokenId: tokenId,
      to: to
    })
    (ok true)
  )
)

(define-public (cancelApprove (tokenId uint))
  (let
    (
      (holder (unwrap! (nft-get-owner? inscription tokenId) ERR_INVALID_INSC_ID))
    )
    (asserts! (isAuthorized holder contract-caller tokenId) ERR_NO_AUTHORITY)
    (map-delete mapTokenApprovals tokenId)
    (print {
      type: "cancelApprove",
      tokenId: tokenId
    })
    (ok true)
  )
)

(define-public (setApprovalForAll (operator principal) (approved bool))
  (begin
    (map-set mapOperatorApprovals {holder: contract-caller, operator: operator} approved)
    (print {
      type: "setApprovalForAll",
      holder: contract-caller,
      operator: operator,
      approved: approved
    })
    (ok true)
  )
)

;; Market
(define-private (trnsfr (id uint) (sender principal) (recipient principal))
  (match (nft-transfer? inscription id sender recipient)
    success
      (begin
        (map-delete mapTokenApprovals id)
        (ok success)
      )
    error
      (err error)
  )
)

(define-private (is-sender-owner (id uint))
  (let
    (
      (owner (unwrap! (nft-get-owner? inscription id) false))
    )
    (or (is-eq tx-sender owner) (is-eq contract-caller owner))
  )
)

(define-read-only (get-listing-in-ustx (id uint))
  (map-get? market id)
)

(define-public (list-in-ustx (id uint) (price uint) (comm-trait <commission-trait>))
  (let
    (
      (listing  {price: price, commission: (contract-of comm-trait), royalty: u0})
    )
    (asserts! (is-sender-owner id) ERR_NO_AUTHORITY)
    (map-set market id listing)
    (print (merge listing {a: "list-in-ustx", id: id}))
    (ok true)
  )
)

(define-public (unlist-in-ustx (id uint))
  (begin
    (asserts! (is-sender-owner id) ERR_NO_AUTHORITY)
    (map-delete market id)
    (print {a: "unlist-in-ustx", id: id})
    (ok true)
  )
)

(define-public (buy-in-ustx (id uint) (comm-trait <commission-trait>))
  (let
    (
      (owner (unwrap! (nft-get-owner? inscription id) ERR_INVALID_INSC_ID))
      (listing (unwrap! (map-get? market id) ERR_LISTING))
      (price (get price listing))
      ;; (royalty (get royalty listing))
    )
    (asserts! (is-eq (contract-of comm-trait) (get commission listing)) ERR_WRONG_COMMISSION)
    (try! (stx-transfer? price tx-sender owner))
    ;; (try! (pay-royalty price royalty))
    (try! (contract-call? comm-trait pay id price))
    (try! (trnsfr id owner tx-sender))
    (map-delete market id)
    (print {a: "buy-in-ustx", id: id})
    (ok true)
  )
)

;; Approve
(define-map mapNonces principal uint)
(define-map mapUsedSignatures (buff 65) bool)

(define-read-only (getNonce (account principal))
  (default-to u0 (map-get? mapNonces account))
)

(define-read-only (isSignatureUsed (signature (buff 65)))
  (default-to false (map-get? mapUsedSignatures signature))
)

(define-public (incrementNonce)
  (let
    (
      (newNonce (+ (default-to u0 (map-get? mapNonces contract-caller)) u1))
    )
    (map-set mapNonces contract-caller newNonce)
    (print {
      type: "incrementNonce",
      nonce: newNonce
    })
    (ok true)
  )
)

(define-read-only (combine (a (optional (buff 100000))) (b (buff 100000)))
  (unwrap-panic (as-max-len? (concat (unwrap-panic a) b) u100000))
)

(define-read-only (serializeSignApproveData (holder principal) (spender principal) (inscId uint) (deadline uint) (nonce uint) (contract principal))
  (fold combine (list
    (to-consensus-buff? holder)
    (to-consensus-buff? spender)
    (to-consensus-buff? inscId)
    (to-consensus-buff? deadline)
    (to-consensus-buff? nonce)
    (to-consensus-buff? contract)
    (to-consensus-buff? chain-id)
  ) 0x)
)

(define-public (approveWithSignature (holder principal) (spender principal) (tokenId uint) (deadline uint) (nonce uint) (signature (buff 65)) (memo (optional (buff 34))))
  (let
    (
      (curHolder (unwrap! (nft-get-owner? inscription tokenId) ERR_INVALID_INSC_ID))
      (messageHash (sha512/256 (serializeSignApproveData holder spender tokenId deadline nonce (unwrap! (as-contract? () tx-sender) ERR_PRINCIPAL))))
      (pubkey (unwrap! (secp256k1-recover? messageHash signature) ERR_APPROVE_INVALID_SIG))
      (recoveredAddress (unwrap! (principal-of? pubkey) ERR_APPROVE_INVALID_SIG_RECOVER))
    )
    (asserts! (is-eq holder curHolder) ERR_NO_AUTHORITY)
    (asserts! (is-eq nonce (default-to u0 (map-get? mapNonces holder))) ERR_APPROVE_NONCE)
    (asserts! (<= deadline burn-block-height) ERR_APPROVE_EXPIRED)
    (asserts! (is-eq recoveredAddress holder) ERR_APPROVE_ADDRESS_INSAME)
    (asserts! (not (isSignatureUsed signature)) ERR_APPROVE_SIGNATURE_USED)
    (map-set mapUsedSignatures signature true)
    (map-set mapTokenApprovals tokenId spender)
    (print {
      type: "approveWithSignature",
      tokenId: tokenId,
      spender: spender,
    })
    (ok true)
  )
)

(define-read-only (serializeSignApproveAllData (holder principal) (spender principal) (bApproveAll bool) (deadline uint) (nonce uint) (contract principal))
  (fold combine (list
    (to-consensus-buff? holder)
    (to-consensus-buff? spender)
    (to-consensus-buff? bApproveAll)
    (to-consensus-buff? deadline)
    (to-consensus-buff? nonce)
    (to-consensus-buff? contract)
    (to-consensus-buff? chain-id)
  ) 0x)
)

(define-public (approveAllWithSignature (holder principal) (spender principal) (bApproveAll bool) (deadline uint) (nonce uint) (signature (buff 65)) (memo (optional (buff 34))))
  (let
    (
      (messageHash (sha512/256 (serializeSignApproveAllData holder spender bApproveAll deadline nonce (unwrap! (as-contract? () tx-sender) ERR_PRINCIPAL))))
      (pubkey (unwrap! (secp256k1-recover? messageHash signature) ERR_APPROVE_INVALID_SIG))
      (recoveredAddress (unwrap! (principal-of? pubkey) ERR_APPROVE_INVALID_SIG_RECOVER))
    )
    (asserts! (is-eq nonce (default-to u0 (map-get? mapNonces holder))) ERR_APPROVE_NONCE)
    (asserts! (<= deadline burn-block-height) ERR_APPROVE_EXPIRED)
    (asserts! (is-eq recoveredAddress holder) ERR_APPROVE_ADDRESS_INSAME)
    (asserts! (not (isSignatureUsed signature)) ERR_APPROVE_SIGNATURE_USED)
    (map-set mapUsedSignatures signature true)
    (map-set mapOperatorApprovals {holder: holder, operator: spender} bApproveAll)
    (print {
      type: "approveAllWithSignature",
      holder: holder,
      spender: spender,
      bApproveAll: bApproveAll,
    })
    (ok true)
  )
)

(define-public (changeFee (inscribeFee uint) (deploySymbolFee uint) (mintSymbolFee uint))
  (begin
    (asserts! (is-eq (var-get mFeeManager) (some contract-caller)) ERR_NO_AUTHORITY)
    (and (<= inscribeFee MAX_INSCRIBE_BURN_FEE) (var-set mInscribeFee inscribeFee))
    (and (<= deploySymbolFee MAX_DEPLOY_SYMBOl_BURN_FEE) (var-set mDeploySymbolFee deploySymbolFee))
    (and (<= mintSymbolFee MAX_MINT_SYMBOL_FEE) (var-set mMintSymbolFee mintSymbolFee))
    (ok true)
  )
)

(define-public (setFeeManager (manager (optional principal)))
  (begin
    (asserts! (is-eq (var-get mFeeManager) (some contract-caller)) ERR_NO_AUTHORITY)
    (var-set mFeeManager manager)
    (ok true)
  )
)

(define-read-only (getSummary)
  {
    mFeeManager: (var-get mFeeManager),
    mInscribeFee: (var-get mInscribeFee),
    mDeploySymbolFee: (var-get mDeploySymbolFee),
    mMintSymbolFee: (var-get mMintSymbolFee),
    mInscCounter: (var-get mInscCounter),
    mChunkCounter: (var-get mChunkCounter),
    mSymbolCounter: (var-get mSymbolCounter)
  }
)
