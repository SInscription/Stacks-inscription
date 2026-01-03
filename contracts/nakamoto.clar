;; By https://stacksinscription.com
;; (impl-trait .sip-010-trait-ft-standard.sip-010-trait)

(define-fungible-token nakamoto)
(define-constant SYMBOL "NAKAMOTO")
(define-constant READABLE_NAME "naka")
(define-constant DECIMAL u8)
(define-constant UINT_MAX u340282366920938463463374607431768211455)

(define-constant ERR_NO_AUTHORITY (err u801))
(define-constant ERR_APPROVE_EXPIRED (err u901))
(define-constant ERR_APPROVE_ADDRESS_INSAME (err u902))
(define-constant ERR_APPROVE_RECOVER (err u903))
(define-constant ERR_APPROVE_PRINCIPAL (err u904))
(define-constant ERR_APPROVE_NONCE (err u905))
(define-constant ERR_APPROVE_SIGNATURE_USED (err u906))
(define-constant ERR_APPROVE_CONTRACT (err u907))

(define-data-var mManager (optional principal) none)
(define-data-var mTokenUri (optional (string-utf8 256)) none)

(define-map mapAllowances
  {holder: principal, spender: principal}
  uint
)

(define-read-only (get-total-supply)
  (ok (ft-get-supply nakamoto))
)

(define-read-only (get-name)
  (ok READABLE_NAME)
)

(define-read-only (get-symbol)
  (ok SYMBOL)
)

(define-read-only (get-decimals)
  (ok DECIMAL)
)

(define-read-only (get-balance (address principal))
  (ok (ft-get-balance nakamoto address))
)

(define-read-only (get-token-uri)
  (ok (var-get mTokenUri))
)

(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (preTransfer amount sender recipient) ERR_NO_AUTHORITY)
    (match memo msg (print msg) 0x)
    (ft-transfer? nakamoto amount sender recipient)
  )
)

(define-read-only (getManager)
  (var-get mManager)
)

(define-public (initManager)
  (begin
    (asserts! (is-none (var-get mManager)) ERR_NO_AUTHORITY)
    (var-set mManager (some contract-caller))
    (ok true)
  )
)

(define-public (approve (spender principal) (value uint))
  (begin
    (map-set mapAllowances {holder: contract-caller, spender: spender} value)
    (print {
      type: "approve",
      holder: contract-caller,
      spender: spender,
      value: value
    })
    (ok true)
  )
)

(define-private (preTransfer (amount uint) (sender principal) (recipient principal))
  (begin
    (asserts! (not (is-eq tx-sender sender)) true)
    (match (map-get? mapAllowances {holder: sender, spender: contract-caller}) allowValue
      (if (< allowValue UINT_MAX)
        (and
          (asserts! (<= amount allowValue) false)
          (map-set mapAllowances {holder: sender, spender: contract-caller} (- allowValue amount))
        )
        true
      )
      false
    )
  )
)

(define-read-only (allowance (holder principal) (spender principal))
  (map-get? mapAllowances {holder: holder, spender: spender})
)

;; Signature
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

(define-constant DOMAIN_NAME "Stacks Inscription")
(define-constant DOMAIN_VERSION "1.3.0")
(define-constant SIP018_PREFIX 0x534950303138)

(define-public (approveWithSignature (holder principal) (spender principal) (value uint) (deadline uint) (nonce uint) (contract principal) (signature (buff 65)))
  (let
    (
      (domainTuple {name: DOMAIN_NAME, version: DOMAIN_VERSION, chain-id: chain-id})
      (messageTuple {holder: holder, spender: spender, value: value, deadline: deadline, nonce: nonce, contract: contract})
      (domainHash (sha256 (unwrap-panic (to-consensus-buff? domainTuple))))
      (messageHash (sha256 (unwrap-panic (to-consensus-buff? messageTuple))))
      (structuredDataHash (sha256 (concat SIP018_PREFIX (concat domainHash messageHash))))
      (recoveredPrincipal (unwrap! (principal-of? (unwrap! (secp256k1-recover? structuredDataHash signature) ERR_APPROVE_RECOVER)) ERR_APPROVE_PRINCIPAL))
    )
    (asserts! (<= burn-block-height deadline) ERR_APPROVE_EXPIRED)
    (asserts! (is-eq nonce (default-to u0 (map-get? mapNonces holder))) ERR_APPROVE_NONCE)
    (asserts! (is-eq contract (unwrap! (as-contract? () tx-sender) ERR_APPROVE_CONTRACT)) ERR_APPROVE_CONTRACT)
    (asserts! (is-eq recoveredPrincipal holder) ERR_APPROVE_ADDRESS_INSAME)
    (asserts! (not (isSignatureUsed signature)) ERR_APPROVE_SIGNATURE_USED)
    (map-set mapUsedSignatures signature true)
    (map-set mapAllowances {holder: holder, spender: spender} value)
    (print {
      type: "approveWithSignature",
      holder: holder,
      spender: spender,
      value: value,
    })
    (ok true)
  )
)

(define-public (mint (recipient principal) (amount uint))
  (begin
    (asserts! (is-eq (some contract-caller) (var-get mManager)) ERR_NO_AUTHORITY)
    (try! (ft-mint? nakamoto amount recipient))
    (ok true)
  )
)

(define-public (setTokenUri (uri (optional (string-utf8 256))))
  (begin
    (asserts! (is-eq (some contract-caller) (var-get mManager)) ERR_NO_AUTHORITY)
    (var-set mTokenUri uri)
    (ok true)
  )
)

;; Migrate
(define-private (migrateMintStx10 (address principal))
  (let
    (
      (balance (* (contract-call? .inscription get_stx10_balance "nakamoto" address) (pow u10 DECIMAL)))
    )
    (if (> balance u0)
      (ft-mint? nakamoto balance address)
      (ok true)
    )
  )
)

(define-private (multiMigrateMintStx10 (addressList (list 1000 principal)))
  (begin
    (asserts! (contract-call? .inscription-v3 isAllowedToMigrate tx-sender) (err u1001))
    (map migrateMintStx10 addressList)
    (ok true)
  )
)

(define-private (migrateMintSip10 (address principal))
  (let
    (
      (balance (unwrap-panic (contract-call? 'SP3R4MHK99JAAM0N3T0CBZRZVSVQFG1N75DQ08JSD.nakamoto get-balance address)))
    )
    (if (> balance u0)
      (ft-mint? nakamoto balance address)
      (ok true)
    )
  )
)

(define-public (multiMigrateMintSip10 (addressList (list 1000 principal)))
  (begin
    (asserts! (contract-call? .inscription-v3 isAllowedToMigrate tx-sender) (err u1001))
    (map migrateMintSip10 addressList)
    (ok true)
  )
)
