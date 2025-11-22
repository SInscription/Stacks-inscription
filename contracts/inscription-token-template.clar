;; By https://stacksinscription.com
(impl-trait 'SP3FBR2AGK5H9QBDH3EEN6DF8EK8JY7RX8QJ5SVTE.sip-010-trait-ft-standard.sip-010-trait)

(define-fungible-token VAR_TOKEN_NAME)
(define-constant SYMBOL "VAR_TOKEN_SYMBOL")
(define-constant READABLE_NAME "VAR_READABLE_NAME")
(define-constant DECIMAL u6)

(define-data-var mManager (optional principal) none)
(define-data-var mTokenName (string-ascii 32) "")
(define-data-var mTokenUri (optional (string-utf8 256)) none)

(define-constant ERR_NO_AUTHORITY (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_SIGNATURE_USED (err u103))
(define-constant ERR_NONCE (err u104))
(define-constant ERR_INVALID_SIGNATURE (err u105))
(define-constant ERR_INVALID_PUBKEY (err u106))
(define-constant ERR_PRINCIPAL (err u107))
(define-constant ERR_EXPIRED (err u108))

(define-constant ONE_COIN (pow u10 DECIMAL))
(define-constant UINT_MAX u340282366920938463463374607431768211455)

(define-map mapAllowances
  {holder: principal, spender: principal}
  uint
)

(define-read-only (get-total-supply)
  (ok (ft-get-supply VAR_TOKEN_NAME))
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
  (ok (ft-get-balance VAR_TOKEN_NAME address))
)

(define-read-only (get-token-uri)
  (ok (var-get mTokenUri))
)

(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (preTransfer amount sender recipient) ERR_NO_AUTHORITY)
    (match memo msg (print msg) 0x)
    (ft-transfer? VAR_TOKEN_NAME amount sender recipient)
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

;; Permit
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

(define-read-only (serializeSignData (holder principal) (spender principal) (amount uint) (deadline uint) (nonce uint) (contract principal))
  (fold combine (list
    (to-consensus-buff? holder)
    (to-consensus-buff? spender)
    (to-consensus-buff? amount)
    (to-consensus-buff? deadline)
    (to-consensus-buff? nonce)
    (to-consensus-buff? contract)
    (to-consensus-buff? chain-id)
  ) 0x)
)

(define-public (approveWithSignature (holder principal) (spender principal) (amount uint) (deadline uint) (nonce uint) (signature (buff 65)))
  (let
    (
      (messageHash (sha512/256 (serializeSignData holder spender amount deadline nonce (unwrap! (as-contract? () tx-sender) ERR_PRINCIPAL))))
      (pubkey (unwrap! (secp256k1-recover? messageHash signature) ERR_INVALID_SIGNATURE))
      (recoveredAddress (unwrap! (principal-of? pubkey) ERR_INVALID_PUBKEY))
    )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (is-eq nonce (default-to u0 (map-get? mapNonces holder))) ERR_NONCE)
    (asserts! (<= deadline burn-block-height) ERR_EXPIRED)
    (asserts! (is-eq recoveredAddress holder) ERR_NO_AUTHORITY)
    (asserts! (not (isSignatureUsed signature)) ERR_SIGNATURE_USED)
    (map-set mapUsedSignatures signature true)
    (map-set mapAllowances {holder: holder, spender: spender} amount)
    (print {
      type: "approveWithSignature",
      holder: holder,
      spender: spender,
      amount: amount
    })
    (ok true)
  )
)

(define-public (setManager)
  (begin
    (asserts! (is-none (var-get mManager)) ERR_NO_AUTHORITY)
    (var-set mManager (some contract-caller))
    (ok true)
  )
)

(define-public (mint (recipient principal) (amount uint))
  (begin
    (asserts! (is-eq (some contract-caller) (var-get mManager)) ERR_NO_AUTHORITY)
    (try! (ft-mint? VAR_TOKEN_NAME amount recipient))
    (ok true)
  )
)

(define-public (setTokenUri (uri (optional (string-utf8 256))))
  (begin
    (asserts! (is-eq (var-get mManager) (some contract-caller)) ERR_NO_AUTHORITY)
    (var-set mTokenUri uri)
    (ok true)
  )
)
