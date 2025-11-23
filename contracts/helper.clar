
;; (contract-call? .helper getChainId)
(define-read-only (getChainId)
  chain-id
)

;; (contract-call? .helper burnBlockHeight)
(define-read-only (burnBlockHeight)
  burn-block-height
)
