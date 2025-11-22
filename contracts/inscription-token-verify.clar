;; By https://stacksinscription.com
(use-trait inscription-token-trait .inscription-token-trait.inscription-token-trait)

(define-read-only (verifyTokenContract (tokenContract <inscription-token-trait>) (symbol (string-ascii 32)) (name (string-ascii 32)) (readableName (string-ascii 32)) (decimals uint))
  true
)

(define-read-only (t1 (a uint) (b uint) (c uint))
  (or (is-eq a b) (is-eq c u1))
)

(define-read-only (t2 (a uint) (b uint) (c uint))
  (t1 a b)
)
