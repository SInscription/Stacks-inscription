;; By https://stacksinscription.com
(define-trait inscription-token-trait
  (
    (get-last-token-id () (response uint uint))
    (get-token-uri (uint) (response (optional (string-ascii 256)) uint))
    (get-owner (uint) (response (optional principal) uint))
    (transfer (uint principal principal) (response bool uint))
    (setManager () (response bool uint))
    (setTokenUri ((optional (string-utf8 256))) (response bool uint))
    (mint (principal uint) (response bool uint))
  )
)
